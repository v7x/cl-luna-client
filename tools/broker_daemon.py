"""Exercise the broker daemon and CLI with disposable sockets and HTTPS servers."""
import argparse
import base64
from contextlib import contextmanager, ExitStack
from http.server import BaseHTTPRequestHandler, HTTPServer
import json
import os
from pathlib import Path
import secrets
import shutil
import signal
import socket
import ssl
import subprocess
import tempfile
import threading
import time

BUILD = Path(__file__).resolve().parents[1] / 'build'
HOST = '127.0.0.1'
SERVICE, CLIENT, DENIED = 1, 2, 3
MARKERS = []


def marker():
    value = secrets.token_urlsafe(24)
    MARKERS.append(value.encode())
    return value


def check_output(data):
    assert not any(value in data for value in MARKERS), 'Credential marker in output'
    return data


def check_processes(broker):
    # Sample only our broker and its direct curl children, while HTTP is pending.
    process = Path(f'/proc/{broker.process.pid}')
    paths = [process]
    for task in process.glob('task/*/children'):
        try:
            paths.extend(Path('/proc') / pid for pid in task.read_text().split())
        except (PermissionError, FileNotFoundError):
            pass
    for path in paths:
        name = 'broker' if path == process else 'curl'
        if name == 'curl':
            try:
                targets = {os.readlink(fd) for fd in (path / 'fd').iterdir()}
                listeners = (' ' + str(broker.sock), ' ' + str(broker.sock.with_name('control.sock')))
                rows = [row.split() for row in Path('/proc/net/unix').read_text().splitlines()
                        if row.endswith(listeners)]
                sockets = {f'socket:[{row[6]}]' for row in rows}
                if sockets & targets or any(t.startswith(('/dev/tty', '/dev/pts/')) for t in targets):
                    broker.checked.add('INHERITED')
                if sockets and targets:
                    broker.checked.add('curl/fd')
                    for row in rows:
                        if row[3] == '00010000':  # listening, not just an accepted connection
                            broker.checked.add('listener/' + Path(row[-1]).name)
            except (PermissionError, FileNotFoundError):
                pass
        for field in ('cmdline', 'environ'):
            try:
                data = (path / field).read_bytes()
                if any(value in data for value in MARKERS):
                    broker.checked.add('LEAK')
                broker.checked.add(f'{name}/{field}')
            except (PermissionError, FileNotFoundError):
                pass  # PR_SET_DUMPABLE and procfs restrictions may hide these.


class Handler(BaseHTTPRequestHandler):
    def handle(self):
        try:
            super().handle()
        except (ConnectionError, ssl.SSLError):
            # A failed certificate check may close TLS before any HTTP request.
            if getattr(self, 'raw_requestline', None):
                raise

    def log_message(self, *args):
        pass

    def reply(self, status, **body):
        if self.server.broker:
            check_processes(self.server.broker)
        data = json.dumps(body).encode()
        self.send_response(status)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def do_POST(self):
        site = self.server
        site.calls.append(self.path)
        body = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
        if self.path == '/config/cloud/sample':
            if self.headers.get('x-access-tokens') != site.token:
                return self.reply(401)
            if body['config']['cloud']['sample']['type'] != 'fixture':
                return self.reply(400)
            return self.reply(201 if site.name == 'lab' else 403)
        if self.path != '/token' or body != dict(username=site.name, password=site.password):
            return self.reply(401, message=site.password)
        site.expiry = int(time.time()) + site.ttl
        payload = json.dumps(dict(exp=site.expiry)).encode()
        encoded = base64.urlsafe_b64encode(payload).decode().rstrip('=')
        site.token = f'e30.{encoded}.{marker()}'
        self.reply(201, token=site.token)

    def do_GET(self):
        site = self.server
        site.calls.append(self.path)
        if self.path == '/version':
            return self.reply(200, version='fixture')
        if self.headers.get('x-access-tokens') != site.token:
            return self.reply(401, message=site.password)
        if self.path == '/config/cloud/sample/_delete':
            return self.reply(204 if site.name == 'lab' else 403)
        if self.path == '/fixture/extension?value=a%26b':
            return self.reply(200, custom=True)
        if site.numeric_echo:
            number = int(site.password)
            if self.path == '/whoami':
                return self.reply(200, user=site.name, admin=number)
            node = dict(name='n1', switch=number) if self.path == '/config/node' else dict(
                name='n1', interfaces=[dict(interface='eth0', mtu=number)])
            return self.reply(200, config=dict(node=dict(n1=node)))
        if self.path in ('/config/node', '/config/node/n1'):
            return self.reply(200, config=dict(node=dict(n1=dict(name='n1', status='up'))))
        if self.path != '/whoami':
            return self.reply(404)
        if site.failure:
            return self.reply(site.failure, user=site.password, message=site.password, token=site.token)
        if site.pause_whoami:
            started, resume, stopping = site.pause_whoami
            site.pause_whoami = None
            started.set()
            if not resume.wait(timeout=10):
                return self.reply(500)
            if stopping:
                return  # The interrupted broker has closed the HTTP connection.
        self.reply(200, user=site.name, id=7, source='local', admin=False, usergroups={})


@contextmanager
def cluster(home, name):
    cert, key = home / f'{name}.pem', home / f'{name}.key'
    subprocess.run(['openssl', 'req', '-x509', '-newkey', 'rsa:2048', '-nodes',
                    '-days', '1', '-subj', f'/CN={name}', '-addext', f'subjectAltName=IP:{HOST}',
                    '-out', cert, '-keyout', key], check=True, stderr=subprocess.DEVNULL)
    tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    tls.load_cert_chain(cert, key)
    key.unlink()
    cert.chmod(0o644)
    with HTTPServer((HOST, 0), Handler) as site:
        site.socket = tls.wrap_socket(site.socket, server_side=True)
        site.config = dict(endpoint=f'https://{HOST}:{site.server_port}', username=name, ca=str(cert))
        site.name, site.password, site.token = name, marker(), ''
        site.calls, site.failure, site.ttl = [], None, 3600
        site.broker = None
        site.pause_whoami = None
        site.numeric_echo = False
        thread = threading.Thread(target=site.serve_forever, daemon=True)
        thread.start()
        try:
            yield site
        finally:
            site.shutdown()
            thread.join()


@contextmanager
def as_peer(uid):
    if uid is None:
        yield
        return
    os.setegid(SERVICE)
    os.seteuid(uid)
    try:
        yield
    finally:
        os.seteuid(0)
        os.setegid(0)


def run_as(uid):
    return {} if uid is None else dict(user=uid, group=SERVICE, extra_groups=[])


class Broker:
    def __init__(self, home, single):
        self.home = home
        self.checked = set()
        self.sock = home / 'broker.sock'
        self.client = None if single else CLIENT
        self.env = dict(HOME=str(home), TMPDIR=str(home), PATH='/usr/bin:/bin', LANG='C.UTF-8')
        self.exe = home / 'luna-broker-test'
        for binary in (self.exe, home / 'luna'):
            shutil.copy(BUILD / binary.name, binary)
            binary.chmod(0o755)
        self.settings = home / 'luna.sexp'
        self.settings.write_text('(:profile :lab :profiles ((:native :credential-source :ini)' + ''.join(
            f'(:{profile} :credential-source :broker :socket "{self.sock}")'
            for profile in ('lab', 'west', 'badca', 'badhost')) + '))')
        self.settings.chmod(0o644)

    def send_control(self, conn, *fields):
        body = '\n'.join(('1', 'fixture', str(self.uid), *fields)).encode()
        conn.sendall(len(body).to_bytes(2, 'big') + body)

    def reply(self, conn):
        def receive(size):
            data = bytearray()
            while len(data) < size:
                chunk = conn.recv(size - len(data))
                if not chunk:
                    raise EOFError('Truncated control reply')
                data.extend(chunk)
            return bytes(data)

        length = int.from_bytes(receive(2), 'big')
        fields = check_output(receive(length)).decode().split('\n')
        assert fields[:3] == ['1', 'fixture', str(self.uid)]
        return fields[3:]

    @contextmanager
    def control(self, *fields):
        with socket.socket(socket.AF_UNIX) as conn:
            conn.settimeout(15)
            conn.connect(str(self.home / 'control.sock'))
            self.send_control(conn, *fields)
            yield conn

    def unlock(self, profile, password, duration='8h'):
        with self.control('unlock', profile, duration) as conn:
            assert self.reply(conn)[:2] == ['prompt', profile]
            self.send_control(conn, 'password', password)
            assert self.reply(conn) in (['unlocked'], ['failed'])

    def status(self):
        with self.control('status') as conn:
            reply = self.reply(conn)
            assert reply[0] == 'status'
            return dict(zip(reply[1::3], reply[2::3], strict=True))

    @contextmanager
    def running(self, profiles, uid, *, exit_code=None):
        self.uid = uid
        config = self.home / 'config.json'
        config.write_text(json.dumps(dict(uid=uid, socket=str(self.sock), profiles=profiles)))
        config.chmod(0o644)
        files = set(self.home.rglob('*'))
        args = [self.exe, config]
        if self.client is None:
            args.append('--single-uid')
        with subprocess.Popen(args, cwd=self.home, stdin=subprocess.DEVNULL,
                              env=dict(self.env, SSLKEYLOGFILE=str(self.home / 'forbidden-key-log')),
                              stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                              **run_as(SERVICE if self.client else None)) as process:
            self.process = process
            try:
                deadline = time.monotonic() + 15
                while not (self.home / 'control.sock').is_socket():
                    assert process.poll() is None and time.monotonic() < deadline, 'Broker startup failed'
                    time.sleep(0.02)
                assert self.sock.is_socket() and self.sock.stat().st_mode & 0o777 == 0o660
                assert self.status() == dict.fromkeys(profiles, 'locked')
                yield
                if exit_code is None:
                    process.terminate()
                    exit_code = 128 + signal.SIGTERM
                assert process.wait(timeout=10) == exit_code
                check_output(process.stdout.read())
            finally:
                if process.poll() is None:
                    process.kill()
        assert files == set(self.home.rglob('*')), 'Unexpected files or socket after shutdown'

    def cli(self, profile, success, command='access whoami'):
        result = subprocess.run([self.home / 'luna', '--profile-file', self.settings, '--profile',
                                 profile, *command.split()], cwd=self.home, env=self.env,
                                capture_output=True, stdin=subprocess.DEVNULL, timeout=15,
                                **run_as(self.client))
        check_output(result.stdout + result.stderr)
        assert (result.returncode == 0) == success, f'{profile}: exit {result.returncode}'
        if success:
            if profile == 'native':
                assert b'iniuser' in result.stdout
                return
            if command == 'access whoami':
                assert profile.encode() in result.stdout
            elif '--raw' in command:
                return json.loads(result.stdout)

    @contextmanager
    def pending(self, data, denied=False, incomplete=False):
        with socket.socket(socket.AF_UNIX) as conn:
            conn.settimeout(10)
            with as_peer(DENIED if denied and self.client else self.client):
                conn.connect(str(self.sock))
            try:
                conn.sendall(data)
                if not incomplete:
                    conn.shutdown(socket.SHUT_WR)
            except (BrokenPipeError, ConnectionResetError):
                pass
            yield conn

    def request(self, data, **options):
        with self.pending(data, **options) as conn:
            return read_status(conn)


def read_status(conn):
    result = b''
    try:
        while chunk := conn.recv(4096):
            result += chunk
            assert len(result) <= 20 * 1024 * 1024
    except ConnectionResetError:
        pass
    check_output(result)
    if result:
        assert result.endswith(b'\n') and result.count(b'\n') == 1
        return json.loads(result)['status']
    return None


def frame(**changes):
    request = dict(profile='lab', method='GET', path='/whoami', query=None, body=None, timeout=20)
    return json.dumps(request | changes).encode() + b'\n'


def prepare_ini(broker, site):
    # Only this unrelated, disposable INI login should ever get a token cache.
    directory = broker.home / '.luna'
    directory.mkdir(mode=0o700)
    ini = directory / 'luna.ini'
    ini.write_text(f'[API]\nPROTOCOL=https\nENDPOINT={HOST}:{site.server_port}\n'
                   f'VERIFY_CERTIFICATE=yes\nCA_FILE={site.config["ca"]}\n'
                   f'USERNAME={site.name}\nPASSWORD={site.password}\n')
    ini.chmod(0o600)
    if broker.client:
        os.chown(directory, CLIENT, SERVICE)
        os.chown(ini, CLIENT, SERVICE)
    broker.cli('native', True)
    assert site.calls == ['/version', '/token', '/whoami']
    site.calls.clear()


def check_lock_priority(broker, lab):
    before = lab.calls[:]
    started, resume = threading.Event(), threading.Event()
    lab.pause_whoami = started, resume, False
    with broker.pending(frame()) as current:
        assert started.wait(timeout=10), 'First request did not reach /whoami'
        with broker.pending(frame()) as queued:
            with broker.control('lock', 'lab') as lock:
                resume.set()
                assert read_status(current) == 'ok'
                assert broker.reply(lock) == ['lock', 'lab', '1', '0']
            assert read_status(queued) == 'denied'
    assert lab.calls == before + ['/whoami']


def check_stalled_reads(broker, lab):
    for data in (b'', frame()[:8], frame()):
        broker.unlock('lab', lab.password)
        before = lab.calls[:]
        with broker.pending(data, incomplete=True) as stalled, broker.pending(frame()) as queued:
            time.sleep(0.2)  # Let the broker start waiting for data or EOF.
            start = time.monotonic()
            with broker.control('lock', 'lab') as lock:
                assert broker.reply(lock) == ['lock', 'lab', '1', '0']
            assert time.monotonic() - start < 2, 'Lock waited for the peer deadline'
            assert read_status(stalled) is None
            assert read_status(queued) == 'denied'
        assert lab.calls == before


def check_unlock(broker, lab):
    broker.unlock('lab', lab.password)
    before = lab.calls[:]
    broker.unlock('lab', marker() + '"' + marker())
    assert broker.request(frame()) == 'denied'
    ca = Path(lab.config['ca'])
    ca.chmod(0o664)
    try:
        broker.unlock('lab', lab.password)
        assert broker.request(frame()) == 'denied'
    finally:
        ca.chmod(0o644)
    assert lab.calls == before

    original = lab.password
    lab.password = str(10**12 + secrets.randbelow(10**12))
    MARKERS.append(lab.password.encode())
    try:
        broker.unlock('lab', lab.password)
        broker.cli('lab', True)
        lab.numeric_echo = True
        for command in ('access whoami', 'node list', 'node show n1'):
            broker.cli('lab', False, command)
        assert lab.calls[-3:] == ['/whoami', '/config/node', '/config/node/n1']
    finally:
        lab.numeric_echo = False
        lab.password = original


def check_shutdown(broker, profiles, uid, lab):
    for sig in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
        for state in ('idle', 'prompt', 'http'):
            with broker.running(profiles, uid, exit_code=128 + sig), ExitStack() as pending:
                if state == 'prompt':
                    conn = pending.enter_context(broker.control('unlock', 'lab', '8h'))
                    assert broker.reply(conn)[:2] == ['prompt', 'lab']
                elif state == 'http':
                    broker.unlock('lab', lab.password)
                    started, resume = threading.Event(), threading.Event()
                    lab.pause_whoami = started, resume, True
                    pending.enter_context(broker.pending(frame()))
                    pending.callback(resume.set)
                    assert started.wait(timeout=10)
                broker.process.send_signal(sig)
                assert broker.process.wait(timeout=5) == 128 + sig, (sig, state)
    with broker.running(profiles, uid, exit_code=128 + signal.SIGTERM), broker.pending(b'', incomplete=True):
        time.sleep(0.2)
        broker.process.terminate()
        assert broker.process.wait(timeout=2) == 128 + signal.SIGTERM


def exercise(broker, lab, west, ini, lode):
    prepare_ini(broker, ini)
    lab.broker = west.broker = broker
    profiles = dict(lab=lab.config, west=west.config, badca=lab.config | dict(ca=west.config['ca']))
    # The certificate has an IP SAN only, so hostname verification must reject localhost.
    profiles['badhost'] = lab.config | dict(endpoint=f'https://localhost:{lab.server_port}')
    uid = broker.client or os.getuid()
    with broker.running(profiles, uid):
        broker.cli('lab', False)
        for profile in ('badca', 'badhost'):
            broker.unlock(profile, lab.password)
            broker.cli(profile, False)
        assert not lab.calls and not west.calls
        lab.ttl = 3
        broker.unlock('lab', lab.password)
        assert lab.calls == ['/token']
        lab.ttl = 3600
        broker.cli('lab', True)
        broker.unlock('west', marker())
        broker.cli('west', False)
        broker.unlock('west', west.password)
        broker.cli('west', True)
        listing = broker.status()
        assert listing['lab'] == listing['west'] == 'unlocked'
        before = lab.calls[:], west.calls[:]
        for data in (b'not json\n', frame()[:-1], frame() * 2, frame(profile='missing'),
                     frame(headers={'x-access-tokens': 'override'}), frame(endpoint=west.config['endpoint']),
                     frame(path='//another.host'), frame(path='/config/../token'), frame(timeout=181),
                     frame(policy='admin'), frame(operation='access login')):
            assert broker.request(data) in (None, 'invalid', 'denied')
        # A valid JSON request without EOF must time out before dispatch.
        assert broker.request(frame(), incomplete=True) in (None, 'invalid')
        if broker.client:
            with as_peer(CLIENT):
                for path in (broker.home, broker.exe, broker.home / 'config.json'):
                    assert not os.access(path, os.W_OK, effective_ids=True)
                assert not os.access(f'/proc/{broker.process.pid}/mem', os.R_OK, effective_ids=True)
            assert broker.request(frame(), denied=True) in (None, 'denied')
        assert before == (lab.calls, west.calls)
        time.sleep(max(0, lab.expiry + 0.1 - time.time()))
        assert broker.request(frame()) == 'ok'
        assert lab.calls == ['/token', '/whoami', '/token', '/whoami']
        for code in (401, 403):
            lab.failure = code
            broker.cli('lab', False)
            lab.failure = None
            broker.cli('west', True)
            broker.cli('lab', True)
        assert lab.calls[4:] == ['/whoami', '/token', '/whoami', '/whoami', '/whoami']
        assert west.calls == ['/token', '/token', '/whoami', '/whoami', '/whoami']
        assert broker.cli('lab', True, 'node list --raw')['n1']['name'] == 'n1'
        assert broker.cli('lab', True, 'node show n1 --raw')['name'] == 'n1'
        # Both accounts reach the same routes. Only the controller grants the writes.
        for site in (lab, west):
            before = len(site.calls)
            broker.cli(site.name, site is lab, 'cloud add sample --type fixture')
            broker.cli(site.name, site is lab, 'cloud remove sample')
            assert site.calls[before:] == ['/config/cloud/sample'] * 2 + ['/config/cloud/sample/_delete']
        assert broker.request(frame(path='/fixture/extension', query={'value': 'a&b'})) == 'ok'
        assert lab.calls[-1] == '/fixture/extension?value=a%26b'
        if lode:
            with tempfile.TemporaryDirectory() as home:
                result = subprocess.run(lode, env=dict(broker.env, HOME=home, TMPDIR=home,
                                                       LUNA_TEST_SETTINGS=str(broker.settings)),
                                        capture_output=True, stdin=subprocess.DEVNULL, timeout=90)
                check_output(result.stdout + result.stderr)
                result.check_returncode()
            writes = ['/whoami', '/config/cloud/sample', '/config/cloud/sample']
            assert lab.calls[-4:] == writes + ['/config/node/n1']
            assert west.calls[-3:] == writes
            print('Lode tool calls passed against both unlocked profiles and one locked profile')
        # Refuse HTTP success responses that echo secrets into ordinary fields.
        lab.failure = 200
        broker.cli('lab', False)
        lab.failure = None
        assert not ini.calls
        ini.failure = 403
        before = lab.calls[:], west.calls[:]
        broker.cli('native', False)
        assert before == (lab.calls, west.calls)
        ini.failure = None
        assert ini.calls == ['/version', '/whoami']
        ini.calls.clear()
        check_lock_priority(broker, lab)
        broker.cli('lab', False)
        broker.cli('west', True)
        broker.unlock('lab', lab.password, '3s')
        assert broker.status()['lab'] == 'unlocked'
        # A request partway through the session must not reset its lifetime.
        time.sleep(1.5)
        assert broker.request(frame()) == 'ok'
        before = lab.calls[:]
        time.sleep(1.7)
        assert broker.request(frame()) == 'denied'
        assert lab.calls == before
        broker.cli('west', True)
        check_stalled_reads(broker, lab)
        check_unlock(broker, lab)
    broker.cli('lab', False)
    assert not ini.calls
    broker.cli('native', True)
    assert ini.calls == ['/version', '/whoami']
    with broker.running(profiles, uid):
        broker.cli('west', False)
    if not broker.client:
        with broker.running(profiles, uid + 1):
            broker.unlock('lab', lab.password)
            before = lab.calls[:]
            assert broker.request(frame()) in (None, 'denied')
            assert before == lab.calls
    check_shutdown(broker, profiles, uid, lab)
    assert 'INHERITED' not in broker.checked, 'Broker socket or terminal inherited by curl'
    assert 'LEAK' not in broker.checked, 'Credential marker in process arguments or environment'
    print('Inspected fixture /proc entries:', ', '.join(sorted(broker.checked)) or 'none accessible')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--single-uid', action='store_true', help='Use one UID for the test fixture')
    parser.add_argument('--lode', nargs=argparse.REMAINDER, help='Run SDK checks against the fixture')
    args = parser.parse_args()
    single = args.single_uid
    if single:
        assert os.getuid() != 0
    else:
        assert os.getuid() == 0 and Path('/proc/self/uid_map').read_text().split()[1] != '0'
    with tempfile.TemporaryDirectory(dir='/tmp') as temp:
        home = Path(temp)
        if not single:
            os.chown(home, SERVICE, SERVICE)
        home.chmod(0o750)
        with ExitStack() as stack:
            sites = [stack.enter_context(cluster(home, name)) for name in ('lab', 'west', 'iniuser')]
            exercise(Broker(home, single), *sites, args.lode)
    print('Broker HTTPS and CLI integration passed:', 'single UID' if single else 'separate UIDs')


if __name__ == '__main__':
    if not __debug__:
        raise SystemExit('Run with assertions enabled')
    main()
