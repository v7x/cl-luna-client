"""Compare the two clients over HTTPS against disposable Luna daemon instances."""
import json
import logging
import os
from pathlib import Path
import secrets
import subprocess
import sys
import tempfile
import threading

from werkzeug.serving import WSGIRequestHandler, make_server

ROOT = Path(__file__).resolve().parents[1]
DAEMON = ROOT / 'luna-src/luna2-daemon'
CLI = ROOT / 'luna-src/luna2-cli'
LISP = ROOT / 'build/luna'
HOST = '127.0.0.1'

# role, command, expected exit code. State changes are applied once per database.
CASES = [
    ('luna', 'access whoami --raw', 0),
    ('luna', 'node list --raw', 0),
    ('luna', 'node list --csv name', 0),
    ('luna', 'cloud add lab --type old', 0),
    ('luna', 'cloud show lab --raw', 0),
    ('luna', 'cloud change lab --type new', 0),
    ('luna', 'cloud list --raw', 0),
    ('luna', 'cloud remove lab', 0),
    ('luna', 'cloud show lab --raw', 1),
    ('reader', 'access whoami --raw', 0),
    ('reader', 'node show node001 --raw', 1),
]

# Avoid the Python package's privileged install-time bootstrap. Use the real
# console entry point, parser, HTTP stack, credential files and presentation.
REFERENCE = '''
import sys, types
package = sys.modules['luna'] = types.ModuleType('luna')
package.__path__ = [sys.argv.pop(1)]
from luna.cli import run_tool
run_tool()
'''


def guard(event, args):
    if event in ('socket.connect', 'os.system', 'os.fork'):
        raise RuntimeError('Unexpected outbound connection or system command')
    if event == 'subprocess.Popen' and threading.current_thread() != threading.main_thread():
        raise RuntimeError('Unexpected daemon subprocess')


def application(home, passwords):
    # The daemon's own test bootstrap replaces deployment configuration only.
    import conftest
    from utils.log import Log
    from utils import database
    from utils.database import Database
    from utils.dbstructure import DBStructure
    from utils.helper import Helper

    stub = sys.modules['common.constant']
    stub.LOGGER = Log.get_logger()
    config = stub.CONSTANT
    config['API'].update(EXPIRY='3600', PASSWORD=passwords['luna'], SECRET_KEY=secrets.token_hex())
    config['AUTH'] = {'CHAIN': 'local'}
    config['AUDIT'] = {'LOGFILE': str(home / 'audit.log')}
    config['PLUGINS']['PLUGINS_DIRECTORY'] = str(DAEMON / 'daemon/plugins')
    config['DATABASE']['DATABASE'] = str(home / 'luna.db')
    conftest._reset_thread_connection(database)
    schema = DBStructure()
    for table in schema.tables:
        Database().create(table, schema.get_database_table_structure(table))
    cluster = Database().insert('cluster', Helper().make_rows({'name': 'sandbox', 'access': '744'}))
    controller = Database().insert('controller', Helper().make_rows(
        {'hostname': 'controller', 'clusterid': cluster, 'beacon': 1}))
    Database().insert('ipaddress', Helper().make_rows(
        {'tableref': 'controller', 'tablerefid': controller, 'ipaddress': HOST}))
    Database().insert('node', Helper().make_rows({'name': 'node001', 'access': '700'}))
    Database().insert('group', Helper().make_rows({'name': 'compute', 'access': '700'}))
    # Import after creating the SQLite file. Don't invoke Gunicorn startup hooks
    # (provisioning, background workers and system service management).
    from luna import daemon
    client = daemon.test_client()
    login = client.post('/token', json={'username': 'luna', 'password': passwords['luna']})
    if login.status_code != 201:
        raise RuntimeError('Fixture login failed')
    created = client.post('/config/user/reader',
                          headers={'x-access-tokens': json.loads(login.data)['token']},
                          json={'config': {'user': {'reader': {'password': passwords['reader']}}}})
    if created.status_code != 201:
        raise RuntimeError(f'Fixture user creation failed: HTTP {created.status_code}')
    return daemon


def inventory(home, port, password, env, requests, cert):
    script = ROOT.parent / 'cl-credentials/luna/daemon-test.lisp'
    tools = {k: os.environ[k] for k in ('CL_CREDENTIALS_AGE', 'CL_CREDENTIALS_KEYGEN') if k in os.environ}
    args = [str(port), cert]
    if '--clusterctl' in sys.argv[1:]:
        args.append('--clusterctl')
    result = subprocess.run(['sbcl', '--script', script, *args], input=password + '\n',
                            capture_output=True, text=True, env={**env, **tools}, cwd=home, timeout=90)
    expected = [('POST', '/token', 201), ('GET', '/config/node', 200)] * 2
    expected += [('POST', '/token', 201), ('GET', '/config/group', 200)]
    if '--clusterctl' in sys.argv[1:]:
        expected += [('POST', '/token', 201), ('GET', '/config/node', 200)] * 2
    if result.returncode or requests != expected or any((home / '.luna').iterdir()):
        raise RuntimeError(f'Named inventory failed: exit {result.returncode}, trace {requests}')
    print('PASS named Luna inventory: standalone, one-shot and delegated', flush=True)
    if '--clusterctl' in sys.argv[1:]:
        print('PASS clusterctl Luna CA: foreground and installed registrations', flush=True)


def native_login(home, endpoint, cert, password, env, requests):
    personal = home / '.luna'
    ini = personal / 'luna.ini'
    invalid = home / 'invalid.pem'
    invalid.write_text('invalid PEM')
    for target, ca in [(endpoint, invalid), (endpoint.replace(HOST, 'localhost'), cert), (endpoint, cert)]:
        settings = f'[API]\nENDPOINT={target}\nPROTOCOL=https\nVERIFY_CERTIFICATE=yes\nCA_FILE={ca}\n'
        ini.write_text(settings)
        requests.clear()
        result = subprocess.run([LISP, '--policy', 'admin', 'access', 'login', 'luna'],
                                input=password + '\n', capture_output=True, text=True, env=env, cwd=home, timeout=30)
        if target == endpoint and ca == cert:
            if result.returncode or requests != [('POST', '/token', 201)]:
                raise RuntimeError(f'Native CA login failed: exit {result.returncode}, trace {requests}')
        elif result.returncode != 1 or requests or ini.read_text() != settings or (personal / 'token').exists():
            raise RuntimeError('Expected native TLS refusal before login')
    print('PASS native Luna CA: login, invalid PEM and hostname mismatch', flush=True)


def exercise(home, program, tls):
    home.mkdir(mode=0o700)
    personal = home / '.luna'
    personal.mkdir(mode=0o700)
    passwords = {role: secrets.token_hex() for role in ('luna', 'reader')}
    app = application(home, passwords)
    env = dict(HOME=str(home), PATH='/usr/bin:/bin', LANG='C.UTF-8', NO_COLOR='1')
    if home.name == 'python':
        env['CURL_CA_BUNDLE'] = tls[0]
    results = []
    requests = []

    class Trace(WSGIRequestHandler):
        def log_request(self, code='-', size='-'):
            # The Python parser eagerly probes the daemon and discovers controllers.
            # Compare the actual operations, including token acquisition and refusals.
            if current is None or self.path not in ('/version', '/config/cluster'):
                requests.append((self.command, self.path, int(code)))

    with make_server(HOST, 0, app, ssl_context=tls, request_handler=Trace) as server:
        endpoint = f'{HOST}:{server.server_port}'
        print(f'{home.name}: https://{endpoint}, {len(list(app.url_map.iter_rules()))} routes', flush=True)
        current = None
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            if home.name == 'lisp':
                if '--inventory' in sys.argv[1:]:
                    inventory(home, server.server_port, passwords['luna'], env, requests, tls[0])
                native_login(home, endpoint, tls[0], passwords['luna'], env, requests)
            for role, args, code in CASES:
                if role != current:
                    (personal / 'token').unlink(missing_ok=True)
                    # Reuse the INI saved by native login, forcing fresh token acquisition.
                    if home.name == 'python' or role != 'luna':
                        ca = f'CA_FILE={tls[0]}\n' if home.name == 'lisp' else ''
                        (personal / 'luna.ini').write_text(
                            f'[API]\nUSERNAME={role}\nPASSWORD={passwords[role]}\nENDPOINT={endpoint}\n'
                            f'PROTOCOL=https\nVERIFY_CERTIFICATE=yes\n{ca}')
                    current = role
                requests.clear()
                policy = ['--policy', 'admin'] if home.name == 'lisp' and args == 'cloud remove lab' else []
                result = subprocess.run([*program, *policy, *args.split()], env=env, cwd=home,
                                        capture_output=True, text=True, timeout=30)
                if result.returncode != code:
                    raise RuntimeError(f'{home.name} {role} {args}: exit {result.returncode}, expected {code}')
                if code == 0 and '--raw' in args:
                    data = json.loads(result.stdout)
                    if args.startswith('access') and (data['user'] != role or data['admin'] != (role == 'luna')):
                        raise RuntimeError('Unexpected identity')
                    if args.startswith('cloud list') and data['lab']['type'] != 'new':
                        raise RuntimeError('Cloud update did not persist')
                if not requests or any(status >= 500 for _, _, status in requests):
                    raise RuntimeError(f'Unexpected daemon trace for {args}: {requests}')
                if code and requests[-1][2] not in (403, 404):
                    raise RuntimeError(f'Expected daemon refusal for {args}: {requests}')
                results.append((result.returncode, result.stdout, result.stderr, tuple(requests)))
        finally:
            server.shutdown()
            thread.join()
    return results


def main():
    if os.geteuid() == 0 or Path('/trinity').exists() or Path('/var/log/luna').exists():
        raise SystemExit('Use an unprivileged local development host without Luna installed')
    sys.path[:0] = [str(DAEMON / part) for part in ('tests', 'daemon')]
    os.umask(0o077)
    logging.disable(logging.WARNING)
    with tempfile.TemporaryDirectory() as folder:
        root = Path(folder)
        os.chdir(root)
        os.environ['HOME'] = folder
        cert, key = str(root / 'test.crt'), str(root / 'test.key')
        subprocess.run(['openssl', 'req', '-x509', '-newkey', 'rsa:2048', '-noenc', '-days', '1',
                        '-subj', '/CN=fixture.invalid', '-addext', f'subjectAltName=IP:{HOST}',
                        '-out', cert, '-keyout', key], check=True, capture_output=True)
        if '--clusterctl' in sys.argv[1:]:
            subprocess.run(['openssl', 'req', '-x509', '-newkey', 'rsa:2048', '-noenc', '-days', '1',
                            '-subj', '/CN=unrelated', '-out', root / 'other.crt', '-keyout', os.devnull],
                           check=True, capture_output=True)
        sys.addaudithook(guard)
        reference = [sys.executable, '-B', '-c', REFERENCE, str(CLI / 'luna')]
        expected = exercise(root / 'python', reference, (cert, key))
        actual = exercise(root / 'lisp', [LISP], (cert, key))
        for (role, command, _), ref, obs in zip(CASES, expected, actual, strict=True):
            # Assert the native client's intentional replacement of daemon text.
            # The request/response trace must still exactly match the reference.
            http_status = ref[3][-1][2]
            if command == 'cloud add lab --type old':
                ref = (ref[0], f'HTTP {http_status}\n', ref[2], ref[3])
            elif command == 'cloud change lab --type new':
                ref = (ref[0], f'Cloud lab is updated. HTTP {http_status}\n', ref[2], ref[3])
            elif ref[0] == 1:
                ref = (ref[0], ref[1], f'HTTP {http_status}.\n', ref[3])
            if command in ('node list --raw', 'cloud show lab --raw', 'cloud list --raw') and ref[0] == 0:
                projected = json.loads(ref[1])
                rows = [projected] if command == 'cloud show lab --raw' else projected.values()
                omitted = ('comment',)
                if command == 'node list --raw':
                    omitted += ('disklayout', 'kerneloptions', 'mounts', 'osimage_filter',
                                'partscript', 'postscript', 'prescript', 'scripts')
                for row in rows:
                    for field in omitted:
                        row.pop(field, None)
                ref = (ref[0], projected, ref[2], ref[3])
                obs = (obs[0], json.loads(obs[1]), obs[2], obs[3])
            if ref != obs:
                fields = ('exit', 'stdout', 'stderr', 'requests')
                different = [key for key, a, b in zip(fields, ref, obs) if a != b]
                raise RuntimeError(f'{role} {command}: mismatch in {different}')
            print(f'PASS {role}: {command} (exit {obs[0]})')


if __name__ == '__main__':
    main()
