"""Destructive system test for a disposable, offline two-boot VM only.

Boot with systemd, luna_broker_test=1, only loopback, an unprivileged builder
with passwordless sudo and a trusted checkout (including build/luna), plus
fresh alice, bob and eve logins. As guest root in that checkout run
python3 -Bu tools/broker_systemd.py first, reboot, then repeat with second.
Discard the disk afterwards. Never print captured broker or controller output.
"""
from contextlib import ExitStack, contextmanager
import fcntl
import hashlib
import os
from pathlib import Path
import pwd
import select
import signal
import socket
import stat
import subprocess
import sys
import termios
import threading
import time
from types import SimpleNamespace

from broker_daemon import BUILD, check_output, cluster, frame, read_status


BROKER = Path('/usr/local/bin/luna-broker')
CTL = Path('/usr/local/bin/luna-brokerctl')
UNIT = Path('/etc/systemd/system/luna-broker@.service')
CONFIG = Path('/etc/luna-broker')
FIXTURE = Path('/etc/luna-broker-test')
ALICE, BOB = 'luna-broker@alice.service', 'luna-broker@bob.service'
RUNTIME = Path('/run/luna-alice')


def identity(user):
    account = pwd.getpwnam(user)
    return dict(user=account.pw_uid, group=account.pw_gid,
                extra_groups=os.getgrouplist(user, account.pw_gid),
                env=dict(HOME=account.pw_dir, USER=user, LOGNAME=user,
                         PATH=os.environ['PATH'], LANG='C.UTF-8'))


def run(*args, user='root', success=True):
    result = subprocess.run(args, stdin=subprocess.DEVNULL, capture_output=True,
                            timeout=300, **identity(user))
    check_output(result.stdout + result.stderr)
    assert (result.returncode == 0) == success, (args[0], result.returncode)
    return result.stdout.strip()


def package(*args, remove=False, success=True):
    script = './uninstall-broker.sh' if remove else './install-broker.sh'
    run('sh', script, *args, user='builder', success=success)


class Terminal:
    def expect(self, prompt):
        data = b''
        deadline = time.monotonic() + 15
        while not data.endswith(prompt):
            ready, _, _ = select.select([self.tty], [], [], max(0, deadline - time.monotonic()))
            if not ready or self.process.poll() is not None:
                raise RuntimeError(f'Missing terminal prompt {prompt!r}, exit {self.process.poll()}')
            data += os.read(self.tty, 4096)
            assert len(data) < 65536
        return check_output(data)

    def send(self, line):
        os.write(self.tty, line.encode() + b'\n')

    def password(self, login, site, profile='lab'):
        text = self.expect(b'Password: ')
        for field in (login, profile, site.name, site.config['endpoint']):
            assert field.encode() in text
        deadline = time.monotonic() + 2
        while termios.tcgetattr(self.tty)[3] & termios.ECHO:
            assert time.monotonic() < deadline, 'Password prompt left echo enabled'
            time.sleep(0.01)

    def finish(self, success=True):
        code = self.process.wait(timeout=45)
        output = b''
        while select.select([self.tty], [], [], 0)[0]:
            output += os.read(self.tty, 4096)
        check_output(output)
        assert termios.tcgetattr(self.tty)[3] & termios.ECHO
        assert (code == 0) == success, code
        return b' '.join(output.split())


@contextmanager
def terminal(*args, user='root'):
    session = Terminal()
    session.tty, session.slave = os.openpty()
    slave = session.slave
    try:
        os.fchown(slave, pwd.getpwnam(user).pw_uid, -1)
        with subprocess.Popen(['setsid', '--ctty', *args], stdin=slave, stdout=slave,
                              stderr=slave, **identity(user)) as session.process:
            try:
                yield session
            finally:
                if session.process.poll() is None:
                    session.process.kill()
    finally:
        os.close(slave)
        os.close(session.tty)


def control(*args, success=True, user='root'):
    with terminal(CTL, *args, user=user) as session:
        return session.finish(success)


def remaining(login):
    status = control('status', login)
    prefix = login.encode() + b' reachable lab unlocked '
    seconds = status.split(prefix, 1)[1].split()[0]
    assert seconds.endswith(b's')
    return int(seconds[:-1])


def unlock(login, site):
    with terminal(CTL, 'unlock', login, 'lab') as session:
        session.password(login, site)
        session.send(site.password)
        session.finish()


def cli(login, success):
    # Start a fresh client session each time, with current supplementary groups.
    settings = FIXTURE / f'{login}.sexp'
    settings.write_text(f'(:profile :lab :profiles ((:lab :credential-source :broker '
                        f':socket "/run/luna-{login}/broker.sock")))')
    result = run('setsid', BUILD / 'luna', '--profile-file', settings, 'access', 'whoami',
                 user=login, success=success)
    if success:
        assert login.encode() in result


def metadata(path, uid, gid, mode):
    info = path.lstat()
    assert (info.st_uid, info.st_gid, info.st_mode) == (uid, gid, mode), path


def pid(unit):
    return int(run('systemctl', 'show', '-p', 'MainPID', '--value', unit))


def ready(login, previous=0):
    unit = f'luna-broker@{login}.service'
    directory = Path('/run/luna-' + login)
    data, admin = directory / 'broker.sock', directory / 'control.sock'
    deadline = time.monotonic() + 45
    while not (data.is_socket() and admin.is_socket() and pid(unit) not in (0, previous)):
        assert time.monotonic() < deadline, 'service restart timeout'
        time.sleep(0.2)
    run('systemctl', 'is-enabled', unit)
    run('systemctl', 'is-active', unit)
    service = pwd.getpwnam('luna-' + login)
    uid, gid = service.pw_uid, service.pw_gid
    client = pwd.getpwnam(login).pw_uid
    assert uid != client and gid in os.getgrouplist(login, pwd.getpwnam(login).pw_gid)
    marker = CONFIG / 'systemd' / login
    metadata(marker, 0, 0, stat.S_IFREG | 0o644)
    assert marker.read_text() == f'{client} {uid} {gid}\n'
    metadata(CONFIG / f'{login}.json', 0, gid, stat.S_IFREG | 0o640)
    metadata(CONFIG / 'enrolled' / login, 0, 0, stat.S_IFREG | 0o644)
    metadata(CONFIG / 'locks' / login, uid, 0, stat.S_IFREG | 0o400)
    run('cat', CONFIG / 'locks' / login, user=login, success=False)
    metadata(directory, uid, gid, stat.S_IFDIR | 0o750)
    metadata(data, uid, gid, stat.S_IFSOCK | 0o660)
    metadata(admin, uid, gid, stat.S_IFSOCK | 0o600)
    assert f'{login} reachable lab locked'.encode() in control('status', login)
    cli(login, False)


def check_publication():
    # Use small, distinguishable package versions before provisioning any users.
    # Inject SIGKILL only in a disposable guest copy, never in the installer.
    work = Path('/root/publication')
    (work / 'build').mkdir(parents=True)
    (work / 'broker').mkdir()
    script = Path('broker/package.sh').resolve()
    receipts = CONFIG / 'package'
    artifacts = (BROKER, CTL, UNIT)
    sources = (work / 'build' / BROKER.name, work / 'build' / CTL.name, work / 'broker' / UNIT.name)
    journal = receipts / 'pending'
    destinations = [journal]
    for artifact in artifacts:
        destinations.extend((artifact, receipts / artifact.name))
    for version, destination in enumerate(destinations):
        for path in sources:
            body = Path('broker', UNIT.name).read_bytes() if path == sources[-1] else b'#!/bin/sh\nexit 0\n'
            path.write_bytes(body + f'# {path.name} {version}\n'.encode())
        fault = work / 'interrupt.sh'
        fault.write_text('mv() {\n    command mv "$@"\n'
                         f'    if [ "$3" = "{destination}" ]; then kill -KILL $$; fi\n'
                         '}\n' + script.read_text())
        result = subprocess.run(['sh', fault, 'install', ''], cwd=work,
                                capture_output=True, timeout=60, **identity('root'))
        assert result.returncode == -signal.SIGKILL, (version, result.returncode)
        metadata(journal, 0, 0, stat.S_IFREG | 0o600)
        if version == 1:
            # Even recovery must refuse a changed, already-renamed artifact.
            original = BROKER.read_bytes()
            BROKER.write_bytes(b'modified')
            run('sh', script, 'adopt', 'absent', '0', success=False)
            assert journal.exists() and BROKER.read_bytes() == b'modified'
            BROKER.write_bytes(original)
        # Recovery precedes login lookup. This deliberately invalid request
        # cannot initiate a second publication and mask an incomplete replay.
        run('sh', script, 'adopt', 'absent', '0', success=False)
        assert not journal.exists()
        for artifact, path in zip(artifacts, sources):
            assert artifact.read_bytes() == path.read_bytes()
            receipt = receipts / artifact.name
            digest = hashlib.sha256(path.read_bytes()).hexdigest()
            assert receipt.read_text() == f'{digest}  {artifact}\n'
    package(remove=True)
    print('Recovery after journal and all six artifact/receipt renames passed')


def check_timeout_dropin():
    # Reproduce Fedora's global service default in the disposable guest. Keep it
    # active for adoption, disable, subsequent provisioning and the second boot.
    vendor = Path('/usr/lib/systemd/system/service.d/10-timeout-abort.conf')
    default = '# Service-wide stop policy\n\n[Service]\nTimeoutStopFailureMode=abort\n'
    if not vendor.exists():
        vendor.parent.mkdir(exist_ok=True)
        vendor.write_text(default + 'RestartSec=20s\n')
        run('systemctl', 'daemon-reload')
        package('--adopt', 'alice', success=False)
        vendor.write_text(default)

    extra = UNIT.parent / (ALICE + '.d') / '90-test.conf'
    extra.parent.mkdir()
    extra.write_text('[Service]\nRestartSec=20s\n')
    run('systemctl', 'daemon-reload')
    package('--adopt', 'alice', success=False)
    assert not (CONFIG / 'systemd' / 'alice').exists() and not RUNTIME.exists()
    extra.unlink()
    extra.parent.rmdir()
    run('systemctl', 'daemon-reload')
    assert run('systemctl', 'show', '-p', 'DropInPaths', '--value', ALICE) == bytes(vendor)


def check_adoption():
    ready('alice')
    package('--user', 'alice', remove=True)
    lock = CONFIG / 'locks' / 'alice'
    lock.unlink()
    run('install', '-d', '-m', '0750', '-o', 'luna-alice', '-g', 'luna-alice', RUNTIME)
    # The retired config-only invocation must not start a second broker.
    run(BROKER, CONFIG / 'alice.json', user='luna-alice', success=False)
    assert not (RUNTIME / 'broker.sock').exists()
    RUNTIME.rmdir()
    check_timeout_dropin()
    package('--adopt', 'alice')
    ready('alice')
    metadata(lock, pwd.getpwnam('luna-alice').pw_uid, 0, stat.S_IFREG | 0o400)
    package('--user', 'alice', remove=True)
    print('Fedora timeout drop-in adoption, disable and override rejection passed')
    # Refuse adoption while another process holds the lifecycle lock.
    with lock.open('rb') as held:
        fcntl.flock(held, fcntl.LOCK_SH)
        package('--adopt', 'alice', success=False)
        assert lock.stat().st_ino == os.fstat(held.fileno()).st_ino
        assert not (CONFIG / 'systemd' / 'alice').exists() and not RUNTIME.exists()
    print('Service adoption and lifecycle lock exclusion passed')


def provision(alice, bob):
    staging = Path('/home/builder/staged')
    package('--destdir', staging)
    for artifact in (UNIT, BROKER, CTL):
        assert (staging / artifact.relative_to('/')).is_file() and not artifact.exists()
    assert not CONFIG.exists()
    package('--destdir', staging, remove=True)
    assert not any(path.is_file() for path in staging.rglob('*'))
    print('Unprivileged staging and removal passed')
    check_publication()
    for login, site in (('alice', alice), ('bob', bob)):
        args = ['--user', login, '--profile', 'lab', site.config['endpoint'],
                login, '--ca', site.config['ca']]
        if login == 'alice':
            args.extend(['--profile', 'spare', site.config['endpoint'], login, '--ca', site.config['ca']])
        package(*args)
    for artifact in (BROKER, CTL):
        metadata(artifact, 0, 0, stat.S_IFREG | 0o755)
    metadata(UNIT, 0, 0, stat.S_IFREG | 0o644)
    metadata(CONFIG / 'package', 0, 0, stat.S_IFDIR | 0o700)
    package('--user', 'luna-alice', '--profile', 'lab', alice.config['endpoint'],
            'alice', success=False)
    assert not (CONFIG / 'luna-alice.json').exists()
    run('systemd-analyze', 'verify', UNIT)
    ready('bob')
    check_adoption()
    shared = [BROKER, CTL, UNIT] + [CONFIG / 'package' / p.name for p in (BROKER, CTL, UNIT)]
    before = [p.stat().st_ino for p in shared]
    # Refuse to hand a pre-existing runtime tree to the service manager.
    RUNTIME.mkdir()
    foreign = RUNTIME / 'unrelated'
    foreign.touch()
    original = foreign.stat()
    package('--adopt', 'alice', success=False)
    assert foreign.stat() == original
    foreign.unlink()
    RUNTIME.rmdir()
    run('usermod', '-aG', 'eve', 'luna-alice')
    package('--adopt', 'alice', success=False)
    assert not (CONFIG / 'systemd' / 'alice').exists()
    assert [p.stat().st_ino for p in shared] == before
    assert not (CONFIG / 'package' / 'pending').exists()
    run('usermod', '-G', '', 'luna-alice')
    package('--adopt', 'alice')
    ready('alice')
    config, saved = CONFIG / 'alice.json', CONFIG / 'saved-config'
    config.rename(saved)
    try:
        package('--user', 'luna-alice', '--profile', 'lab', alice.config['endpoint'],
                'alice', success=False)
        assert not (CONFIG / 'luna-alice.json').exists()
        assert 'luna-luna-alice' not in {entry.pw_name for entry in pwd.getpwall()}
        status = control('status', success=False)
        assert b'alice unverified' in status and b'2 users, 1 reachable' in status
    finally:
        saved.rename(config)
    conflict = CONFIG / 'enrolled' / 'luna-alice'
    conflict.touch()
    try:
        control('status', 'alice', success=False)
    finally:
        conflict.unlink()
    run(BROKER, CONFIG / 'alice.json', user='luna-alice', success=False)
    ready('alice')
    package(remove=True, success=False)
    print('Installation, unit verification, adoption and initial lock passed')


@contextmanager
def peer(login, path='broker.sock'):
    # Same service group even for eve: permission to connect is not authorization.
    with socket.socket(socket.AF_UNIX) as conn:
        conn.settimeout(15)
        original = os.getgroups()
        os.setgroups([pwd.getpwnam('luna-alice').pw_gid])
        try:
            os.seteuid(pwd.getpwnam(login).pw_uid)
            conn.connect(str(RUNTIME / path))
        finally:
            os.seteuid(0)
            os.setgroups(original)
        yield conn


def check_stuck_helper(alice):
    # Freeze curl in an authenticated exchange, beyond its own transfer timer.
    # The daemon must reap it and observe the queued lock without restarting.
    daemon = pid(ALICE)
    started, resume = threading.Event(), threading.Event()
    alice.pause_whoami = started, resume, True
    with peer('alice') as request:
        request.sendall(frame(timeout=3))
        request.shutdown(socket.SHUT_WR)
        try:
            assert started.wait(timeout=10)
            helper = int(run('pgrep', '-P', str(daemon), '-x', 'curl'))
            os.kill(helper, signal.SIGSTOP)
        finally:
            resume.set()
        with terminal(CTL, 'lock', 'alice', 'lab') as lock:
            lock.process.wait(timeout=15)
            assert b'Locked lab' in lock.finish()
        assert not Path(f'/proc/{helper}').exists()
        assert pid(ALICE) == daemon
        assert read_status(request) != 'ok'
    cli('alice', False)
    print('Stalled HTTP helper cleanup and queued lock passed')


def check_prompt_contention(alice):
    started, resume = threading.Event(), threading.Event()
    with terminal(CTL, 'unlock', 'alice', 'spare') as pending:
        pending.password('alice', alice, 'spare')
        cli('alice', True)
        alice.pause_whoami = started, resume, True
        with peer('alice') as request:
            request.sendall(frame(timeout=180))
            request.shutdown(socket.SHUT_WR)
            try:
                assert started.wait(timeout=10)
                pending.send(alice.password)
                request.settimeout(8)
                assert read_status(request) != 'ok'
            finally:
                resume.set()
        assert b'Unlocked spare' in pending.finish()
    control('lock', 'alice', 'spare')
    print('Unrelated profile service and stalled transfer during password entry passed')


@contextmanager
def paused(daemon):
    assert daemon > 1
    os.kill(daemon, signal.SIGSTOP)
    try:
        yield
    finally:
        os.kill(daemon, signal.SIGCONT)


def check_fleet_progress():
    with ExitStack() as stack:
        with paused(pid(ALICE)):
            fleet = stack.enter_context(terminal(CTL, 'lock-all'))
            fleet.expect(b'bob locked 0 active, 0 pending\r\n')
            assert fleet.process.poll() is None
        assert b'2 brokers confirmed locked' in fleet.finish()
    print('Immediate fleet confirmation before delayed peer passed')


def check_fake_control():
    # The real unit is stopped. Present the expected peer UID and socket mode,
    # then supply invalid status, oversized and incomplete frames and a lost ack.
    service = pwd.getpwnam('luna-eve')
    directory = Path('/run/luna-eve')
    path = directory / 'control.sock'
    run('install', '-d', '-m', '0750', '-o', 'luna-eve', '-g', 'luna-eve', directory)
    prefix = f'1\neve\n{pwd.getpwnam("eve").pw_uid}\n'.encode()
    hostile = prefix + b'status\nlab\n\x1b[31mforged\n0'
    with socket.socket(socket.AF_UNIX) as listener:
        try:
            os.setegid(service.pw_gid)
            os.seteuid(service.pw_uid)
            listener.bind(str(path))
            path.chmod(0o600)
            listener.listen()
        finally:
            os.seteuid(0)
            os.setegid(0)
        listener.settimeout(15)
        for verb, response in [('status', len(hostile).to_bytes(2, 'big') + hostile),
                               ('status', b'\xff\xff'), ('status', b'\x00'), ('lock-all', b'')]:
            with terminal(CTL, verb, 'eve') as session:
                conn, _ = listener.accept()
                with conn:
                    conn.settimeout(15)
                    size = int.from_bytes(conn.recv(2, socket.MSG_WAITALL), 'big')
                    assert conn.recv(size, socket.MSG_WAITALL) == prefix + verb.encode()
                    conn.sendall(response)
                    if response == b'\x00':
                        # Keep the connection open past the framing deadline.
                        session.process.wait(timeout=15)
                output = session.finish(False)
                assert b'forged' not in output and b'\x1b' not in output
                assert b'eve unverified' in output or b'eve unreachable' in output
    path.unlink()
    directory.rmdir()
    print('Service-UID fake control peer and lost acknowledgement passed')

def sessions(alice, bob):
    with terminal(CTL) as console:
        console.expect(b'brokerctl> ')
        for login, site in (('alice', alice), ('bob', bob)):
            prompt = f'brokerctl[{login}]> '.encode()
            console.send('use ' + login)
            console.expect(prompt)
            console.send('unlock lab 48h')
            console.password(login, site)
            console.send(site.password)
            assert b'Unlocked lab' in console.expect(prompt)
        console.send('use missing')
        console.expect(b'brokerctl> ')
        console.send('lock-all')
        console.expect(b'brokerctl> ')
        console.send('quit')
        console.finish()
    assert alice.calls == bob.calls == ['/token']
    assert 172680 <= remaining('alice') <= 172800
    cli('alice', True)
    cli('bob', True)
    check_prompt_contention(alice)
    unlock('alice', alice)
    check_stuck_helper(alice)
    unlock('alice', alice)
    assert 28680 <= remaining('alice') <= 28800
    assert b'Invalid duration' in control('unlock', 'alice', 'lab', '0h', success=False)
    cli('alice', False)
    unlock('alice', alice)
    # Missing enrollment metadata must invalidate fleet coverage.
    marker = CONFIG / 'systemd' / 'alice'
    saved = CONFIG / 'saved-marker'
    marker.rename(saved)
    try:
        partial = control('lock-all', success=False)
        assert b'alice unverified' in partial and b'bob locked 1 active' in partial
        assert b'1 brokers confirmed locked, 1 unverified' in partial
    finally:
        saved.rename(marker)
    cli('alice', True)
    cli('bob', False)
    unlock('bob', bob)
    before = alice.calls[:]
    control('lock-all', 'alice', user='alice', success=False)
    with peer('eve') as denied:
        try:
            denied.sendall(frame())
            denied.shutdown(socket.SHUT_WR)
        except (BrokenPipeError, ConnectionResetError):
            pass
        assert read_status(denied) in (None, 'denied')
    # The service owns control.sock. Require a root peer even after DAC permits connect.
    with peer('luna-alice', 'control.sock') as denied:
        request = f'1\nalice\n{pwd.getpwnam("alice").pw_uid}\nstatus'.encode()
        try:
            denied.sendall(len(request).to_bytes(2, 'big') + request)
            assert denied.recv(1) == b''
        except (BrokenPipeError, ConnectionResetError):
            pass
    assert alice.calls == before
    with peer('alice') as stalled:
        stalled.sendall(frame()[:8])
        with peer('alice') as queued:
            queued.sendall(frame())
            queued.shutdown(socket.SHUT_WR)
            control('lock-all', 'alice')
            assert read_status(stalled) is None and read_status(queued) == 'denied'
    assert alice.calls == before
    cli('bob', True)
    package('--user', 'eve', '--profile', 'lab', alice.config['endpoint'],
            'eve', '--ca', alice.config['ca'])
    ready('eve')
    run('systemctl', 'stop', 'luna-broker@eve.service')
    with terminal(CTL, 'unlock', 'alice', 'lab') as pending:
        pending.password('alice', alice)
        status = control('status', success=False)
        assert b'alice reachable lab pending' in status and b'bob reachable lab unlocked' in status
        assert b'eve unreachable - unknown' in status
        assert b'3 users, 2 reachable brokers, 1 unlocked, 1 pending, 1 unverified' in status
        result = control('lock-all', success=False)
        assert b'eve unverified' in result and b'2 brokers confirmed locked, 1 unverified' in result
        assert b'alice locked 0 active, 1 pending' in result
        assert b'bob locked 1 active, 0 pending' in result
        if pending.process.poll() is None and not termios.tcgetattr(pending.tty)[3] & termios.ECHO:
            pending.send(alice.password)
        pending.finish(False)
    assert alice.calls == before
    cli('alice', False)
    cli('bob', False)
    print('Simultaneous pending, active and unavailable fleet lock passed')
    check_fake_control()
    package('--user', 'eve', remove=True)
    for sig in (signal.SIGTERM, signal.SIGINT, signal.SIGTSTP, signal.SIGQUIT):
        with terminal(CTL, 'unlock', 'alice', 'lab') as interrupted:
            interrupted.password('alice', alice)
            os.write(interrupted.tty, b'partial input')
            interrupted.process.send_signal(sig)
            interrupted.finish(False)
            # A restored canonical terminal must not deliver the partial line.
            os.write(interrupted.tty, b'\n')
            assert select.select([interrupted.slave], [], [], 2)[0]
            assert os.read(interrupted.slave, 128) == b'\n'
        assert b'alice reachable lab locked' in control('status', 'alice')
    assert alice.calls == before
    print('Console, client sessions, peer checks, lock priority and scope passed')


def lifecycle(alice, bob):
    unlock('alice', alice)
    old = pid(ALICE)
    assert old > 1
    os.kill(old, signal.SIGKILL)
    ready('alice', old)
    run('systemctl', 'stop', ALICE)
    assert run('systemctl', 'show', '-p', 'Result', '--value', ALICE) == b'success'
    assert not RUNTIME.exists()
    unlock('bob', bob)
    status = control('status', success=False)
    assert b'alice unreachable - unknown' in status and b'bob reachable lab unlocked' in status
    result = control('lock-all', success=False)
    assert b'alice unverified' in result and b'bob locked 1 active' in result
    assert b'1 brokers confirmed locked, 1 unverified' in result
    cli('bob', False)
    run('systemctl', 'start', ALICE)
    ready('alice')
    unlock('bob', bob)
    old = pid(BOB)
    package()
    assert pid(BOB) == old
    cli('bob', True)
    run('systemctl', 'restart', BOB)
    ready('bob', old)
    unlock('alice', alice)
    unlock('bob', bob)
    print('Crash, partial fleet failure, clean stop, upgrade and restart passed')


def teardown():
    ready('alice')
    ready('bob')
    run('systemctl', 'stop', ALICE)
    config = CONFIG / 'alice.json'
    config.chmod(0o666)
    try:
        run('systemctl', 'start', ALICE)
        deadline = time.monotonic() + 30
        while run('systemctl', 'show', '-p', 'ExecMainStatus', '--value', ALICE) == b'0':
            assert time.monotonic() < deadline, 'unsafe configuration accepted'
            time.sleep(0.2)
        assert not (RUNTIME / 'broker.sock').exists()
        run('systemctl', 'stop', ALICE)
    finally:
        config.chmod(0o640)
    # Simulate interruption after removing the opt-in, before final drain.
    run('systemctl', 'disable', '--now', ALICE)
    (CONFIG / 'systemd' / 'alice').unlink()
    run('install', '-d', '-m', '0750', '-o', 'luna-alice', '-g', 'luna-alice', RUNTIME)
    run(BROKER, '--daemon', config, user='luna-alice', success=False)
    RUNTIME.rmdir()
    for login in ('alice', 'bob'):
        # Holding an advisory lock on client-readable JSON must not veto disable.
        with (CONFIG / f'{login}.json').open('rb') as config_file:
            fcntl.flock(config_file, fcntl.LOCK_SH)
            package('--user', login, remove=True)
        assert not (CONFIG / 'enrolled' / login).exists()
        assert not Path('/run/luna-' + login).exists()
        assert not (CONFIG / 'systemd' / login).exists()
        assert (CONFIG / f'{login}.json').is_file()
        package('--user', login, remove=True)
    # Even with only the lifecycle lock left, the service UID is reserved.
    saved = CONFIG / 'saved-config'
    config.rename(saved)
    try:
        package('--user', 'luna-alice', '--profile', 'lab', 'https://lab.example.org',
                'alice', success=False)
        assert 'luna-luna-alice' not in {entry.pw_name for entry in pwd.getpwall()}
    finally:
        saved.rename(config)
    run('install', '-d', '-m', '0750', '-o', 'luna-alice', '-g', 'luna-alice', RUNTIME)
    run(BROKER, '--daemon', config, user='luna-alice', success=False)
    RUNTIME.rmdir()
    assert b'No managed brokers' in control('status')
    control('lock-all', success=False)
    package(remove=True)
    package(remove=True)
    assert not any(path.exists() for path in (UNIT, CTL, BROKER))
    print('Locked boot, failed startup and teardown passed')


def first(alice, bob):
    provision(alice, bob)
    check_fleet_progress()
    for site, unit in ((alice, ALICE), (bob, BOB)):
        site.broker = SimpleNamespace(process=SimpleNamespace(pid=pid(unit)), checked=set(),
                                      sock=Path(f'/run/luna-{site.name}/broker.sock'))
    sessions(alice, bob)
    for site in (alice, bob):
        checks = site.broker.checked
        assert {'broker/cmdline', 'curl/cmdline', 'curl/fd', 'curl/environ'} <= checks
        assert {'listener/broker.sock', 'listener/control.sock'} <= checks
        assert not {'LEAK', 'INHERITED'} & checks
        site.broker = None
    lifecycle(alice, bob)
    run('journalctl', '--sync')
    for unit in (ALICE, BOB):
        journal = run('journalctl', '-b', '-u', unit, '--no-pager', '-o', 'export')
        assert unit.encode() in journal, 'Missing unit journal evidence'
    for root in (CONFIG, FIXTURE, Path('/home/alice'), Path('/home/bob'), Path('/root')):
        for path in root.rglob('*'):
            if path.is_file():
                check_output(path.read_bytes())
    print('Process metadata, journal and file checks passed')


if __name__ == '__main__':
    if not (__debug__ and os.getuid() == 0 and Path('/proc/1/comm').read_text().strip() == 'systemd'
            and 'luna_broker_test=1' in Path('/proc/cmdline').read_text().split()
            and os.listdir('/sys/class/net') == ['lo']):
        sys.exit('Requires an isolated, disposable Luna systemd test VM')
    os.umask(0o022)
    boot = Path('/proc/sys/kernel/random/boot_id').read_text()
    prior = FIXTURE / 'first-boot'
    if sys.argv[1:] == ['first']:
        FIXTURE.mkdir()
        FIXTURE.chmod(0o755)
        with cluster(FIXTURE, 'alice') as alice, cluster(FIXTURE, 'bob') as bob:
            first(alice, bob)
        prior.write_text(boot)
    elif sys.argv[1:] == ['second']:
        assert prior.read_text() != boot, 'Reboot before the second phase'
        teardown()
    else:
        sys.exit('Specify first or second boot')
