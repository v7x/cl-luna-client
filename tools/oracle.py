"""Capture offline reference behavior: python3 -B tools/oracle.py [--check].

Run in a fresh interpreter. The parser probe covers every leaf. Dispatch probes
stop before the first daemon response, except scripted end-to-end examples.
No login, local documents, editor, token, log file or spinner is needed.
"""
import argparse
import contextlib
import io
import json
import logging
import os
import sys
import tempfile
from unittest.mock import Mock, patch

from export_grammar import REFERENCE, ROOT, reference_parser

OUTPUT = ROOT / 'data/oracle.json'
NODES = {'config': {'node': {'n01': {'name': 'n01', 'group': 'cpu'},
                             'n02': {'name': 'n02', 'group': 'gpu'}}}}
SCRIPTS = [
    ('node list --raw', [(200, NODES)]),
    ('secrets list --raw', [(200, {'config': {'secrets': {'cluster': [], 'node': {}}}})]),
    ('node list --csv name', [(200, NODES)]),
    ('node change n01 --group gpu', [(200, NODES)] * 3 + [(201, {'message': 'Updated'})]),
    ('node change n01 --group gpu', [(200, NODES)] * 3 + [(403, {'message': 'Denied'})]),
    ('service dns restart', [(200, {'request_id': 'job1'}),
                             (200, {'message': 'Restarted', 'status': 200}),
                             (404, {})]),
]


class StopCapture(BaseException):
    """Escape even handlers with broad exception recovery."""


def examples(parser, prefix=(), *, prefixes=False):
    """Construct valid minimal argv, respecting positionals before subcommands."""
    argv = list(prefix)
    children = {}
    for action in parser._actions:
        if isinstance(action, argparse._SubParsersAction):
            children = action.choices
        elif action.required:
            argv.extend(action.option_strings[:1])
            argv.append(next(iter(action.choices)) if action.choices else action.dest + '1')
    if argv and bool(children) == prefixes:
        yield argv
    for name, child in children.items():
        yield from examples(child, [*argv, name], prefixes=prefixes)


def lookup(key, value):
    # The fixture payloads contain only plain JSON objects and scalars.
    result = []
    if isinstance(value, dict):
        for name, child in value.items():
            if key == name:
                result.append(child)
            result.extend(lookup(key, child))
    return result


def delete(value, key):
    if isinstance(value, dict):
        return {k: delete(v, key) for k, v in value.items() if k != key}
    return value


def offline():
    parser = reference_parser()
    from luna.cli import Cli, Rest, Log
    from luna import service
    from luna.utils import helper, presenter
    presenter.PrettyTable = object  # constructed but unused for JSON
    helper.nested_lookup = lookup
    helper.nested_delete = delete
    helper.hostlist.expand_hostlist = lambda host: [host]  # singleton input only
    logger = logging.getLogger('oracle')
    logger.disabled = True
    Log.init_log = staticmethod(lambda *args, **kwargs: logger)
    Log._Log__logger = logger

    def init(rest):
        rest.daemon = 'https://example.invalid'
        rest.logger = logger
        rest.security = True
        rest.request_timeout = 20

    Rest.__init__ = init
    Rest.daemon_validation = lambda self: False
    service.Process = Mock()
    service.sleep = lambda seconds: None
    cli = Cli()
    cli.parser = parser
    cli.subparsers = next(a for a in parser._actions if isinstance(a, argparse._SubParsersAction))
    return cli


def capture(cli, argv, script=None):
    from luna.utils.rest import Rest
    from requests import Response
    calls = []
    stdout, stderr = io.StringIO(), io.StringIO()
    record = {'argv': argv}

    def send(rest, method, url, **kwargs):
        assert url.startswith(rest.daemon + '/')
        call = dict(method=method.upper(), path=url[len(rest.daemon):], timeout=kwargs['timeout'])
        if kwargs.get('json') is not None:
            call['body'] = kwargs['json']
        if kwargs.get('params'):
            call['query'] = kwargs['params']
        calls.append(call)
        if script is None:
            raise StopCapture
        status, data = script[len(calls) - 1]
        call.update(status=status, response=data)
        response = Response()
        response.status_code = status
        response._content = json.dumps(data).encode()
        return response

    cli.args = vars(cli.parser.parse_args(argv))
    record['args'] = {k: v for k, v in cli.args.items() if v is not None}
    if argv[:2] in (['access', 'login'], ['access', 'logout'], ['user', 'add']):
        return record
    code = 0
    with (patch.object(Rest, 'send', send), patch.object(sys, 'argv', ['luna', *argv]),
          contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr)):
        try:
            cli.call_class()
        except StopCapture:
            record['first'] = calls[0]
        except SystemExit as exc:
            code = exc.code or 0
    if script is not None:
        assert len(calls) == len(script), (argv, calls, stdout.getvalue(), stderr.getvalue())
        record.update(calls=calls, stdout=stdout.getvalue(), stderr=stderr.getvalue(), code=code)
    return record


def guard(event, args):
    if event.startswith(('socket.', 'subprocess.')) or event in ('os.system', 'os.fork'):
        raise AssertionError(event)
    if event == 'open' and isinstance(args[0], str):
        if args[0].endswith(('.ini', '.token')):
            raise AssertionError('unexpected config access')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--check', action='store_true')
    options = parser.parse_args()
    sys.dont_write_bytecode = True
    sys.addaudithook(guard)
    with tempfile.TemporaryDirectory() as home, contextlib.chdir(home):
        os.environ['HOME'] = home
        cli = offline()
        paths = [capture(cli, argv) for argv in examples(cli.parser)]
        prefixes = []
        for argv in examples(cli.parser, prefixes=True):
            prefix = capture(cli, argv)
            # A prefix either performs an implicit request or prints a diagnostic.
            prefixes.append(prefix if 'first' in prefix else capture(cli, argv, []))
        cases = [capture(cli, command.split(), script) for command, script in SCRIPTS]
        from luna.utils.disklayout import canonicalize
        layouts = []
        for path in sorted((REFERENCE / 'tests/fixtures/disklayouts').glob('*.json')):
            raw = path.read_text(encoding='utf-8')
            layouts.append(dict(name=path.name, raw=raw, canonical=canonicalize(raw).decode()))
    print(len(paths), 'parser cases,', sum('first' in p for p in paths),
          'first requests,', len(prefixes), 'prefixes,', len(cases), 'scripted cases,',
          len(layouts), 'disk layouts')
    data = json.dumps(dict(paths=paths, cases=cases, prefixes=prefixes, layouts=layouts), indent=2) + '\n'
    if options.check:
        if OUTPUT.read_text() != data:
            raise SystemExit('Reference behavior differs from data/oracle.json')
    else:
        OUTPUT.write_text(data)


if __name__ == '__main__':
    main()
