"""Offline test fixture generator. Run python3 -B tools/export_grammar.py [--check]."""
import argparse
import inspect
import json
import logging
import os
from pathlib import Path
import sys
import types

ROOT = Path(__file__).resolve().parents[1]
REFERENCE = ROOT / 'luna-src/luna2-cli'
MANIFEST = ROOT / 'data/grammar.json'


def forbidden(*args, **kwargs):
    raise AssertionError('non-parser code called')


def reference_parser(controllers=()):
    """Skip startup, dependency initialization, controller lookup and logging."""
    os.environ.update(COLUMNS='80', NO_COLOR='1')
    for name, exports in {
        'argcomplete': ['autocomplete'], 'hostlist': ['expand_hostlist'],
        'prettytable': ['PrettyTable'], 'termcolor': ['colored'],
        'nested_lookup': ['nested_lookup', 'nested_update', 'nested_delete', 'nested_alter'],
    }.items():
        module = sys.modules[name] = types.ModuleType(name)
        vars(module).update(dict.fromkeys(exports, forbidden))
    package = sys.modules['luna'] = types.ModuleType('luna')
    package.__path__ = [str(REFERENCE / 'luna')]
    from luna.cli import Cli
    from luna.utils.log import Log
    from luna.utils.helper import Helper
    from luna.utils.rest import Rest
    Rest.__init__ = forbidden
    Log._Log__logger = logging.getLogger('inventory')
    Cli.get_version = lambda self: (REFERENCE / 'VERSION.txt').read_text().strip()
    Helper.get_controllers = lambda self: controllers
    return Cli.__new__(Cli).get_parser()


def export(parser):
    node = dict(prog=parser.prog, usage=parser.format_usage().rstrip(),
                help=parser.format_help().rstrip(), actions=[], children={})
    for action in parser._actions:
        if isinstance(action, argparse._SubParsersAction):
            assert not action.required
            node.update(dest=action.dest, children={k: export(v) for k, v in action.choices.items()})
            continue
        completer = getattr(action, 'completer', None)
        spec = dict(dest=action.dest, options=action.option_strings,
                    action=type(action).__name__, type=getattr(action.type, '__name__', None),
                    nargs=1 if action.nargs is None else action.nargs,
                    default=action.default, const=action.const, required=action.required,
                    choices=action.choices, group=action.container.title,
                    metavar=action.metavar, help=action.help)
        if isinstance(action.type, argparse.FileType):
            spec['type'] = 'FileType'
        if completer:
            spec['completer'] = completer.__qualname__.split('.')[1]
            spec.update({k: v for k, v in inspect.getclosurevars(completer).nonlocals.items()
                         if k != 'self'})
        if hasattr(action, 'version'):
            spec['version'] = action.version % dict(prog=parser.prog)
        node['actions'].append({k: v for k, v in spec.items() if v is not None})
    return node


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument('--check', action='store_true')
    check = args.parse_args().check
    manifest = json.dumps(export(reference_parser()), indent=2, ensure_ascii=False) + '\n'
    if check:
        if manifest != MANIFEST.read_text(encoding='utf-8'):
            raise SystemExit('Grammar differs from the reference parser')
    else:
        MANIFEST.parent.mkdir(exist_ok=True)
        MANIFEST.write_text(manifest, encoding='utf-8')


if __name__ == '__main__':
    main()
