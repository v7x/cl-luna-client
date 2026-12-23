# Luna lode migration for Autolith 0.78

## Decision

**Ship one tool per top-level `luna -h` choice, with all read, write and admin operations in the first release.** For example, use `luna.node` for all 27 node operations. Select `list`, `rename` or `change` within that tool. Keep the CLI spelling, including `node`, `group`, `secrets` and `otherdev`.

Follow `cl-slurm-rest` at `e61c25e`: generate domain declarations from the existing registry, share one dispatcher, and provide offline help on each tool. Wrap Luna's existing operations directly. Use the same library from the CLI and lode, with only Autolith-specific code in `lode/`.

## 1. Tool map

The first path word selects the tool. Join the remaining words with spaces for `operation`. These counts come from the [operation registry](../src/operations.lisp) and cross-check the [CLI grammar](../data/grammar.json). Generate the tools from the registry, not this table.

| Tool | Read | Write | Admin | Total |
|---|---:|---:|---:|---:|
| `luna.cluster` | 2 | 0 | 3 | 5 |
| `luna.cloud` | 2 | 2 | 1 | 5 |
| `luna.network` | 8 | 7 | 3 | 18 |
| `luna.osimage` | 5 | 0 | 11 | 16 |
| `luna.bmcsetup` | 3 | 0 | 5 | 8 |
| `luna.redfishsetup` | 3 | 0 | 8 | 11 |
| `luna.biosconfig` | 3 | 3 | 1 | 7 |
| `luna.firmwarecatalog` | 3 | 1 | 3 | 7 |
| `luna.switch` | 4 | 2 | 6 | 12 |
| `luna.otherdev` | 2 | 4 | 1 | 7 |
| `luna.group` | 7 | 4 | 11 | 22 |
| `luna.node` | 8 | 6 | 13 | 27 |
| `luna.secrets` | 7 | 0 | 12 | 19 |
| `luna.profile` | 4 | 0 | 8 | 12 |
| `luna.boot` | 1 | 0 | 0 | 1 |
| `luna.service` | 2 | 0 | 8 | 10 |
| `luna.control` | 3 | 0 | 11 | 14 |
| `luna.monitor` | 2 | 0 | 0 | 2 |
| `luna.user` | 3 | 0 | 4 | 7 |
| `luna.usergroup` | 5 | 0 | 8 | 13 |
| `luna.access` | 1 | 0 | 9 | 10 |
| **21 tools** | **78** | **29** | **126** | **233** |

Count canonical paths once. Resolve the three CLI defaults through `luna:find-operation`: bare `cluster` means `cluster show`, `network dns` means `network dns list`, and `network route` means `network route list`. Preserve both `osimage tag` and `secrets list` as executable paths with children.

## 2. Wrap the existing dispatcher

Generate one `autolith-asdf:defcommand` per family from `luna:operations`. Bind the family in the declaration. List the available operations by class in the description. Put discovery and signatures on the family tools themselves. A new registered operation in an existing family should need no lode edit.

Proposed scalar parameters for Autolith 0.78:

- `operation`: the exact subcommand path within the family. Required for execution unless Luna defines a family default.
- `help`: with `true`, show the family overview or a specific operation's class, required arguments, defaults and choices. Resolve help offline, before applying execution defaults or opening a profile.
- `profile`: the configured connection name, required for execution. Keep this distinct from `luna.profile`, the Luna resource family, and any profile argument inside `args`.
- `args`: JSON object encoded as a string, default `{}`. Use the grammar's argument destinations, including positional values required between subcommands.

Example requests using fixture names:

```text
luna.node    {"help":true}
luna.node    {"operation":"list","profile":"east"}
luna.node    {"operation":"rename","profile":"east","args":"{\"name\":\"test01\",\"newnodename\":\"test02\"}"}
luna.network {"operation":"dns list","profile":"east","args":"{\"name\":\"lab\"}"}
luna.control {"operation":"power on","profile":"east","args":"{\"node\":\"test01\"}"}
```

1. Resolve the fixed family plus operation through `luna:find-operation`. Use `luna:operation-path`, `luna:operation-class` and `luna:operation-arguments` for canonical metadata. Reject incomplete or unknown paths.
2. Share the [grammar rules](../src/grammar.lisp) between CLI and structured inputs. Preserve defaults, choices, repeated options, nested positionals and controller-specific fields. Derive path selectors internally. Reject unknown, duplicate or inapplicable keys, including duplicates during [JSON decoding](../src/json.lisp). Keep argv, terminal flags, streams and exit codes in the CLI.
3. Check the selected client's policy before discovery, file access or prompts. Construct `luna:make-invocation` from the canonical path and validated arguments. Call [luna:execute](../src/core.lisp) once. Reuse its handlers, job polling, policy enforcement and redaction. Multiple HTTP requests may belong to one operation.
4. Report operation status separately from [tool delivery](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/installation.lisp). Return sanitized results, including job identifiers and partial outcomes when available. Bound previews and preserve access to the sanitized detail. On timeout or rendering failure report what is known without repeating a mutation.

## 3. Package the `luna` namespace

[Autolith 0.78 uses the lode system name as the tool namespace](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/installation.lisp). To get `luna.node`, reserve ASDF system `luna` for the lode in the plugin distribution. The current [luna.asd](../luna.asd) already defines the standalone library under that name. Follow Slurm's split between client and lode systems:

- Move the standalone system definitions to `cl-luna.asd` (`cl-luna`, `cl-luna/cli`, `cl-luna/tests`). Update system-relative data paths, build targets, tests and load instructions. Keep Lisp package `luna`, the `luna` executable and completion. Verify independent use without Autolith. For legacy ASDF callers, provide forwarding names in a standalone-only export, never two definitions of `luna` on one source registry.
- In the lode export place `luna.asd` alongside `cl-luna.asd`. Declare one `luna` system with `:class autolith-asdf:system`, `:defsystem-depends-on ("autolith-asdf")`, `:depends-on ("autolith-manager" "cl-luna")`, `:capabilities ("tool")` and `:activate "luna-lode:activate"`. Put component ordering inside the `lode` module per [preflight restrictions](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/preflight.lisp).
- Keep `lode/package.lisp`, `config.lisp`, `commands.lisp` and `tools.lisp` focused on integration. Put the separate suite in `luna-lode-tests.asd`. Run it explicitly via `make check-lode` even if verification skips ASDF tests.
- Include sources, grammar, license, documentation, build files, completions and test fixtures. Verify the standalone checkout contains the sources before offering a Git install. The local index currently contains only this plan.

Test in disposable Autolith 0.78.0 and 0.78.1 instances with isolated home, config, data and cache roots. Make `cl-luna.asd` discoverable before [verification](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/verify.lisp). Follow Slurm's local installation (`6a5f4c7`) and declare that same export in the disposable global `init.lisp`:

```lisp
(in-package :autolith)
(declare-lode :system "luna"
              :source (list :file
                            (namestring (merge-pathnames "common-lisp/local-luna/"
                                                        (user-homedir-pathname)))))
```

## 4. Use Luna's existing connections and policy

- Support the existing [native Luna setup](../src/http.lisp) as a named connection and optional named targets from a data-only `luna.sexp` beside global `init.lisp`. Validate settings with reader evaluation disabled. Resolve credentials locally after authorization. Require verified HTTPS, bound response size and time, and never substitute a different target or identity after denial.
- Require `profile` explicitly because the handler receives arguments without a conversation ID. Offer `(luna-status)`, `(luna-profile)`, `(luna-mode)` and `(luna-reload)` as application commands. Keep profile and mode preferences per conversation, support reset and snapshot parent preferences once for a child. Validate reloads before replacing settings. Include the effective profile and intent in context when Luna tools are available.
- As in Slurm, mode communicates intent. All 21 tools and all operation classes are discoverable in every mode. Enforce the existing Luna client ceiling (`:write` by default, `:read` or `:admin` when configured) and daemon permissions. Tool arguments cannot raise the ceiling. A permitted administrative operation runs through the same dispatcher as a read.
- Support `access login` and `access logout` as local credential operations, following [CLI behavior](../src/cli.lisp). Bind changes to the selected target. For interactive input, secret values or files, use the operator's local prompt or approved references. Return a clear prerequisite if unavailable. Keep credentials, secret contents and sensitive file data out of model arguments, results, logs and saved images at every policy level.
- During `:lode-verification` return a no-op cleanup before accessing host-only packages or settings. In the host, register commands and context under the lode's source. Undo partial activation on errors and clear registrations and overrides at teardown.

## 5. First-release acceptance

1. Compare the discovered tool names with the 21 CLI choices in both directions. Check every canonical `(family, operation, class)` and offline signature against the registry. Exercise aliases, nested paths, missing subcommands and unknown arguments. Require zero controller or credential access for installation, help and policy denials.
2. Compare structured invocations with CLI fixtures. Use injected transports and disposable homes to exercise reads, writes and administration, including `node rename`, `control power on`, job polling, credential operations and redaction. Verify allowed operations reach the expected handlers and denied ones stop before side effects. Check a rendering failure cannot repeat a mutation.
3. Test concurrent conversations, two mock targets, explicit routing, mode changes, reset, child inheritance, stale profiles and failed reloads. Use disposable loopback HTTPS for TLS errors, denials, oversized replies and timeouts. Keep hardware, provisioning and production controllers out of these checks.
4. Run preflight and isolated verification from a clean export. Inspect `(lodes)` and `(lode.info :system "luna")`. Confirm source and grammar paths. After reload, restart and reactivation expect exactly 21 tools, four application commands and one context contributor. Test failed activation, persistent disablement and removal. Uninstall while inactive, remove the declaration and restart to verify absence.
5. Run `make check` (prior baseline: 22 ASDF suites and 15 executable cases) and `make check-lode`. Document independent installation, ASDF naming, profiles, policy, examples and rollback in `README.org`.