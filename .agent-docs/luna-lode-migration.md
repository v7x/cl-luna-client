# Luna lode migration for Autolith 0.78

## Decision

Build `autolith-luna` beside `luna.asd`. The CLI and lode are independent callers of `luna`. Put only Autolith-specific code in `lode/`. Keep the library, executable, completion and ordinary tests usable without Autolith or another service client. The ASDF name `luna` already belongs to the library, so use `autolith-luna` as the tool namespace.

Follow the shipped `cl-slurm-rest` design (reviewed at `e61c25e`): shared external interface, one dispatcher, generated domain tools, offline help, explicit profile routing and a separate integration suite. Slurm reverted its health-only lode (`c837ef9`) before adding the domain tools (`669f5f0`). Treat the offline catalog as a packaging milestone and inventory as the first use of the general interface.

The important difference is the registry. Slurm exposes 165 wrapper operations through 15 tools. Luna's [registry](../src/operations.lisp) describes 233 canonical paths across 21 families (78 read, 29 write, 126 admin), plus three aliases. Its arguments are CLI grammar records, not validated external signatures. A read classification alone is insufficient for publication, for example `secrets show node`.

Target [Autolith 0.78.0](https://github.com/lambda-symbolics/autolith/releases/tag/v0.78.0) and test the installed 0.78.1 release separately. Use disposable instances with isolated home, config, data and cache roots. Installation, activation and help require neither credentials nor controller access.

## 1. Prepare the standalone library interface

- Start from a clean Luna-only export. Run `make check` (baseline: 22 ASDF suites, 15 executable cases), load `luna` without `luna/cli` and run `build/luna --help`.
- Add the external interface under `src/` in `luna.asd`. Share operation lookup, argument validation, profile validation, client construction and safe result formatting with Lisp callers. Reuse the CLI's underlying policy and redaction code. Keep argv parsing, prompts, terminal tables and exit codes in `luna/cli`.
- Build the offline catalog from `luna:operations`, `luna:find-operation`, `luna:operation-path`, `luna:operation-class` and selected `luna:operation-arguments` metadata. Show canonical paths once, class and callable bindings. Default to read descriptors. Support bounded prefix filtering, limit 25 by default (1–100) and offset 0–10,000.
- Define each approved binding once in the library: domain, public operation, canonical path, external signature, summary, checked function and result projection. Resolve the class from the registry. Generate descriptions, help and dispatch from these bindings. Exclude CLI-only flags, transport settings and Lisp objects. Fail on missing paths, class mismatches or ambiguous names.
- Test catalog order, aliases, nested paths, filters, empty pages and invalid bounds with a disposable home and a transport that fails on any request. Compare catalog coverage with the registry in both directions. Keep these tests independent of Autolith.

## 2. Exercise the first domain bindings offline

| Proposed tool | `operation` | Canonical path | Checked function | Public result |
|---|---|---|---|---|
| `autolith-luna.nodes` | `count` | `node list` | `luna:list-nodes` | Integer count |
| `autolith-luna.nodes` | `list` | `node list` | `luna:list-nodes` | Node names |
| `autolith-luna.groups` | `list` | `group list` | `luna:list-groups` | Group names |

`count` is a local projection of `node list`, not a new registry path. Use the [inventory functions](../src/crud.lisp) with an injected `luna:make-client` transport and explicit `:policy :read` (default is `:write`). Use one invocation per call. Validate the collection before counting. Sort names case-sensitively, return 30 per page with a continuation flag and reject unsafe or oversized names. Only lists accept `page`, a positive integer defaulting to 1.

Generate one `autolith-asdf:defcommand` per published domain. Bind the domain in the declaration and use one dispatcher. Accept `operation` (required string), `help` (boolean), `profile` (string required for execution) and `args` (JSON object string, default `{}`). Autolith 0.78 supports scalar parameters. With `help=true`, return the external signature, class, defaults and choices before looking up any profile.

Proposed calls:

```text
autolith-luna.nodes  {"operation":"list","help":true}
autolith-luna.nodes  {"operation":"count","profile":"east"}
autolith-luna.groups {"operation":"list","profile":"east","args":"{\"page\":2}"}
```

Reject invalid, duplicate, unknown and inapplicable argument keys before any I/O. Add strict duplicate detection while parsing `args`: the current [JSON decoder](../src/json.lisp) overwrites duplicate keys. Resolve only approved operations within the selected domain. Never forward arbitrary CLI strings, invocation paths, raw requests or policy overrides.

Return bounded structured results using `luna:obj` and vectors. Include explicit operation status and sanitized diagnostics because [Autolith wraps normal returns as success](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/installation.lisp). Test the actual model-visible response. Omit response objects, full records, raw daemon text and condition data. Report rendering failure without repeating the call.

**Check:** Use fake transports for empty, multi-page and malformed collections, denials, timeouts and rendering failures. Assert zero requests for help, invalid input, unpublished operations and policy denials. Check one expected GET for each successful inventory call. Verify `:write` and `:admin` rejection and redaction independently.

## 3. Package and verify the offline lode

Use this checkout layout, following Slurm's `slurm.asd`, `slurm-lode-tests.asd` and installation notes (`6a5f4c7`):

- `luna.asd`, `src/`, `data/grammar.json`: standalone client and shared interface.
- `autolith-luna.asd`: one system, `:class autolith-asdf:system` as a symbol, `:defsystem-depends-on ("autolith-asdf")`, `:depends-on ("luna")` and `:capabilities ("tool")`. Put component ordering inside the `lode` module. Follow the [preflight key restrictions](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/preflight.lisp), including no top-level `:serial`, `:description`, `:license` or `:in-order-to`.
- `lode/package.lisp`, `lode/tools.lisp`: registration and argument handoff. Start with `autolith-luna.operation-catalog` only. Add host configuration, commands and domain registrations in step 4.
- `autolith-luna-tests.asd`: separate integration system. Run it explicitly via a new `make check-lode` target, even if the verification worker skips ASDF tests.

Include the GPL license, README, Makefile, completions and test fixtures. Exclude builds, upstream checkouts, settings and credentials. Verify the export contents before recommending Git installation: the local Git index currently contains only this plan. Luna uses SBCL contribs, so Slurm's Qlot pins for HTTP libraries do not apply.

For the first install put the trusted export under `~/common-lisp/local-luna/` in the disposable home. Make `luna.asd` discoverable to ASDF **before** verification and point the global `init.lisp` declaration at that same tree. The [worker](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/verify.lisp) uses selected source roots. Slurm encountered a missing transitive dependency with a Git declaration alone. Test Luna separately before claiming support for that route.

```lisp
(in-package :autolith)
(declare-lode :system "autolith-luna"
              :source (list :file
                            (namestring (merge-pathnames "common-lisp/local-luna/"
                                                        (user-homedir-pathname)))))
```

**Offline acceptance:** Run preflight and isolated verification. Start normally, inspect `(lodes)` and `(lode.info :system "autolith-luna")`, and call the catalog. Confirm the library and grammar resolve from the intended export without a preloaded copy. Check restart, removal and failed verification. Accept the catalog independently of live access.

## 4. Configure named targets and enable inventory

Add `lode/config.lisp` and `lode/commands.lisp`, depend on `autolith-manager` alongside `luna` and declare `:activate "autolith-luna:activate"`. During `:lode-verification` return a no-op cleanup before accessing host-only packages or settings. Resolve host functions at runtime. In the host, register commands and context under the lode's registration source. Return cleanup and unwind partial activation on errors.

- Read optional data-only `luna.sexp` beside global `init.lisp` under the effective config root. Disable reader evaluation. Validate unique named profiles, a configured default, verified HTTPS endpoint, trust settings, timeouts and credential references. Keep secret values outside settings, tool calls, context, logs and saved images. Missing configuration means offline-only, with no implicit CLI login or environment fallback.
- Provide `(luna-status)`, `(luna-profile :east)` with inspection and `:reset`, and `(luna-reload)`. Publish a fully validated replacement atomically. Keep the last valid snapshot on reload failure. Use one snapshot per call. Require reselection if a profile disappears.
- Store profile preference per conversation. Use the same Lisp accessor and setter for commands and request context. Snapshot parent preferences once for a child, respecting explicit child overrides. Show only the profile name and read ceiling when the namespace is available. Clear overrides on teardown.
- Require the explicit configured `profile` on every execution, even with a single target. The handler receives arguments without a conversation ID. Context communicates intent, not authority. Never route via a process-wide current target. Defer a mode selector while only reads are available. Enforce Luna's [client policy](../src/core.lisp) regardless of intent.
- Construct the client lazily after validation. Review [native HTTP behavior](../src/http.lisp): probes can skip certificate checks, renewal writes tokens and a 401 can trigger a retry. Require certificate and hostname verification throughout, bounded response size and time, no redirects, no prompts or credential writes, and no fallback or retry on denial. Use only a standalone Luna transport that meets these conditions.

## 5. Verify integration and rollback

1. Compare the discovered domains, operations, help and classes against the approved bindings in both directions. Add a fixture binding to an existing domain without editing the lode. Verify that adding a catalog descriptor alone grants no execution path.
2. Exercise two distinct mock targets, concurrent conversations, child snapshots, reset, custom config roots, missing settings, stale profiles and failed reload. Inspect actual request context. Confirm explicit routing and zero credential access for help, status and invalid calls.
3. Run all three inventory actions against disposable loopback HTTPS. Test invalid CA, hostname mismatch, oversized replies, access denial and credential redaction. Inspect logs and filesystem changes. Use no production controller.
4. After activation, reload, restart and reactivation, expect one catalog, two domain tools, three application commands and one context contributor, each registered once. Check failed activation and teardown for leaked registrations or state. Deactivate, verify persistent disablement after restart, uninstall while inactive, remove the declaration and restart to confirm absence. Revoke external access separately.
5. Run `make check` and `make check-lode` from the standalone export. Document installation, profile setup, examples, policy boundaries, tested versions and rollback in `README.org`.

**Expansion:** Review remaining families against the registry, including nested paths and aliases. Record which operations are externally callable, library/CLI-only or deferred. Add reviewed bindings through the same dispatcher, with argument and result tests. Decide on broader reads, writes and administration separately. Slurm's advisory mode and full-output options do not replace Luna's policy ceiling or redaction.