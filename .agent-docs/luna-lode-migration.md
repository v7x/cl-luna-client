# Luna migration to an Autolith v0.78.0 lode

## Decision

Add `autolith-luna` as a thin ASDF system beside `luna.asd`. Depend on `luna`, never the reverse. Keep `luna/cli`, `luna/tests`, `build/luna` and completion usable without Autolith. A Luna-only installation must work without Slurm, clusterctl or cl-credentials.

Target [Autolith v0.78.0](https://github.com/lambda-symbolics/autolith/releases/tag/v0.78.0) (`aa021b5`). On v0.77.8, prepare ordinary Lisp and offline tests only. Leave the current image and initialization files alone. First demonstrate a **catalog-only lode** in a disposable 0.78.0 instance. Add authorized inventory separately. Installation and activation never constitute permission to contact a controller.

### 1. Establish the standalone baseline (now)

`make check` passed in the current tree: 22 ASDF suites and 15 executable integration cases. Repeat it from a clean Luna-only source export with a fresh home and no sibling ASDF registrations. Verify `luna` loads without `luna/cli` and `build/luna --help` works.

Stage both ASD files at the export root, `src/`, `lode/`, `data/grammar.json`, GPL license and documentation. Include the Makefile, completions and test fixtures for development. Exclude `build/`, `luna-src/`, local settings and credentials. Start with a trusted local directory. The parent repository tracks Luna sources, so verify a standalone checkout actually contains the full export before offering a Git source.

### 2. Implement the offline adapter

Add `lode/package.lisp` and `lode/adapter.lisp` in a separate `autolith-luna` package. Keep these files independent of Autolith registration macros so their behavior can be tested before the upgrade.

Implement `operation-catalog` using `luna:operations`, `luna:find-operation`, `luna:operation-path`, `luna:operation-class` and `luna:operation-arguments`.

- Default to read descriptors. Return canonical paths, classifications and selected argument metadata.
- Support bounded prefix filtering and pagination. Start with a default limit of 25, maximum 100 and nonnegative integer offsets capped at 10,000.
- Return structured objects using `luna:obj` and vectors. Reject unknown fields and malformed arguments.
- Distinguish catalog entries from executable capabilities. A descriptor classified `:read` does not automatically become callable.

Add `tests/lode-adapter.lisp` and a separate `make test-lode-adapter` target. Reuse the assertion style of `tests/operations.lisp` without adding Autolith dependencies to `luna/tests`.

**Verification:** Check canonical paths, deterministic ordering, empty pages, invalid bounds and unknown operations. Run with a disposable home and a transport that fails on any request.

**Go:** The catalog works offline without controller discovery, credential access or CLI loading.

### 3. Test the inventory contract without credentials (before upgrade)

In `lode/inventory.lisp`, define a provider interface for exactly three actions. Accept only an approved cluster alias and, for lists, a page. Use an injected fixture provider now. With no provider, deny the request before any I/O.

| Operation | Luna API | Public result |
|---|---|---|
| `node-count` | `luna:list-nodes` | Integer count |
| `node-list` | `luna:list-nodes` | Bounded node names |
| `group-list` | `luna:list-groups` | Bounded group names |

For direct Luna reads, supply a function transport to `luna:make-client` with `:policy :read` (the default is `:write`). Use the exported functions in `src/crud.lisp`. Return only the count or case-sensitive sorted names, 30 per page, with a continuation flag. Match the existing inventory protocol: pages 1 through 9,999,999, default 1, no page for count. Reject names outside 1 to 64 ASCII letters, digits, underscores or hyphens. Never return a response object, full record or daemon text.

**Verification:** Simulate both collections, empty and multi-page results, malformed records, denials and transport errors. Assert zero requests for invalid arguments. Test `:write` and `:admin` rejection, redaction and that no login files are accessed. A passing fixture is not authorization to enable live tools.

### 4. Prove packaging with one offline tool (0.78.0 required)

Add `autolith-luna.asd` alongside `luna.asd`. Declare exactly one primary system, `autolith-luna`, with:

- `:class autolith-asdf:system` as a symbol.
- `:defsystem-depends-on ("autolith-asdf")`.
- `:depends-on ("luna")`.
- `:capabilities ("tool")` and explicit component dependencies for the package, adapter and `lode/commands.lisp`. Add the inventory component when exposing reads. Keep registration declarative. If state is necessary, use an exported activation function taking context and returning cleanup, and test deactivation.

Follow the restricted reader in [preflight.lisp](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/preflight.lisp). Omit unsupported keys including `:description`, `:license`, `:serial` and `:in-order-to`. Consult the [fixture ASD](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/tests/fixtures/lode-basic/lode-basic.asd) and [fixture source](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/tests/fixtures/lode-basic/source.lisp) for structure, but do not copy the string class or description blindly.

Register only `autolith-luna.operation-catalog` first via `autolith-asdf:defcommand`. Inspect the actual tool schema, argument decoding and response format. Per [installation.lisp](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/installation.lisp), the system name is the namespace. The handler receives an argument hash, not the tool context. Normal returns are wrapped as success. Use a bounded, explicit status envelope for results and denials, and test what the model sees. Never expose generic execution, CLI strings, raw requests, policy overrides or credential management. Add a short `defskill` only if needed to explain selection and paging.

**Verification:** After upgrading, run both preflight and real isolated verification. Follow [verify.lisp](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/verify.lisp) and [lode-tool-tests.lisp](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/tests/lode-tool-tests.lisp). Add `tests/lode-runtime.lisp` and `make check-lode` separately from ordinary Luna tests.

**Go:** Prove fresh startup resolves the adjacent `luna.asd` and grammar from the intended export. The worker uses selected roots rather than the inherited registry. Check for an already registered system masking a bad package in the [runtime](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/runtime.lisp). Run `check-lode` explicitly even if verification skips the ASDF test step. Require an actual catalog call, clean restart and removal with zero network, prompts or credential access. Stop here on loader incompatibility.

### 5. Enable inventory one provider at a time

Add `autolith-luna.node-count`, `autolith-luna.node-list` and `autolith-luna.group-list` only after step 4. Select exactly one provider in trusted operator configuration, never via tool arguments. Treat lode code as trusted in-process Lisp. Require separate enforcement for access to credentials and for caller scope.

- **Standalone:** For a dedicated single-scope instance, use an operator-provided read-only transport, pinned to one approved target. Keep authentication outside the image, for example behind a separately privileged local inventory service with a fixed action allowlist. Verify hostname and HTTPS chain on every network request, bound time and response size before buffering, and reject redirects. Do not silently use `luna:http-client`: native login can write tokens and its probe can skip certificate checks. If there is no suitable transport, ship the catalog first and keep live reads disabled.
- **Existing clusterctl deployment:** Reuse `clusterctl/autolith:call` in `../clusterctl/autolith/session.lisp` via an optional bridge. Clusterctl owns approval, session state and revocation. Require the authentic caller workspace, active grant and matching cluster and Luna scope. The 0.78.0 handler lacks caller context. Until the host can supply it reliably, keep using the existing workspace-scoped integration. Never substitute the install path, current directory or model input.
- **Optional named inventory:** `../cl-credentials/luna/README.md` describes a different protocol. Use only `luna-credentials/client:inventory` on the agent side, with operator-pinned service identity. Keep approval and store access outside Autolith. Never pass grant IDs through tool arguments, output or logs.

**Go:** Exercise missing, wrong-workspace, paused, expired, revoked and out-of-scope access with mock bridges. Stop on denial without retries or provider fallback. Test verified loopback HTTPS and invalid CA/hostname. For sibling integrations run `make check-inventory` or `make check-clusterctl` in the prepared disposable daemon environment, plus end-to-end calls through the lode. Recheck the standalone export without siblings.

### 6. Install, accept and document rollback

Use separate config, data and cache roots and a disposable home for steps 4 and 5. Only in the 0.78.0 test instance, add this [declaration](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/declaration.lisp) to `init.lisp`, replacing the example directory with the trusted export:

```lisp
(declare-lode :system "autolith-luna" :source '(:file "/absolute/path/to/local-luna/"))
```

Start normally. Inspect `(lodes)` and `(lode.info :system "autolith-luna")` after automatic verification and activation. Restart and check that each intended tool appears exactly once. A deliberate verification failure must not expose any tools.

Update `README.org` with installation, independent configuration, authorization boundaries, command examples and lifecycle instructions.

**Acceptance:** Confirm catalog availability after restart, inventory denial before configuration, successful synthetic inventory after explicit authorization, and denial from an unauthorized workspace. Inspect logs and filesystem changes for credential exposure. Repeat `make check`. Use no real controller sessions or grants.

**Rollback:** Deactivate and restart with the declaration present to check persistent disablement and tool removal. Uninstall while inactive, remove the declaration before the next startup, then restart and verify absence. Revoke external access separately. Remove 0.78-only initialization before returning to 0.77.8. Run `make check` again.

**Release gate:** Accept the offline lode independently. Enable each inventory provider only after its own isolation, authorization and rollback tests pass. Treat broader read coverage, writes and admin actions as separate decisions.