# Luna migration to an Autolith v0.78.0 lode

## Decision

Build `autolith-luna` as a standalone lode beside `luna.asd`. Depend on `luna`, never the reverse. Keep `luna/cli`, `luna/tests`, `build/luna` and completion usable without Autolith. Design and test the lode using only Luna and Autolith.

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

In `lode/inventory.lisp`, implement exactly three actions against an injected read-only Luna client. Use a fake transport for tests. Only list actions accept a page number. With no configured client, deny reads before any I/O.

| Operation | Luna API | Public result |
|---|---|---|
| `node-count` | `luna:list-nodes` | Integer count |
| `node-list` | `luna:list-nodes` | Bounded node names |
| `group-list` | `luna:list-groups` | Bounded group names |

Supply a function transport to `luna:make-client` with `:policy :read` (the default is `:write`). Use the exported functions in `src/crud.lisp`. Return only the count or case-sensitive sorted names, 30 per page, with a continuation flag. Require a positive integer page, default 1. Bound output size and reject unsafe names. Never return a response object, full record or daemon text.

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

### 5. Enable standalone Luna inventory

After step 4, add `autolith-luna.node-count`, `autolith-luna.node-list` and `autolith-luna.group-list`. Configure one read-only Luna target per instance. The operator chooses the endpoint, trusted CA and authentication setup outside tool arguments. Keep the catalog available without a controller.

Create the client on the first authorized read, never during installation, startup or verification. Use the same read-only client interface tested in step 3. Review `src/http.lisp` before reusing native authentication: the default probe can skip certificate checks and login can write tokens. Require verified HTTPS throughout, bound response size and time, and reject redirects. Keep secrets out of model output, logs and saved images.

**Go:** Exercise all three tools against disposable loopback HTTPS. Test missing configuration, invalid CA, hostname mismatch, access denial and oversized replies. Confirm the lode never retries a denial with other credentials. Run these checks from a Luna-only export.

### 6. Install, accept and document rollback

Use separate config, data and cache roots and a disposable home for steps 4 and 5. Only in the 0.78.0 test instance, add this [declaration](https://github.com/lambda-symbolics/autolith/blob/v0.78.0/src/lodes/declaration.lisp) to `init.lisp`, replacing the example directory with the trusted export:

```lisp
(declare-lode :system "autolith-luna" :source '(:file "/absolute/path/to/local-luna/"))
```

Start normally. Inspect `(lodes)` and `(lode.info :system "autolith-luna")` after automatic verification and activation. Restart and check that each intended tool appears exactly once. A deliberate verification failure must not expose any tools.

Update `README.org` with installation, independent configuration, authorization boundaries, command examples and lifecycle instructions.

**Acceptance:** Confirm catalog availability after restart, inventory denial before configuration and successful synthetic inventory against the configured test controller. Inspect logs and filesystem changes for credential exposure. Repeat `make check`. Use no production controller.

**Rollback:** Deactivate and restart with the declaration present to check persistent disablement and tool removal. Uninstall while inactive, remove the declaration before the next startup, then restart and verify absence. Revoke external access separately. Remove 0.78-only initialization before returning to 0.77.8. Run `make check` again.

**Release gate:** Accept the offline lode independently. Enable standalone reads after the inventory, authorization and rollback checks pass. Treat broader read coverage, writes and admin actions as separate decisions.