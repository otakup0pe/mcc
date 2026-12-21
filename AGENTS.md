# AGENTS.md

## Project

mcc ("Mea Culpa; Config") is an Erlang/OTP configuration library. It
resolves a single merged view of configuration from OTP application env,
file-backed overlay layers, OS environment, and in-memory overrides, and
serves reads from that merged state. Requires OTP 27+.

Published to Hex (`rebar3_hex` and `rebar3_ex_doc` are project plugins),
so the public API and its documentation are a release surface, not an
internal detail.

## Build and Test

```
make test            # consolidated gate -- builds the image, runs it
make test-local      # eunit + dialyzer + cover, on the host
make local-eunit     # eunit only
make local-ct        # common_test only
make local-dialyzer  # dialyzer only
make shell           # rebar3 shell with the mcc app loaded
make distclean       # nuke _build and the compose volumes
```

`make test` is the consolidated entrypoint and runs in Docker; it is
what a change must pass. The `local-*` targets are host-run and exist
for fast iteration — they need OTP 27 and rebar3 on the host.

## Build environment

Both the Docker image and CI pin their toolchain, and the two MUST agree:

- `Dockerfile.test` pins the Erlang base image to a full four-component
  tag, not a bare major.
- rebar3 is pinned to a specific published release escript via the
  `REBAR3_VERSION` build arg, because the Erlang image tag does NOT pin
  rebar3 — an uninstalled rebar3 drifts with the base image's build date.
- `.github/workflows/` installs the SAME pinned rebar3 version. ⛔ Do not
  change one side without the other, and do not reintroduce a `latest`
  download in CI: that silently gives local and CI builds different
  rebar3s.
- `rebar.config` declares `{minimum_otp_vsn, "27"}`, so an older OTP
  fails at configure time rather than somewhere confusing later.
- The compose test service bind-mounts the tree, so it runs as the
  invoking user (`RUN_AS`, exported by the Makefile) and starts with
  `make not-root`, which refuses uid 0. ⛔ Keep that guard on the compose
  command, not on `test-local`: CI runs `make test-local` as root inside
  its job container, where there is no host tree to protect.

## Precedence model

This is the thing to understand before changing anything. Merge order,
lowest priority to highest:

```
app_env  <  [ overlay layers band ]  <  os_env  <  override
```

The overlay layers band is an ordered list resolved at init and
re-resolved on `rehash/0`. Within the band, later layers win:

1. A synthesized read-only **legacy** layer, present whenever the
   historic `overlay_file` and/or `yaml_file` keys are set. It folds the
   consult `overlay_file` then the `yaml_file`. This is a compatibility
   shim: a config using only the legacy keys behaves identically to how
   it did before layers existed.
2. The explicit `overlay_layers` list, in declaration order. Each spec is
   a map of `#{name, file, format, writable}`.

⇒ An explicit layer therefore wins over a legacy file when both define a
key, which is the intended upgrade path: add an explicit writable layer
above an existing base file without disturbing that base file's
precedence.

`override` (`mcc:set/3`) is in-memory and non-persistent, and sits at the
top. `os_env` sits above the whole band.

⚠️ Changing these relative positions is a breaking change for every
consumer, not a refactor.

## Writes

- Writable layers (`writable => true`) are **consult format only**.
- Writes go through the `mcc` gen_server and are rewritten atomically;
  every write serializes through `handle_call`.
- `set/4` with a `layer` opt writes to that layer's file and persists
  across restart. With no `layer` key it is identical to `set/3` — an
  in-memory override.
- `unset/3` REQUIRES a `layer` opt. There is deliberately no
  override-layer delete; do not add one without a decision about what
  deleting a non-persistent value would even mean.

## Module Inventory

| Module | Description |
|--------|-------------|
| `mcc` | `gen_server` holding merged state, plus the entire public API: `set/3`, `set/4`, `unset/3`, `get/3`, `list/0`, `list/1`, `all/0`, `info/0`, `rehash/0`, `flush/0` |
| `mcc_store` | Layer resolution and file I/O: `resolve_layers/3`, `layer_read/1`, `layer_write/4`, `layer_delete/3`, plus `overlay_read/1` and `yaml_read/1` for the legacy formats, and `render/1` |
| `mcc_util` | Env lookups and value handling: `app_env/3`, `os_env/3`, `verify/1`, `cfgget/4`, `cfgset/4`, `cfgdel/3`, `autoval/1` |
| `mcc_event` | `gen_event` manager for config-change notifications: `add_sup_handler/2`, `delete_handler/1`, `notify/1` |
| `mcc_shell` | `shellbeam` behaviour — interactive `cfglist` / `cfgget` / `cfgset` / `cfgflush` commands. Excluded from dialyzer (see below) |
| `mcc_app` | `application` callback |
| `mcc_sup` | Top-level supervisor |

## Tests

| Module | Description |
|--------|-------------|
| `mcc_test` | Public API and merge-precedence coverage |
| `mcc_store_test` | Layer resolution, reads, and atomic writes |
| `mcc_layer_test` | Layer band construction and ordering, including the legacy shim |
| `mcc_util_test` | Env lookup and value coercion |
| `mcc_shell_test` | Shell command surface |

`ct_opts` points common_test at `test/`, so eunit `_test` modules and any
CT suites share that directory.

## Dependencies

- `yamerl` — YAML parsing, pinned to an immutable ref.
- `magicbeam` — provides the `shellbeam` behaviour `mcc_shell` implements.
  Tracks a branch rather than a tag, so `rebar.lock` is the only thing
  holding it still; treat the lock as the shipped source of truth.
- `covertool` — test profile only, for coverage export.

## Conventions

- `warnings_as_errors` is enabled. All code must compile clean.
- Dialyzer runs with `error_handling`, `underspecs` and
  `unmatched_returns`. All three are strict: an unmatched return or a
  spec looser than the implementation is a build failure, not a warning.
- `mcc_shell` is in `exclude_mods` for dialyzer because its command
  surface is driven by the `shellbeam` behaviour. ⚠️ That exclusion means
  type errors in that module are NOT caught — cover it with tests
  instead.
- No catch-all error handling. Catch a named error class for a named data
  condition, and let genuine bugs crash.
- Prefer returning `{error, Reason}` tuples over throwing.
- A dialyzer `unreachable code` or `can never match` warning on a thin
  wrapper usually means the `-spec` is wrong, not that the code is dead —
  the spec is often dialyzer's only type information at that call site.
