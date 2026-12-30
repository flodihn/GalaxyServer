# GalaxyServer — Agent Instructions

## New files

Before creating any new file in this repository, **ask the human for permission first**. Do not create new files without explicit confirmation.

This includes (but is not limited to) source files, scripts, config files, markdown docs, and helper utilities. Editing existing files does not require prior approval unless the human has asked you to preserve manual edits.

## Server code style

In server/application code (Erlang services under `apps/`), follow a **strict config, fail-fast** style:

- **No defensive programming** — do not wrap config reads in `case`/`maybe` chains to paper over bad input.
- **No fallback defaults** — if a required config key is missing or invalid, let it crash at startup (e.g. `{ok, Value} = application:get_env(App, Key)`).
- **Fewer functions, fewer code paths** — avoid helper wrappers whose only job is to supply “sane” defaults; read config where it is needed and keep the module thin.

Configuration belongs in `config/*.config`. The code assumes it is correct and complete.

**rebar3 shell boot order:** `scripts/dev_boot.escript` runs *before* rebar3 loads `{shell, [{config, ...}]}`. Dev boot must call `load_config/1` before `application:start/*`; do not assume `application:get_env/2` is populated when the script starts. Use `application:set_env(App, Key, Val, [{persistent, true}])` so values survive `application:load/start` (same as `-config` at VM boot). When reading `config/*.config` via `file:consult/1`, the file is **one** term: `{ok, [{App, Env}, ...]}` — unwrap the inner list before iterating apps.