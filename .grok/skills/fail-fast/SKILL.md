---
name: fail-fast
description: >
  GalaxyServer fail-fast coding style: no defensive programming in server code.
  Pattern-match the happy path only; let bad input, missing config, and unexpected
  return values crash (badmatch, function_clause, etc.). No case/maybe chains,
  catch-all clauses, try/catch, or fallback defaults unless the user explicitly
  asks for defensive handling. Use when writing or reviewing Erlang under apps/,
  refactoring handlers, or when the user mentions fail-fast, crash, happy path,
  no defensive programming, or pattern match only.
---

# Fail-fast (GalaxyServer)

Apply this style in **all server/application code** under `apps/` unless the user explicitly instructs otherwise.

## Core rule

**No defensive programming.** Write the happy path with pattern matching and binding. If reality does not match, **let it crash**.

Defensive checks are allowed **only when the user explicitly asks** (e.g. "add error handling for unknown call sign", "return a generic error to the client").

## Do

- Single happy-path function bodies with `=` bindings on expected shapes:
  ```erlang
  handle_send_message_request(Rest, FromCharUid, Socket, Transport) ->
      [ToCallSign, Subject, Body] = game_protocol:parse_strings(Rest),
      {ok, #account_character{uuid = ToCharUid}} =
          account_srv:get_character_by_call_sign(ToCallSign),
      {atomic, {ok, _MessageId}} = comms_srv:send_message(
          FromCharUid, ToCharUid,
          list_to_binary(Subject),
          list_to_binary(Body)),
      game_protocol:send_simple_response(
          Transport, Socket, ?SEND_MESSAGE_RESPONSE, ?RESPONSE_SUCCESS).
  ```
- Read required config with strict match at startup:
  ```erlang
  {ok, Port} = application:get_env(sws_srv, socket_port),
  ```
- Thin modules; few functions; few branches.
- Put invalid **protocol/domain** outcomes in lower layers only when the user asked for client-visible error codes — still avoid catch-alls and generic "paper over" logic.

## Do not

- `case ... of` with `_ -> generic error` or logging-and-continue.
- `try ... catch` to swallow errors.
- Extra function clauses whose only job is to handle "wrong type" or "missing field".
- `maybe`, nested `case`, or helpers that exist only to supply defaults.
- `when` guards that duplicate validation already implied by session/state invariants.
- Fallback defaults for config (`application:get_env(App, Key, Default)`).
- `orelse` / `andalso` chains to paper over nil/undefined.

## Erlang-specific

| Situation | Fail-fast approach |
|-----------|-------------------|
| Wrong packet shape | `[A, B, C] = parse_strings(Rest)` — badmatch if not 3 strings |
| API returns error tuple | `{ok, Val} = api:call(...)` — crash on `{error, _}` |
| Optional config | Not optional — required keys live in `config/*.config`; crash if missing |
| Unknown gen_server reply | Do not add a catch-all `case`; match the success tuple only |

## Protocol handlers (`sws_srv`, socket states)

Default: one clause, happy path, crash on bad client data or downstream failure.

If the user wants **specific wire error codes** (e.g. `RESPONSE_ERROR_RECIPIENT_NOT_FOUND`), add **explicit** matches for those domain outcomes only — never a generic `_` branch that hides bugs.

## Config

Configuration belongs in `config/*.config`. Code assumes it is correct and complete. See `AGENTS.md` for rebar3 dev boot and `application:set_env` persistence.

## When reviewing or refactoring

1. Remove nested `case`, `try/catch`, and catch-all clauses unless user-requested.
2. Collapse to straight-line bindings on success shapes.
3. Delete helpers whose only purpose is defaulting or "safe" wrapping.
4. Leave intentional defensive code the user added — do not remove without asking (`preserve-user-edits`).

## Quick self-check

Before finishing a change, ask:

- Does any `_` branch hide a bug?
- Would an unexpected return value fail loudly?
- Did the user ask for this error path, or did I add it preemptively?

If preemptive → remove it.