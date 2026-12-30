#!/usr/bin/env escript
%% -*- mode: erlang -*-
-mode(compile).

%% Runs before the rebar3 shell prompt. Loads dev.config and application specs.
%%
%% rebar3 runs script_file before it calls reread_config/2 and before app beams
%% are on the code path, so do not start applications here. Application startup
%% is handled by {eval, "ok = sws_srv_app:start()."} in rebar.config after the
%% shell is fully initialised.
main(_Args) ->
    ok = load_config("config/dev.config"),
    ok.

load_config(File) ->
    %% sys.config / dev.config is one term: [{App, Env}, ...].
    {ok, [Config]} = file:consult(filename:absname(File)),
    lists:foreach(fun apply_app_env/1, Config),
    ok.

%% Match rebar3's reread_config/2: persistent env survives application:load/start
%% (same as passing -config to erl at VM boot).
apply_app_env({App, Vars}) when is_atom(App), is_list(Vars) ->
    lists:foreach(fun({Key, Val}) ->
                        ok = application:set_env(App, Key, Val, [{persistent, true}])
                    end,
                    Vars),
    load_app(App);
apply_app_env(_) ->
    ok.

load_app(App) ->
    case application:load(App) of
        ok -> ok;
        {error, {already_loaded, App}} -> ok
    end.