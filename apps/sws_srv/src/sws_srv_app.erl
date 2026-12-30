-module(sws_srv_app).

-behaviour(application).

%% Application callbacks
-export([start/0, start/2, stop/1]).

%% ===================================================================
%% Start function from shell (only for development)
%% ===================================================================
start() ->
    maybe_start_observer().

maybe_start_observer() ->
    case application:get_env(sws_srv, start_observer) of
        {ok, true} -> observer:start();
        _ -> ok
    end.

%% ===================================================================
%% Application callbacks
%% ===================================================================

start(_StartType, _StartArgs) ->
    sws_srv_logger:configure(),
    {ok, Pid} = sws_srv_sup:start_link(),
    ok = socket_listener_init:start_acceptor_pool(),
    maybe_start_observer(),
    {ok, Pid}.

stop(_State) ->
    ok.
