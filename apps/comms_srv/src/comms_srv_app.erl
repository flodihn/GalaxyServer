-module(comms_srv_app).

-behaviour(application).

-export([start/0, start/2, stop/1]).

start() ->
    mnesia:start(),
    application:start(comms_srv).

start(_StartType, _StartArgs) ->
    mnesia:start(),
    {ok, _} = application:ensure_all_started(account_srv),
    comms_srv_sup:start_link().

stop(_State) ->
    ok.