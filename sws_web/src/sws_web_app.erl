%%%-------------------------------------------------------------------
%% @doc sws_web public API
%% @end
%%%-------------------------------------------------------------------

-module(sws_web_app).

-behaviour(application).

-export([start/0, start/2, stop/1]).


start() ->
    application:start(sws_web).

start(_StartType, _StartArgs) ->
    sws_web_sup:start_link().

stop(_State) ->
    ok.

%% internal functions
