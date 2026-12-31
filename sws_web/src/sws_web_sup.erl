%%%-------------------------------------------------------------------
%% @doc sws_web top level supervisor.
%% @end
%%%-------------------------------------------------------------------

-module(sws_web_sup).

-behaviour(supervisor).

-export([start_link/0]).

-export([init/1]).

-define(SERVER, ?MODULE).

start_link() ->
    supervisor:start_link(sws_web_sup, []).

init([]) ->
    WebCache = ets:new(web_cache, [public, set]),
    ElliOpts = [{callback, web_callback}, {port, 80}, {callback_args, WebCache}],
    SupFlags = #{
        strategy => one_for_all,
        intensity => 0,
        period => 1
    },
    ChildSpecs = [
        #{
            id => sws_web,
            start => {elli, start_link, [ElliOpts]}
        }
    ],
    {ok, {SupFlags, ChildSpecs}}.

%% internal functions
