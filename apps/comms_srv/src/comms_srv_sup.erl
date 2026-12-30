-module(comms_srv_sup).

-behaviour(supervisor).

-export([start_link/0, init/1]).

start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    SupFlags = {one_for_one, 5, 10},
    Comms = {
        comms_srv,
        {comms_srv, start_link, []},
        permanent,
        2000,
        worker,
        [comms_srv]},
    {ok, {SupFlags, [Comms]}}.