-module(socket_sup).

-behaviour(supervisor).

-export([start_link/0, init/1]).

start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    %% rest_for_one: start listener then acceptor sup; on shutdown acceptor sup stops first.
    SupFlags = #{strategy => rest_for_one,
                 intensity => 10,
                 period => 10},

    ListenerInit = #{
        id => socket_listener_init,
        start => {socket_listener_init, start_link, []},
        restart => permanent,
        shutdown => 5000,
        type => worker,
        modules => [socket_listener_init]
    },

    AcceptorSup = #{
        id => socket_acceptor_sup,
        start => {socket_acceptor_sup, start_link, []},
        restart => permanent,
        shutdown => 5000,
        type => supervisor,
        modules => [socket_acceptor_sup]
    },

    {ok, {SupFlags, [ListenerInit, AcceptorSup]}}.