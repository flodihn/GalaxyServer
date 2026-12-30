-module(socket_listener_init).

-behaviour(gen_server).

-export([start_link/0, start_link/1, start_acceptor_pool/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2,
         terminate/2, code_change/3]).

-define(SERVER, ?MODULE).
-define(TRANSPORT, ssl).

start_link() ->
    Port = case application:get_env(sws_srv, socket_port) of
               {ok, P} when is_integer(P) -> P;
               _ -> 9000
           end,
    start_link(Port).

start_link(Port) ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [Port], []).

%% Called after socket_acceptor_sup is up (see sws_srv_app:start/2).
start_acceptor_pool() ->
    gen_server:call(?SERVER, start_acceptor_pool).

init([Port]) ->
    {ok, Options} = application:get_env(sws_srv, listen_opts),
    %% Convert {0,0,0,0} -> "0.0.0.0"
    ListenAddr = inet:ntoa(proplists:get_value(ip, Options)),
    case ?TRANSPORT:listen(Port, Options) of
        {ok, ListenSocket} ->
            sws_srv_logger:info(
                "socket_listener_init: listening on ~s:~p",
                [ListenAddr, Port]),
            {ok, #{listen_socket => ListenSocket, port => Port, transport => ?TRANSPORT}};
        {error, Reason} ->
            {stop, Reason}
    end.

start_acceptor_pool(_Arg, 0) -> ok;
start_acceptor_pool(Arg, N) ->
    socket_acceptor_sup:start_child(Arg),
    start_acceptor_pool(Arg, N-1).

handle_call(start_acceptor_pool, _From, #{listen_socket := ListenSocket} = State) ->
    {ok, PoolSize} = application:get_env(sws_srv, acceptor_pool_size),
    ListenSocket = maps:get(listen_socket, State),
    start_acceptor_pool({ListenSocket, ?TRANSPORT}, PoolSize),
    sws_srv_logger:info(
        "socket_listener_init: started ~p acceptors (transport=~p)",
        [PoolSize, ?TRANSPORT]),
    {reply, ok, State};
handle_call(_Request, _From, State) ->
    {reply, ok, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, #{listen_socket := ListenSocket} = State) ->
    ?TRANSPORT:close(ListenSocket),
    ok.
    
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.