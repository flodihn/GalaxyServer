-module(accepting).

-include("socket_acceptor.hrl").

-export([handle/3, release_and_continue/1]).

handle(internal, accept, Data = #data{listen_socket = LS, transport = T}) ->
    case transport_accept(T, LS) of
        {ok, ClientSocket} ->
            set_socket_opts(T, ClientSocket),
            log_accepted_client(T, ClientSocket),
            {next_state, connected, Data#data{client_socket = ClientSocket},
             [{next_event, internal, recv}]};
        {error, closed} ->
            {stop, normal};
        {error, Reason} ->
            sws_srv_logger:info(
                "socket_acceptor: accept failed (~p), retrying", [Reason]),
            {keep_state_and_data, [{state_timeout, 100, retry_accept}]}
    end;

handle(state_timeout, retry_accept, _Data) ->
    {keep_state_and_data, [{next_event, internal, accept}]};

handle(EventType, Event, _Data) ->
    logger:warning("socket_acceptor: unexpected ~p in accepting: ~p", [EventType, Event]),
    {keep_state_and_data, []}.

%% Return a finished client handler to the accept pool instead of stopping the process.
release_and_continue(Data = #data{client_socket = Socket, transport = T}) ->
    case Socket of
        undefined -> ok;
        _ -> T:close(Socket)
    end,
    {next_state, accepting, Data#data{
        client_socket = undefined,
        account_uuid = undefined,
        username = undefined,
        character = undefined},
     [{next_event, internal, accept}]}.

peername_socket({sslsocket, {gen_tcp, Port, _, _}, _}) ->
    Port;
peername_socket(Socket) ->
    Socket.

log_tls_handshake_failure(TcpSocket, Reason) ->
    case inet:peername(peername_socket(TcpSocket)) of
        {ok, {IP, Port}} ->
            sws_srv_logger:info(
                "socket_acceptor: TLS handshake failed for ~s: ~p",
                [format_ip_port(IP, Port), Reason]);
        {error, PeerErr} ->
            sws_srv_logger:info(
                "socket_acceptor: TLS handshake failed (peer ~p): ~p",
                [PeerErr, Reason])
    end.

log_accepted_client(Transport, Socket) ->
    case peer_address(Transport, Socket) of
        {ok, Peer} ->
            sws_srv_logger:info(
                "socket_acceptor: accepted client ~s, entering connected state",
                [Peer]);
        {error, Reason} ->
            sws_srv_logger:info(
                "socket_acceptor: accepted client (peer unknown: ~p), "
                "entering connected state",
                [Reason])
    end.

peer_address(ssl, Socket) ->
    peer_address_from(ssl:peername(Socket));
peer_address(gen_tcp, Socket) ->
    peer_address_from(inet:peername(Socket)).

peer_address_from({ok, {IP, Port}}) ->
    {ok, iolist_to_binary(format_ip_port(IP, Port))};
peer_address_from({error, _} = Error) ->
    Error.

format_ip_port(IP, Port) ->
    io_lib:format("~s:~p", [inet:ntoa(IP), Port]).

set_socket_opts(ssl, Socket) ->
    ssl:setopts(Socket, [binary, {packet, 0}, {active, false}]);
set_socket_opts(gen_tcp, Socket) ->
    inet:setopts(Socket, [binary, {packet, 0}, {active, false}]).

transport_accept(ssl, ListenSocket) ->
    case ssl:transport_accept(ListenSocket, infinity) of
        {ok, TcpSocket} ->
            log_tcp_accepted(ssl, TcpSocket),
            case ssl:handshake(TcpSocket) of
                {ok, SslSocket} ->
                    {ok, SslSocket};
                {error, Reason} = Err ->
                    log_tls_handshake_failure(TcpSocket, Reason),
                    ssl:close(TcpSocket),
                    Err
            end;
        {error, Reason} ->
            {error, Reason}
    end;
transport_accept(gen_tcp, ListenSocket) ->
    case gen_tcp:accept(ListenSocket) of
        {ok, TcpSocket} = Ok ->
            log_tcp_accepted(gen_tcp, TcpSocket),
            Ok;
        {error, _} = Err ->
            Err
    end.

log_tcp_accepted(Transport, TcpSocket) ->
    Msg = case Transport of
              ssl -> "socket_acceptor: TCP connection from ~s, starting TLS handshake";
              gen_tcp -> "socket_acceptor: TCP connection from ~s"
          end,
    case inet:peername(peername_socket(TcpSocket)) of
        {ok, {IP, Port}} ->
            sws_srv_logger:info(Msg, [format_ip_port(IP, Port)]);
        {error, PeerErr} ->
            sws_srv_logger:info(
                "socket_acceptor: TCP connection accepted (peer ~p)",
                [PeerErr])
    end.