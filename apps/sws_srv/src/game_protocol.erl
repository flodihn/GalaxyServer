-module(game_protocol).

-export([
    parse_message/1,
    parse_strings/1,
    parse_uuid/1,
    parse_u64/1,
    parse_u16/1,
    encode_string/1,
    encode_uuid/1,
    encode_u8/1,
    encode_u16/1,
    encode_u64/1,
    send_response/3,
    send_simple_response/4
]).

-define(UUID_SIZE, 16).

%% Parse incoming packet body after the 1-byte message ID.
parse_message(<<Id:8, Rest/binary>>) ->
    Strings = parse_strings(Rest),
    {Id, Strings}.

%% Decode zero or more length-prefixed strings (2 byte len + bytes).
parse_strings(<<>>) ->
    [];
parse_strings(<<Len:16/big-unsigned-integer, Data:Len/binary, Rest/binary>>) ->
    [binary_to_list(Data) | parse_strings(Rest)].

parse_uuid(<<Uuid:?UUID_SIZE/binary, Rest/binary>>) ->
    {Uuid, Rest};
parse_uuid(Binary) ->
    error({invalid_uuid, byte_size(Binary)}).

parse_u64(<<N:64/big-unsigned-integer, Rest/binary>>) ->
    {N, Rest}.

parse_u16(<<N:16/big-unsigned-integer, Rest/binary>>) ->
    {N, Rest}.

encode_uuid(Uuid) when is_binary(Uuid), byte_size(Uuid) =:= ?UUID_SIZE ->
    Uuid;
encode_uuid(Uuid) ->
    error({invalid_uuid, Uuid}).

%% Encode a length-prefixed string (2 byte len + bytes, max 65535 bytes).
encode_string(Data) when is_binary(Data), byte_size(Data) =< 65535 ->
    <<(byte_size(Data)):16/big-unsigned-integer, Data/binary>>;
encode_string(Data) when is_binary(Data) ->
    error({string_too_large, byte_size(Data)});
encode_string(Data) when is_list(Data) ->
    encode_string(list_to_binary(Data));
encode_string(Data) ->
    encode_string(iolist_to_binary(io_lib:format("~p", [Data]))).

encode_u8(N) when is_integer(N), N >= 0, N =< 255 ->
    <<N:8>>.

encode_u16(N) when is_integer(N), N >= 0, N =< 65535 ->
    <<N:16/big-unsigned-integer>>.

encode_u64(N) when is_integer(N), N >= 0 ->
    <<N:64/big-unsigned-integer>>.

%% Send a fully formed inner packet (caller adds 2-byte size header).
send_response(Transport, Socket, InnerBin) ->
    log_outgoing_response(InnerBin),
    Size = byte_size(InnerBin),
    Transport:send(Socket, <<Size:16/big-unsigned-integer, InnerBin/binary>>).

log_outgoing_response(<<PacketId:8, Status:8>>) ->
    logger:info("game_protocol: sending response id=~p status=~p bytes=2",
                [PacketId, Status]);
log_outgoing_response(<<PacketId:8, _/binary>> = InnerBin) ->
    logger:info("game_protocol: sending response id=~p bytes=~p",
                [PacketId, byte_size(InnerBin)]);
log_outgoing_response(InnerBin) ->
    logger:info("game_protocol: sending response bytes=~p", [byte_size(InnerBin)]).

send_simple_response(Transport, Socket, RespId, Status) ->
    Inner = <<RespId:8, Status:8>>,
    send_response(Transport, Socket, Inner).