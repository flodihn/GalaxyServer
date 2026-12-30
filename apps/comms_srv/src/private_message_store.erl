-module(private_message_store).

-include("comms_srv_defs.hrl").

-export([init/0, put_message/7, list_messages/1, mark_read/2, delete_message/2, shard_table/1]).

-define(SHARD_COUNT, 16).

init() ->
    lists:foreach(fun(N) -> ensure_shard_table(N) end, lists:seq(0, ?SHARD_COUNT - 1)),
    ok.

put_message(ToCharUid, FromCharUid, ToCallSign, FromCallSign, Subject, Body, ReceivedTimestamp) ->
    MessageId = erlang:unique_integer([positive]),
    Message = #private_message{
        id = MessageId,
        to_char_uid = ToCharUid,
        from_char_uid = FromCharUid,
        to_call_sign = ToCallSign,
        from_call_sign = FromCallSign,
        subject = Subject,
        body = Body,
        received_timestamp = ReceivedTimestamp,
        read = 0
    },
    Table = shard_table(ToCharUid),
    T = fun() ->
        mnesia:write(Table, Message, write),
        {ok, MessageId}
    end,
    mnesia:transaction(T).

list_messages(CharUid) ->
    Table = shard_table(CharUid),
    T = fun() ->
        Matches = mnesia:match_object(
            Table,
            #private_message{to_char_uid = CharUid, _ = '_'},
            read),
        Sorted = lists:sort(
            fun(#private_message{received_timestamp = A},
               #private_message{received_timestamp = B}) ->
                A >= B
            end,
            Matches),
        Sorted
    end,
    mnesia:transaction(T).

mark_read(OwnerCharUid, MessageId)
    when is_binary(OwnerCharUid), is_integer(MessageId) ->
    with_owned_message(OwnerCharUid, MessageId, fun(Table, Message) ->
        mnesia:write(Table, Message#private_message{read = 1}, write),
        ok
    end).

delete_message(OwnerCharUid, MessageId)
    when is_binary(OwnerCharUid), is_integer(MessageId) ->
    with_owned_message(OwnerCharUid, MessageId, fun(Table, _Message) ->
        mnesia:delete({Table, MessageId}),
        ok
    end).

with_owned_message(OwnerCharUid, MessageId, Action) ->
    Table = shard_table(OwnerCharUid),
    T = fun() ->
        case mnesia:read(Table, MessageId) of
            [Message] when Message#private_message.to_char_uid =:= OwnerCharUid ->
                Action(Table, Message);
            _ ->
                {error, not_found}
        end
    end,
    mnesia:transaction(T).

shard_table(CharUid) when is_binary(CharUid), byte_size(CharUid) =:= 16 ->
    <<Byte:8, _/binary>> = CharUid,
    shard_table_from_nibble(Byte bsr 4);
shard_table(CharUid) ->
    error({invalid_char_uid, CharUid}).

shard_table_from_nibble(Nibble) when Nibble >= 0, Nibble =< 15 ->
    list_to_atom("private_message_" ++ nibble_to_hex(Nibble)).

nibble_to_hex(N) when N < 10 ->
    integer_to_list(N);
nibble_to_hex(N) ->
    [$a + (N - 10)].

ensure_shard_table(Nibble) ->
    Table = shard_table_from_nibble(Nibble),
    change_to_disc_schema(),
    case mnesia:create_table(Table, [
        {record_name, private_message},
        {disc_copies, [node()]},
        {type, set},
        {attributes, record_info(fields, private_message)}
    ]) of
        {atomic, ok} ->
            ensure_to_char_uid_index(Table);
        {aborted, {already_exists, Table}} ->
            ensure_to_char_uid_index(Table);
        {aborted, {already_exists, Table, _}} ->
            ensure_to_char_uid_index(Table);
        {aborted, Reason} ->
            error({create_table_failed, Table, Reason})
    end.

ensure_to_char_uid_index(Table) ->
    case lists:member(to_char_uid, mnesia:table_info(Table, index)) of
        true -> ok;
        false -> mnesia:add_table_index(Table, to_char_uid)
    end.

change_to_disc_schema() ->
    mnesia:change_config(extra_db_nodes, [node()]),
    mnesia:change_table_copy_type(schema, node(), disc_copies).