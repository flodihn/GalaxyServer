-module(playing).

-include("game_packets.hrl").
-include("account.hrl").
-include("comms_srv_defs.hrl").
-include("socket_acceptor.hrl").

-export([handle/3]).

handle(internal, recv, Data = #data{client_socket = Socket, transport = T, character = Character}) ->
    case socket_acceptor:recv_packet(Socket, T) of
        {ok, Payload} ->
            handle_payload(Payload, Character, Socket, T),
            {keep_state_and_data, [{next_event, internal, recv}]};
        closed ->
            logger:info("socket_acceptor: client disconnected from playing state"),
            accepting:release_and_continue(Data);
        {error, Reason} ->
            logger:error("socket_acceptor: recv error in playing state: ~p", [Reason]),
            {stop, {shutdown, Reason}}
    end;

handle(EventType, Event, _Data) ->
    logger:warning("socket_acceptor: unexpected ~p in playing: ~p", [EventType, Event]),
    {keep_state_and_data, [{next_event, internal, recv}]}.

handle_payload(<<?CREATE_ACCOUNT_REQUEST, _/binary>>, _Character, _Socket, _Transport) ->
    logger:info("socket_acceptor: ignoring create account packet in playing state");
handle_payload(<<?DELETE_ACCOUNT_REQUEST, _/binary>>, _Character, _Socket, _Transport) ->
    logger:info("socket_acceptor: ignoring delete account packet in playing state");
handle_payload(<<?ACCOUNT_LOGIN_REQUEST, _/binary>>, _Character, _Socket, _Transport) ->
    logger:info("socket_acceptor: ignoring login packet in playing state");
handle_payload(<<?CREATE_CHARACTER_REQUEST, _/binary>>, _Character, _Socket, _Transport) ->
    logger:info("socket_acceptor: ignoring create character packet in playing state");
handle_payload(<<?DELETE_CHARACTER_REQUEST, _/binary>>, _Character, _Socket, _Transport) ->
    logger:info("socket_acceptor: ignoring delete character packet in playing state");
handle_payload(<<?SELECT_CHARACTER_REQUEST, _/binary>>, _Character, _Socket, _Transport) ->
    logger:info("socket_acceptor: ignoring select character packet in playing state");

handle_payload(<<?NEWS_REQUEST, _Rest/binary>>, _Character, Socket, Transport) ->
    handle_news_request(Socket, Transport);

handle_payload(<<?GET_MESSAGES_REQUEST, _Rest/binary>>, Character, Socket, Transport) ->
    handle_get_messages_request(Character, Socket, Transport);

handle_payload(<<?SEND_MESSAGE_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_send_message_request(Rest, Character, Socket, Transport);

handle_payload(<<?MARK_MESSAGE_READ_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_mark_message_read_request(Rest, Character, Socket, Transport);

handle_payload(<<?DELETE_MESSAGE_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_delete_message_request(Rest, Character, Socket, Transport);

handle_payload(<<?LIST_FORUM_TOPICS_REQUEST, _Rest/binary>>, Character, Socket, Transport) ->
    handle_list_forum_topics_request(Character, Socket, Transport);

handle_payload(<<?LIST_FORUM_POSTS_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_list_forum_posts_request(Rest, Character, Socket, Transport);

handle_payload(<<?CREATE_FORUM_POST_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_create_forum_post_request(Rest, Character, Socket, Transport);

handle_payload(<<?DELETE_FORUM_POST_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_delete_forum_post_request(Rest, Character, Socket, Transport);

handle_payload(<<?REPLY_FORUM_POST_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_reply_forum_post_request(Rest, Character, Socket, Transport);

handle_payload(<<?LIST_FORUM_REPLIES_REQUEST, Rest/binary>>, Character, Socket, Transport) ->
    handle_list_forum_replies_request(Rest, Character, Socket, Transport);

handle_payload(Payload, _Character, _Socket, _Transport) ->
    logger:warning(
        "socket_acceptor: unknown packet id=~p in playing state",
        [socket_acceptor:packet_id(Payload)]).

handle_news_request(Socket, Transport) ->
    case comms_srv:get_recent_news() of
        {atomic, NewsRecs} ->
            Payload = encode_news_response(NewsRecs),
            game_protocol:send_response(Transport, Socket, Payload);
        Error ->
            logger:error("comms_srv error: ~p", [Error]),
            game_protocol:send_simple_response(
                Transport, Socket, ?NEWS_RESPONSE, ?RESPONSE_ERROR_GENERIC)
    end.

encode_news_response(NewsRecs) ->
    NewsData = iolist_to_binary([encode_news_item(N) || N <- NewsRecs]),
    <<
        ?NEWS_RESPONSE:8,
        (game_protocol:encode_u8(?RESPONSE_SUCCESS))/binary,
        (game_protocol:encode_u8(length(NewsRecs)))/binary,
        NewsData/binary
    >>.

encode_news_item(#news{title = Title, content = Content, timestamp = Ts}) ->
    [
        game_protocol:encode_string(Title),
        game_protocol:encode_string(Content),
        game_protocol:encode_u64(Ts)
    ].

handle_get_messages_request(#account_character{uuid = CharUid}, Socket, Transport) ->
    case comms_srv:get_messages_for_character(CharUid) of
        {atomic, MessageRecs} ->
            Payload = encode_messages_response(MessageRecs),
            game_protocol:send_response(Transport, Socket, Payload);
        Error ->
            logger:error("comms_srv get_messages_for_character error: ~p", [Error]),
            game_protocol:send_simple_response(
                Transport, Socket, ?GET_MESSAGES_RESPONSE, ?RESPONSE_ERROR_GENERIC)
    end.

handle_send_message_request(Rest, #account_character{uuid = FromCharUid}, Socket, Transport) ->
    [ToCallSign, Subject, Body] = game_protocol:parse_strings(Rest),
    case account_srv:get_character_by_call_sign(ToCallSign) of
        {ok, #account_character{uuid = ToCharUid}} ->
            {atomic, {ok, _MessageId}} = comms_srv:send_message(
                FromCharUid,
                ToCharUid,
                list_to_binary(Subject),
                list_to_binary(Body)),
            game_protocol:send_simple_response(
                Transport, Socket, ?SEND_MESSAGE_RESPONSE, ?RESPONSE_SUCCESS);
        {error, not_found} ->
            game_protocol:send_simple_response(
                Transport, Socket, ?SEND_MESSAGE_RESPONSE, ?RESPONSE_ERROR_RECIPIENT_NOT_FOUND)
    end.

handle_mark_message_read_request(Rest, #account_character{uuid = OwnerCharUid}, Socket, Transport) ->
    {MessageId, <<>>} = game_protocol:parse_u64(Rest),
    case comms_srv:mark_message_read(OwnerCharUid, MessageId) of
        {atomic, ok} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?MARK_MESSAGE_READ_RESPONSE,
                ?MARK_MESSAGE_READ_STATUS_SUCCESS);
        {atomic, {error, not_found}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?MARK_MESSAGE_READ_RESPONSE,
                ?MARK_MESSAGE_READ_STATUS_NOT_FOUND)
    end.

handle_delete_message_request(Rest, #account_character{uuid = OwnerCharUid}, Socket, Transport) ->
    {MessageId, <<>>} = game_protocol:parse_u64(Rest),
    case comms_srv:delete_message(OwnerCharUid, MessageId) of
        {atomic, ok} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?DELETE_MESSAGE_RESPONSE,
                ?DELETE_MESSAGE_STATUS_SUCCESS);
        {atomic, {error, not_found}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?DELETE_MESSAGE_RESPONSE,
                ?DELETE_MESSAGE_STATUS_NOT_FOUND)
    end.

encode_messages_response(MessageRecs) ->
    MessageData = iolist_to_binary([encode_message_item(M) || M <- MessageRecs]),
    <<
        ?GET_MESSAGES_RESPONSE:8,
        (game_protocol:encode_u8(?RESPONSE_SUCCESS))/binary,
        (game_protocol:encode_u8(length(MessageRecs)))/binary,
        MessageData/binary
    >>.

encode_message_item(#private_message{
    id = Id,
    from_call_sign = From,
    to_call_sign = To,
    subject = Subject,
    body = Body,
    received_timestamp = Ts,
    read = Read
}) ->
    [
        game_protocol:encode_u64(Id),
        game_protocol:encode_string(From),
        game_protocol:encode_string(To),
        game_protocol:encode_string(Subject),
        game_protocol:encode_string(Body),
        game_protocol:encode_u64(Ts),
        game_protocol:encode_u8(Read)
    ].

handle_list_forum_topics_request(#account_character{faction = Faction}, Socket, Transport) ->
    case comms_srv:list_forum_topics(Faction) of
        {atomic, Topics} ->
            Payload = encode_forum_topics_response(Topics),
            game_protocol:send_response(Transport, Socket, Payload);
        Error ->
            logger:error("comms_srv list_forum_topics error: ~p", [Error]),
            game_protocol:send_simple_response(
                Transport, Socket, ?LIST_FORUM_TOPICS_RESPONSE, ?RESPONSE_ERROR_GENERIC)
    end.

encode_forum_topics_response(Topics) ->
    TopicData = iolist_to_binary([encode_forum_topic_item(T) || T <- Topics]),
    <<
        ?LIST_FORUM_TOPICS_RESPONSE:8,
        (game_protocol:encode_u8(?RESPONSE_SUCCESS))/binary,
        (game_protocol:encode_u8(length(Topics)))/binary,
        TopicData/binary
    >>.

encode_forum_topic_item(#forum_topic{id = Id, title = Title, description = Description}) ->
    [
        game_protocol:encode_u64(Id),
        game_protocol:encode_string(Title),
        game_protocol:encode_string(Description)
    ].

handle_list_forum_posts_request(Rest, #account_character{faction = Faction}, Socket, Transport) ->
    {TopicId, Rest2} = game_protocol:parse_u64(Rest),
    {Page, <<>>} = game_protocol:parse_u16(Rest2),
    case comms_srv:list_forum_posts(Faction, TopicId, Page) of
        {atomic, {ok, Page, TotalPages, Posts}} ->
            Payload = encode_forum_posts_response(Page, TotalPages, Posts),
            game_protocol:send_response(Transport, Socket, Payload);
        {atomic, {error, topic_not_found}} ->
            game_protocol:send_simple_response(
                Transport, Socket, ?LIST_FORUM_POSTS_RESPONSE, 1);
        Error ->
            logger:error("comms_srv list_forum_posts error: ~p", [Error]),
            game_protocol:send_simple_response(
                Transport, Socket, ?LIST_FORUM_POSTS_RESPONSE, ?RESPONSE_ERROR_GENERIC)
    end.

encode_forum_posts_response(Page, TotalPages, Posts) ->
    PostData = iolist_to_binary([encode_forum_post_item(P) || P <- Posts]),
    <<
        ?LIST_FORUM_POSTS_RESPONSE:8,
        (game_protocol:encode_u8(?RESPONSE_SUCCESS))/binary,
        (game_protocol:encode_u16(Page))/binary,
        (game_protocol:encode_u16(TotalPages))/binary,
        (game_protocol:encode_u8(length(Posts)))/binary,
        PostData/binary
    >>.

encode_forum_post_item(#forum_post{
    id = Id,
    author_char_uid = AuthorUid,
    author_call_sign = Author,
    title = Title,
    content = Content,
    created_timestamp = Ts
}) ->
    [
        game_protocol:encode_u64(Id),
        game_protocol:encode_uuid(AuthorUid),
        game_protocol:encode_string(Author),
        game_protocol:encode_string(Title),
        game_protocol:encode_string(Content),
        game_protocol:encode_u64(Ts)
    ].

handle_create_forum_post_request(
    Rest,
    #account_character{uuid = CharUid, faction = Faction, call_sign = CallSign},
    Socket, Transport
) ->
    {TopicId, Rest2} = game_protocol:parse_u64(Rest),
    [Title, Content] = game_protocol:parse_strings(Rest2),
    case comms_srv:create_forum_post(
        Faction,
        CharUid,
        CallSign,
        TopicId,
        list_to_binary(Title),
        list_to_binary(Content)) of
        {atomic, {ok, _PostId}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?CREATE_FORUM_POST_RESPONSE,
                ?CREATE_FORUM_POST_STATUS_SUCCESS);
        {atomic, {error, topic_not_found}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?CREATE_FORUM_POST_RESPONSE,
                ?CREATE_FORUM_POST_STATUS_TOPIC_NOT_FOUND)
    end.

handle_delete_forum_post_request(
    Rest,
    #account_character{uuid = CharUid, faction = Faction},
    Socket, Transport
) ->
    {PostId, <<>>} = game_protocol:parse_u64(Rest),
    case comms_srv:delete_forum_post(Faction, CharUid, PostId) of
        {atomic, ok} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?DELETE_FORUM_POST_RESPONSE,
                ?DELETE_FORUM_POST_STATUS_SUCCESS);
        {atomic, {error, not_found}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?DELETE_FORUM_POST_RESPONSE,
                ?DELETE_FORUM_POST_STATUS_NOT_FOUND);
        {atomic, {error, not_owner}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?DELETE_FORUM_POST_RESPONSE,
                ?DELETE_FORUM_POST_STATUS_NOT_OWNER)
    end.

handle_reply_forum_post_request(
    Rest,
    #account_character{uuid = CharUid, faction = Faction, call_sign = CallSign},
    Socket, Transport
) ->
    {PostId, Rest2} = game_protocol:parse_u64(Rest),
    [Content] = game_protocol:parse_strings(Rest2),
    case comms_srv:reply_to_forum_post(
        Faction, CharUid, CallSign, PostId, list_to_binary(Content)) of
        {atomic, {ok, _ReplyId}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?REPLY_FORUM_POST_RESPONSE,
                ?REPLY_FORUM_POST_STATUS_SUCCESS);
        {atomic, {error, not_found}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?REPLY_FORUM_POST_RESPONSE,
                ?REPLY_FORUM_POST_STATUS_NOT_FOUND);
        {atomic, {error, invalid_parent}} ->
            game_protocol:send_simple_response(
                Transport, Socket,
                ?REPLY_FORUM_POST_RESPONSE,
                ?REPLY_FORUM_POST_STATUS_INVALID_PARENT)
    end.

handle_list_forum_replies_request(Rest, #account_character{faction = Faction}, Socket, Transport) ->
    {PostId, <<>>} = game_protocol:parse_u64(Rest),
    case comms_srv:list_forum_replies(Faction, PostId) of
        {atomic, {ok, Replies}} ->
            Payload = encode_forum_replies_response(Replies),
            game_protocol:send_response(Transport, Socket, Payload);
        {atomic, {error, not_found}} ->
            game_protocol:send_simple_response(
                Transport, Socket, ?LIST_FORUM_REPLIES_RESPONSE, 1);
        {atomic, {error, invalid_parent}} ->
            game_protocol:send_simple_response(
                Transport, Socket, ?LIST_FORUM_REPLIES_RESPONSE, 2);
        Error ->
            logger:error("comms_srv list_forum_replies error: ~p", [Error]),
            game_protocol:send_simple_response(
                Transport, Socket, ?LIST_FORUM_REPLIES_RESPONSE, ?RESPONSE_ERROR_GENERIC)
    end.

encode_forum_replies_response(Replies) ->
    ReplyData = iolist_to_binary([encode_forum_reply_item(R) || R <- Replies]),
    <<
        ?LIST_FORUM_REPLIES_RESPONSE:8,
        (game_protocol:encode_u8(?RESPONSE_SUCCESS))/binary,
        (game_protocol:encode_u8(length(Replies)))/binary,
        ReplyData/binary
    >>.

encode_forum_reply_item(#forum_post{
    id = Id,
    author_char_uid = AuthorUid,
    author_call_sign = Author,
    content = Content,
    created_timestamp = Ts
}) ->
    [
        game_protocol:encode_u64(Id),
        game_protocol:encode_uuid(AuthorUid),
        game_protocol:encode_string(Author),
        game_protocol:encode_string(Content),
        game_protocol:encode_u64(Ts)
    ].