-module(connected).

-include("game_packets.hrl").
-include("account.hrl").
-include("faction_defs.hrl").
-include("socket_acceptor.hrl").

-export([handle/3]).

handle(internal, recv, Data = #data{client_socket = Socket, transport = T}) ->
    case socket_acceptor:recv_packet(Socket, T) of
        {ok, Payload} ->
            case handle_payload(Payload, Data, Socket, T) of
                {playing, NewData} ->
                    {next_state, playing, NewData, [{next_event, internal, recv}]};
                {connected, NewData} ->
                    {keep_state, NewData, [{next_event, internal, recv}]}
            end;
        closed ->
            logger:info("socket_acceptor: client disconnected from connected state"),
            accepting:release_and_continue(Data);
        {error, Reason} ->
            logger:error("socket_acceptor: recv error in connected state: ~p", [Reason]),
            {stop, {shutdown, Reason}}
    end;

handle(EventType, Event, _Data) ->
    logger:warning("socket_acceptor: unexpected ~p in connected: ~p", [EventType, Event]),
    {keep_state_and_data, [{next_event, internal, recv}]}.

handle_payload(<<?CREATE_ACCOUNT_REQUEST, Rest/binary>>, Data, Socket, Transport) ->
    case game_protocol:parse_strings(Rest) of
        [Username, Email, Password] ->
            handle_create_account(Username, Email, Password, Data, Socket, Transport);
        Strings ->
            logger:warning("socket_acceptor: bad create account payload: ~p", [Strings]),
            game_protocol:send_simple_response(
                Transport, Socket, ?CREATE_ACCOUNT_RESPONSE, ?RESPONSE_ERROR_GENERIC),
            {connected, Data}
    end;

handle_payload(<<?DELETE_ACCOUNT_REQUEST, Rest/binary>>, Data, Socket, Transport) ->
    case game_protocol:parse_strings(Rest) of
        [Username, Password] ->
            handle_delete_account(Username, Password, Socket, Transport),
            {connected, Data};
        Strings ->
            logger:warning("socket_acceptor: bad delete account payload: ~p", [Strings]),
            game_protocol:send_simple_response(
                Transport, Socket, ?DELETE_ACCOUNT_RESPONSE, ?RESPONSE_ERROR_GENERIC),
            {connected, Data}
    end;

handle_payload(<<?ACCOUNT_LOGIN_REQUEST, Rest/binary>>, Data, Socket, Transport) ->
    case game_protocol:parse_strings(Rest) of
        [Username, Password] ->
            handle_login(Username, Password, Data, Socket, Transport);
        Strings ->
            logger:warning("socket_acceptor: bad login payload: ~p", [Strings]),
            game_protocol:send_simple_response(
                Transport, Socket, ?ACCOUNT_LOGIN_RESPONSE, ?RESPONSE_ERROR_GENERIC),
            {connected, Data}
    end;

handle_payload(<<?CREATE_CHARACTER_REQUEST, Rest/binary>>, Data, Socket, Transport) ->
    [CallSign, FirstName, LastName, Faction] = game_protocol:parse_strings(Rest),
    handle_create_character(CallSign, FirstName, LastName, Faction, Data, Socket, Transport);

handle_payload(<<?SELECT_CHARACTER_REQUEST, Rest/binary>>, Data, Socket, Transport) ->
    try
        {CharacterUuid, _} = game_protocol:parse_uuid(Rest),
        handle_select_character(CharacterUuid, Data, Socket, Transport)
    catch
        _:_ ->
            game_protocol:send_simple_response(
                Transport, Socket, ?SELECT_CHARACTER_RESPONSE, ?RESPONSE_ERROR_GENERIC),
            {connected, Data}
    end;

handle_payload(<<?DELETE_CHARACTER_REQUEST, Rest/binary>>, Data, Socket, Transport) ->
    try
        {CharacterUuid, _} = game_protocol:parse_uuid(Rest),
        handle_delete_character(CharacterUuid, Data, Socket, Transport)
    catch
        _:_ ->
            game_protocol:send_simple_response(
                Transport, Socket, ?DELETE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_GENERIC),
            {connected, Data}
    end;

handle_payload(<<?GET_FACTIONS_REQUEST, _Rest/binary>>, Data, Socket, Transport) ->
    handle_get_factions_request(Data, Socket, Transport);

handle_payload(Payload, Data, _Socket, _Transport) ->
    logger:info(
        "socket_acceptor: ignoring packet id=~p in connected state",
        [socket_acceptor:packet_id(Payload)]),
    {connected, Data}.

handle_create_account(Username, Email, Password, Data, Socket, Transport) ->
    UsernameBin = list_to_binary(Username),
    Res = account_srv:create(
        {username, UsernameBin},
        {email, list_to_binary(Email)},
        list_to_binary(Password)),
    Status = create_account_status(Res),
    logger:info("create account for ~p (~p): ~p -> status ~p", [Username, Email, Res, Status]),
    game_protocol:send_simple_response(Transport, Socket, ?CREATE_ACCOUNT_RESPONSE, Status),
    case Status of
        ?RESPONSE_SUCCESS ->
            {connected, Data#data{username = UsernameBin}};
        _ ->
            {connected, Data}
    end.

handle_delete_account(Username, Password, Socket, Transport) ->
    Res = account_srv:delete({username, list_to_binary(Username)}, list_to_binary(Password), hard),
    Status = simple_operation_status(Res, {ok, deleted}),
    game_protocol:send_simple_response(Transport, Socket, ?DELETE_ACCOUNT_RESPONSE, Status).

handle_login(Username, Password, Data, Socket, Transport) ->
    UsernameBin = list_to_binary(Username),
    Res = account_srv:validate({username, UsernameBin}, list_to_binary(Password)),
    Status = login_status(Res),
    logger:info("login for ~p: ~p -> status ~p", [Username, Res, Status]),
    game_protocol:send_simple_response(Transport, Socket, ?ACCOUNT_LOGIN_RESPONSE, Status),
    case Res of
        {ok, {validated, AccountUuid}} ->
            logger:info("socket_acceptor: login ok for ~p, awaiting character selection", [Username]),
            send_character_list(Transport, Socket, AccountUuid),
            {connected, Data#data{
                account_uuid = AccountUuid,
                username = UsernameBin,
                character = undefined
            }};
        _ ->
            {connected, Data}
    end.

handle_create_character(CallSign, FirstName, LastName, Faction, Data, Socket, Transport) ->
    case Data#data.account_uuid of
        undefined ->
            game_protocol:send_simple_response(
                Transport, Socket, ?CREATE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_NOT_AUTHENTICATED),
            {connected, Data};
        AccountUuid ->
            FactionBin = list_to_binary(Faction),
            case faction_srv:get_faction(FactionBin) of
                {ok, _} ->
                    Res = account_srv:create_character(
                        AccountUuid,
                        list_to_binary(CallSign),
                        list_to_binary(FirstName),
                        list_to_binary(LastName),
                        FactionBin),
                    case Res of
                        {atomic, {ok, Character}} ->
                            game_protocol:send_simple_response(
                                Transport, Socket, ?CREATE_CHARACTER_RESPONSE, ?RESPONSE_SUCCESS),
                            logger:info(
                                "socket_acceptor: created character ~s (faction ~s), entering playing",
                                [CallSign, Faction]),
                            {playing, Data#data{character = Character}};
                        {atomic, {error, call_sign_taken}} ->
                            game_protocol:send_simple_response(
                                Transport, Socket, ?CREATE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_CALL_SIGN_TAKEN),
                            {connected, Data};
                        _ ->
                            game_protocol:send_simple_response(
                                Transport, Socket, ?CREATE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_GENERIC),
                            {connected, Data}
                    end;
                {error, faction_not_found} ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?CREATE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_FACTION_NOT_FOUND),
                    {connected, Data}
            end
    end.

handle_select_character(CharacterUuid, Data, Socket, Transport) ->
    case Data#data.account_uuid of
        undefined ->
            game_protocol:send_simple_response(
                Transport, Socket, ?SELECT_CHARACTER_RESPONSE, ?RESPONSE_ERROR_NOT_AUTHENTICATED),
            {connected, Data};
        AccountUuid ->
            case account_srv:get_character(CharacterUuid) of
                {ok, Character = #account_character{account_uid = AccountUuid}} ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?SELECT_CHARACTER_RESPONSE, ?RESPONSE_SUCCESS),
                    logger:info("socket_acceptor: selected character ~p, entering playing", [CharacterUuid]),
                    {playing, Data#data{character = Character}};
                {ok, #account_character{}} ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?SELECT_CHARACTER_RESPONSE, ?RESPONSE_ERROR_CHARACTER_NOT_FOUND),
                    {connected, Data};
                not_found ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?SELECT_CHARACTER_RESPONSE, ?RESPONSE_ERROR_CHARACTER_NOT_FOUND),
                    {connected, Data};
                _ ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?SELECT_CHARACTER_RESPONSE, ?RESPONSE_ERROR_GENERIC),
                    {connected, Data}
            end
    end.

handle_delete_character(CharacterUuid, Data, Socket, Transport) ->
    case Data#data.account_uuid of
        undefined ->
            game_protocol:send_simple_response(
                Transport, Socket, ?DELETE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_NOT_AUTHENTICATED),
            {connected, Data};
        AccountUuid ->
            case account_srv:delete_character(AccountUuid, CharacterUuid) of
                ok ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?DELETE_CHARACTER_RESPONSE, ?RESPONSE_SUCCESS),
                    send_character_list(Transport, Socket, AccountUuid),
                    {connected, Data};
                {error, not_found} ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?DELETE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_CHARACTER_NOT_FOUND),
                    {connected, Data};
                {error, not_owner} ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?DELETE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_CHARACTER_NOT_FOUND),
                    {connected, Data};
                _ ->
                    game_protocol:send_simple_response(
                        Transport, Socket, ?DELETE_CHARACTER_RESPONSE, ?RESPONSE_ERROR_GENERIC),
                    {connected, Data}
            end
    end.

handle_get_factions_request(Data, Socket, Transport) ->
    {ok, Factions} = faction_srv:get_factions(),
    Payload = encode_factions_response(Factions),
    game_protocol:send_response(Transport, Socket, Payload),
    {connected, Data}.

encode_factions_response(Factions) ->
    FactionData = iolist_to_binary([encode_faction_item(F) || F <- Factions]),
    <<
        ?GET_FACTIONS_RESPONSE:8,
        (game_protocol:encode_u8(?RESPONSE_SUCCESS))/binary,
        (game_protocol:encode_u8(length(Factions)))/binary,
        FactionData/binary
    >>.

encode_faction_item(#faction{name = Name, display_name = DisplayName}) ->
    [
        game_protocol:encode_string(Name),
        game_protocol:encode_string(DisplayName)
    ].

send_character_list(Transport, Socket, AccountUuid) ->
    case account_srv:list_characters(AccountUuid) of
        {ok, Characters} ->
            Payload = encode_character_list_response(Characters),
            game_protocol:send_response(Transport, Socket, Payload);
        _ ->
            Payload = encode_character_list_response([]),
            game_protocol:send_response(Transport, Socket, Payload)
    end.

encode_character_list_response(Characters) ->
    CharacterData = iolist_to_binary([encode_character_item(C) || C <- Characters]),
    <<
        ?CHARACTER_LIST_RESPONSE:8,
        (game_protocol:encode_u8(?RESPONSE_SUCCESS))/binary,
        (game_protocol:encode_u8(length(Characters)))/binary,
        CharacterData/binary
    >>.

encode_character_item(#account_character{
    uuid = Uuid,
    call_sign = CallSign,
    first_name = FirstName,
    last_name = LastName,
    faction = Faction
}) ->
    [
        game_protocol:encode_uuid(Uuid),
        game_protocol:encode_string(CallSign),
        game_protocol:encode_string(FirstName),
        game_protocol:encode_string(LastName),
        game_protocol:encode_string(character_faction(Faction))
    ].

character_faction(undefined) ->
    <<>>;
character_faction(Faction) ->
    Faction.

create_account_status({ok, created}) ->
    ?RESPONSE_SUCCESS;
create_account_status({error, username_taken}) ->
    ?RESPONSE_ERROR_USERNAME_TAKEN;
create_account_status({error, email_taken}) ->
    ?RESPONSE_ERROR_EMAIL_TAKEN;
create_account_status({error, password_too_weak}) ->
    ?RESPONSE_ERROR_PASSWORD_TOO_WEAK;
create_account_status(_) ->
    ?RESPONSE_ERROR_GENERIC.

login_status({ok, {validated, _AccountUuid}}) ->
    ?RESPONSE_SUCCESS;
login_status(_) ->
    ?RESPONSE_ERROR_GENERIC.

simple_operation_status(Result, ExpectedResult) ->
    case Result of
        ExpectedResult -> ?RESPONSE_SUCCESS;
        _ -> ?RESPONSE_ERROR_GENERIC
    end.