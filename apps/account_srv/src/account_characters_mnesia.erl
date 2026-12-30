-module(account_characters_mnesia).

-include("account.hrl").

-export([
    init/0,
    list_characters/1,
    create_character/5,
    delete_character/2,
    get_character/1,
    get_character_by_call_sign/1
]).

-define(CHARACTER_INDEXES, [account_uid, call_sign]).

init() ->
    ensure_characters_table(),
    ok.

ensure_characters_table() ->
    change_to_disc_schema(),
    ExpectedAttributes = record_info(fields, account_character),
    case lists:member(account_characters, mnesia:system_info(tables)) of
        false ->
            {atomic, ok} = mnesia:create_table(account_characters, [
                {record_name, account_character},
                {disc_copies, [node()]},
                {attributes, ExpectedAttributes}
            ]);
        true ->
            CurrentAttributes = mnesia:table_info(account_characters, attributes),
            ensure_character_attributes(CurrentAttributes, ExpectedAttributes)
    end,
    ensure_character_indexes().

ensure_character_attributes(Attrs, Attrs) ->
    ok;
ensure_character_attributes(_Current, Expected) ->
    {atomic, ok} = mnesia:transform_table(
        account_characters,
        fun upgrade_character_record/1,
        {record_name, account_character, Expected}),
    ok.

upgrade_character_record(#account_character{
    uuid = Uuid,
    account_uid = AccountUid,
    call_sign = CallSign,
    first_name = FirstName,
    last_name = LastName
}) ->
    #account_character{
        uuid = Uuid,
        account_uid = AccountUid,
        call_sign = CallSign,
        first_name = FirstName,
        last_name = LastName,
        faction = undefined
    };
upgrade_character_record(Character) ->
    Character.

ensure_character_indexes() ->
    lists:foreach(
        fun(Index) ->
            case lists:member(Index, mnesia:table_info(account_characters, index)) of
                true -> ok;
                false -> mnesia:add_table_index(account_characters, Index)
            end
        end,
        ?CHARACTER_INDEXES
    ),
    ok.

change_to_disc_schema() ->
    mnesia:change_config(extra_db_nodes, [node()]),
    mnesia:change_table_copy_type(schema, node(), disc_copies).

list_characters(AccountUid) ->
    T = fun() ->
        mnesia:match_object(
            account_characters,
            #account_character{account_uid = AccountUid, _ = '_'},
            read)
    end,
    case mnesia:transaction(T) of
        {atomic, Characters} -> {ok, Characters};
        {aborted, Reason} -> {error, Reason}
    end.

create_character(AccountUid, CallSign, FirstName, LastName, Faction) ->
    T = fun() ->
        case mnesia:match_object(
            account_characters,
            #account_character{call_sign = CallSign, _ = '_'},
            write) of
            [_Existing | _] ->
                {error, call_sign_taken};
            [] ->
                Character = #account_character{
                    uuid = account_util:generate_uuid(),
                    account_uid = AccountUid,
                    call_sign = CallSign,
                    first_name = FirstName,
                    last_name = LastName,
                    faction = Faction
                },
                mnesia:write(account_characters, Character, write),
                {ok, Character}
        end
    end,
    mnesia:transaction(T).

delete_character(AccountUid, CharacterUuid) ->
    T = fun() ->
        case mnesia:read(account_characters, CharacterUuid, write) of
            [#account_character{account_uid = AccountUid}] ->
                mnesia:delete({account_characters, CharacterUuid}),
                ok;
            [#account_character{}] ->
                {error, not_owner};
            [] ->
                {error, not_found}
        end
    end,
    case mnesia:transaction(T) of
        {atomic, ok} -> ok;
        {atomic, {error, Reason}} -> {error, Reason};
        {aborted, Reason} -> {error, Reason}
    end.

get_character(CharacterUuid) ->
    T = fun() ->
        mnesia:read(account_characters, CharacterUuid, read)
    end,
    case mnesia:transaction(T) of
        {atomic, [Character]} -> {ok, Character};
        {atomic, []} -> not_found;
        {aborted, Reason} -> {error, Reason}
    end.

get_character_by_call_sign(CallSign) when is_binary(CallSign) ->
    T = fun() ->
        case mnesia:match_object(
            account_characters,
            #account_character{call_sign = CallSign, _ = '_'},
            read) of
            [Character] ->
                {ok, Character};
            [] ->
                {error, not_found};
            Characters ->
                {ok, hd(Characters)}
        end
    end,
    case mnesia:transaction(T) of
        {atomic, Result} -> Result;
        {aborted, Reason} -> {error, Reason}
    end;
get_character_by_call_sign(CallSign) when is_list(CallSign) ->
    get_character_by_call_sign(list_to_binary(CallSign)).