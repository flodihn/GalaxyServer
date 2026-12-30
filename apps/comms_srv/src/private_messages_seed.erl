-module(private_messages_seed).

-compile([{encoding, utf8}]).

-include("account.hrl").

-export([run/0, run_for/1]).

run() ->
    application:ensure_all_started(account_srv),
    application:ensure_all_started(comms_srv),
    run_for(<<"demo">>),
    run_for(<<"test">>).

run_for(Username) when is_binary(Username) ->
    application:ensure_all_started(account_srv),
    application:ensure_all_started(comms_srv),
    case account_srv:lookup({username, Username}) of
        {ok, _, AccountUid} ->
            seed_for_account(AccountUid, Username);
        not_found ->
            io:format("account ~s not found; skipping private message seed~n", [Username])
    end;
run_for(Username) when is_list(Username) ->
    run_for(list_to_binary(Username)).

seed_for_account(AccountUid, Username) ->
    case ensure_demo_character(AccountUid, Username) of
        {ok, Character} ->
            case comms_srv:get_messages_for_character(Character#account_character.uuid) of
                {atomic, []} ->
                    seed_messages(Character);
                {atomic, Existing} ->
                    io:format(
                        "inbox for ~s already has ~p message(s); skipping seed~n",
                        [Username, length(Existing)]
                    );
                Other ->
                    io:format("get_messages_for_character failed for ~s: ~p~n", [Username, Other])
            end;
        {error, Reason} ->
            io:format("failed to ensure character for ~s: ~p~n", [Username, Reason])
    end.

ensure_demo_character(AccountUid, Username) ->
    CallSign = <<"DEMO-", Username/binary>>,
    case account_srv:list_characters(AccountUid) of
        {ok, Characters} ->
            case find_call_sign(Characters, CallSign) of
                {ok, Character} ->
                    {ok, Character};
                not_found ->
                    account_srv:create_character(
                        AccountUid, CallSign, <<"Demo">>, <<"Pilot">>, <<"neutral">>)
            end;
        {error, Reason} ->
            {error, Reason}
    end.

find_call_sign([], _CallSign) ->
    not_found;
find_call_sign([#account_character{call_sign = CallSign} = Character | _], CallSign) ->
    {ok, Character};
find_call_sign([_ | Rest], CallSign) ->
    find_call_sign(Rest, CallSign).

seed_messages(#account_character{uuid = CharUid, call_sign = CallSign}) ->
    Now = erlang:system_time(seconds),
    lists:foreach(
        fun({FromSign, Subject, Body, AgeSeconds}) ->
            case account_srv:get_character(CharUid) of
                {ok, ToChar} ->
                    send_demo_message(FromSign, ToChar, Subject, Body, Now - AgeSeconds);
                _ ->
                    ok
            end
        end,
        demo_messages(CallSign)
    ).

send_demo_message(FromSign, #account_character{uuid = ToUid, call_sign = ToSign}, Subject, Body, Ts) ->
    FromUid = account_util:generate_uuid(),
    case private_message_store:put_message(
        ToUid, FromUid, ToSign, FromSign, Subject, Body, Ts) of
        {atomic, {ok, Id}} ->
            io:format("added message ~p for ~s: ~s~n", [Id, FromSign, Subject]);
        Other ->
            io:format("failed to add message ~s: ~p~n", [Subject, Other])
    end.

demo_messages(_CallSign) ->
    [
        {<<"Fleet Command">>,
         <<"Squadron Assignment">>,
         <<"You are ordered to report to Hangar Bay 7 at 0600 ship time. "
           "Bring full flight kit and updated clearance codes.">>,
         7200},

        {<<"Lt. Venn">>,
         <<"Re: Training Rotation">>,
         <<"Good work in the last sim block. I've flagged you for the next "
           "interceptor rotation if Command approves. Stay sharp.">>,
         3600},

        {<<"Imperial Intelligence">>,
         <<"Security Reminder">>,
         <<"Do not discuss fleet movements on open channels. All private "
           "traffic is logged and subject to review per Naval Directive 44-C.">>,
         1800}
    ].