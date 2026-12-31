-module(account_mnesia).

-define(ACCOUNTS_TABLE, accounts).

-include("account.hrl").
-include_lib("stdlib/include/qlc.hrl").

-export([
    init/0,
    init_tables/0,
    stop/1,
    ping/0,
    create/2,
    exists/2,
    lookup/2,
    delete/3,
    validate/3
    ]).

init_tables() ->
    mnesia:start(),
    case lists:member(?ACCOUNTS_TABLE, mnesia:system_info(tables)) of
        true ->
            {ok, already_exists};
        false ->
            change_to_disc_schema(),
            ok = mnesia:create_table(?ACCOUNTS_TABLE, [
                {record_name, account},
                {attributes, record_info(fields, account)},
                {disc_copies, [node()]},
                {index, [email_hash]}
        ])
    end.

change_to_disc_schema() ->
    mnesia:change_config(extra_db_nodes, [node()]),
    mnesia:change_table_copy_type(schema, node(), disc_copies).

init() ->
    init_tables(),
    mnesia:start(),
    {ok, []}.

stop(_State) ->
    mnesia:stop().

create(Account, _State) ->
    F = fun() ->
        mnesia:write(?ACCOUNTS_TABLE, Account, write)
    end,
    case mnesia:transaction(F) of
        {atomic, ok} ->
            {ok, created};
        {error, Reason} ->
            {error, Reason}
    end.

exists({email, EmailHash}, _State) ->
    case index_read(?ACCOUNTS_TABLE, EmailHash, #account.email_hash) of 
        {atomic, []} ->
            false;
        {atomic, _Record} ->
            true;
        Result ->
            {error, Result}
    end;

exists({uid, Uid}, State) ->
    case read({?ACCOUNTS_TABLE, Uid}) of 
        {atomic, []} ->
            false;
        {atomic, _Record} ->
            true;
        Result ->
            {error, Result, State}
    end.

lookup({email, EmailHash}, _State) ->
    case index_read(?ACCOUNTS_TABLE, EmailHash, #account.email_hash) of 
        {atomic, []} ->
            not_found;
        {atomic, Record} ->
            {ok, Record};
        Result ->
            {error, Result}
    end;

lookup({uid, Uid}, _State) ->
    case read({?ACCOUNTS_TABLE, Uid}) of 
        {atomic, []} ->
            not_found;
        {atomic, Record} ->
            {ok, Record};
        Error ->
            {error, Error}
    end.


delete(Uid, Pass, _State) ->
    case read({?ACCOUNTS_TABLE, Uid}) of 
        {atomic, []} ->
            {error, wrong_username_or_password};
        {atomic, [{account, Uid, _Email, Pass, _Characters}]} ->
            delete({account, Uid});
        {aborted, {node_not_running, _Node}} ->
            {error, node_not_running}
    end.

validate(Name, Pass, State) ->
    case read({?ACCOUNTS_TABLE, Name}) of 
        {atomic, [{account, Name, _Email, Pass, _Characters}]} ->
             {ok, match, State};
        {atomic, _Error} ->
            {ok, wrong_username_or_password, State};
        {aborted, {node_not_running, _Node}} ->
            {error, node_not_running, State}
    end.

read(Q) ->
    F = fun() ->
        mnesia:read(Q)
    end,
    mnesia:transaction(F).


index_read(Tab, Key, Attr) ->
    F = fun() ->
        mnesia:index_read(Tab, Key, Attr)
    end,
    mnesia:transaction(F).

delete(Q) ->
    F = fun() ->
        mnesia:delete(Q)
    end,
    mnesia:transaction(F).

ping() ->
    alive.