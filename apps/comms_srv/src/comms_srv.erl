-module(comms_srv).

-behaviour(gen_server).

-include("comms_srv_defs.hrl").
-include("account.hrl").

-export([start_link/0]).

-export([
    add_news/2,
    get_recent_news/0,
    remove_news/1,
    send_message/4,
    get_messages_for_character/1,
    mark_message_read/2,
    delete_message/2,
    add_forum_topic/3,
    list_forum_topics/1,
    create_forum_post/6,
    delete_forum_post/3,
    reply_to_forum_post/5,
    list_forum_posts/3,
    list_forum_replies/2
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2,
         terminate/2, code_change/3]).

-define(DB_NEWS_TABLE, comms_news).
-define(DB_RECENT_TABLE, comms_recent).

-record(state, {forum_tables :: #{binary() => #forum_tables{}}}).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

add_news(Title, Content) when is_binary(Title), is_binary(Content) ->
    gen_server:call(?MODULE, {add_news, Title, Content}).

get_recent_news() ->
    gen_server:call(?MODULE, get_recent_news).

remove_news(Id) when is_integer(Id) ->
    gen_server:call(?MODULE, {remove_news, Id});

remove_news(all) ->
    gen_server:call(?MODULE, {remove_news, all}).

send_message(FromCharUid, ToCharUid, Subject, Body)
    when is_binary(FromCharUid), is_binary(ToCharUid),
         is_binary(Subject), is_binary(Body) ->
    gen_server:call(?MODULE, {send_message, FromCharUid, ToCharUid, Subject, Body}).

get_messages_for_character(CharUid) when is_binary(CharUid) ->
    gen_server:call(?MODULE, {get_messages_for_character, CharUid}).

mark_message_read(CharUid, MessageId)
    when is_binary(CharUid), is_integer(MessageId) ->
    gen_server:call(?MODULE, {mark_message_read, CharUid, MessageId}).

delete_message(CharUid, MessageId)
    when is_binary(CharUid), is_integer(MessageId) ->
    gen_server:call(?MODULE, {delete_message, CharUid, MessageId}).

add_forum_topic(Faction, Title, Description)
    when is_binary(Faction), is_binary(Title), is_binary(Description) ->
    gen_server:call(?MODULE, {add_forum_topic, Faction, Title, Description}).

list_forum_topics(Faction) when is_binary(Faction) ->
    gen_server:call(?MODULE, {list_forum_topics, Faction}).

create_forum_post(Faction, CharUid, CallSign, TopicId, Title, Content)
    when is_binary(Faction), is_binary(CharUid), is_binary(CallSign),
         is_integer(TopicId), is_binary(Title), is_binary(Content) ->
    gen_server:call(?MODULE, {create_forum_post, Faction, CharUid, CallSign,
        TopicId, Title, Content}).

delete_forum_post(Faction, CharUid, PostId)
    when is_binary(Faction), is_binary(CharUid), is_integer(PostId) ->
    gen_server:call(?MODULE, {delete_forum_post, Faction, CharUid, PostId}).

reply_to_forum_post(Faction, CharUid, CallSign, PostId, Content)
    when is_binary(Faction), is_binary(CharUid), is_binary(CallSign),
         is_integer(PostId), is_binary(Content) ->
    gen_server:call(?MODULE, {reply_to_forum_post, Faction, CharUid, CallSign,
        PostId, Content}).

list_forum_posts(Faction, TopicId, Page)
    when is_binary(Faction), is_integer(TopicId), is_integer(Page) ->
    gen_server:call(?MODULE, {list_forum_posts, Faction, TopicId, Page}).

list_forum_replies(Faction, PostId)
    when is_binary(Faction), is_integer(PostId) ->
    gen_server:call(?MODULE, {list_forum_replies, Faction, PostId}).

init([]) ->
    {ok, ForumTables} = init_mnesia(),
    {ok, #state{forum_tables = ForumTables}}.

init_mnesia() ->
    ok = mnesia:start(),
    ok = ensure_news_table(),
    ok = ensure_recent_table(),
    ok = wait_for_tables([?DB_NEWS_TABLE, ?DB_RECENT_TABLE]),
    ok = ensure_recent_record(),
    ok = private_message_store:init(),
    forum_store:init().

ensure_news_table() ->
    ensure_table(
        ?DB_NEWS_TABLE,
        news,
        record_info(fields, news)).

ensure_recent_table() ->
    ensure_table(
        ?DB_RECENT_TABLE,
        recent_news,
        record_info(fields, recent_news)).

ensure_table(Table, RecordName, Attrs) ->
    change_to_disc_schema(),
    ok = create_table_result(
        Table,
        mnesia:create_table(Table, [
            {record_name, RecordName},
            {disc_copies, [node()]},
            {type, set},
            {attributes, Attrs}
        ])).

create_table_result(_Table, {atomic, ok}) ->
    ok;
create_table_result(_Table, {aborted, {already_exists, _Table}}) ->
    ok;
create_table_result(_Table, {aborted, {already_exists, _Table, _}}) ->
    ok.

wait_for_tables(Tables) ->
    ok = mnesia:wait_for_tables(Tables, 30000).

ensure_recent_record() ->
    {atomic, _} = mnesia:transaction(fun() ->
        case mnesia:read(?DB_RECENT_TABLE, last30) of
            [] ->
                mnesia:write(
                    ?DB_RECENT_TABLE,
                    #recent_news{id = last30, news_ids = []},
                    write);
            [_Recent] ->
                ok
        end
    end),
    ok.

read_recent_news() ->
    case mnesia:read(?DB_RECENT_TABLE, last30) of
        [Recent] ->
            Recent;
        [] ->
            #recent_news{id = last30, news_ids = []}
    end.

change_to_disc_schema() ->
    mnesia:change_config(extra_db_nodes, [node()]),
    mnesia:change_table_copy_type(schema, node(), disc_copies).

handle_call({add_news, Title, Content}, _From, State) ->
    Timestamp = erlang:system_time(seconds),
    NewsId = erlang:unique_integer([positive]),
    News = #news{
        id = NewsId,
        title = Title,
        content = Content,
        timestamp = Timestamp
    },
    Result = mnesia:transaction(fun() ->
        mnesia:write(?DB_NEWS_TABLE, News, write),
        Recent = read_recent_news(),
        NewIds = [NewsId | Recent#recent_news.news_ids],
        Trimmed = lists:sublist(NewIds, 30),
        mnesia:write(?DB_RECENT_TABLE, Recent#recent_news{news_ids = Trimmed}, write),
        {ok, NewsId}
    end),
    {reply, Result, State};

handle_call(get_recent_news, _From, State) ->
    Result = mnesia:transaction(fun() ->
        Recent = read_recent_news(),
        NewsList = lists:foldl(fun(Id, Acc) ->
            case mnesia:read(?DB_NEWS_TABLE, Id) of
                [News] -> [News | Acc];
                [] -> Acc
            end
        end, [], Recent#recent_news.news_ids),
        lists:reverse(NewsList)
    end),
    {reply, Result, State};

handle_call({remove_news, Id}, _From, State) when is_integer(Id) ->
    Result = mnesia:transaction(fun() ->
        case mnesia:read(?DB_NEWS_TABLE, Id) of
            [_News] ->
                mnesia:delete({?DB_NEWS_TABLE, Id}),
                Recent = read_recent_news(),
                NewIds = lists:delete(Id, Recent#recent_news.news_ids),
                mnesia:write(
                    ?DB_RECENT_TABLE,
                    Recent#recent_news{news_ids = NewIds},
                    write),
                ok;
            [] ->
                {error, not_found}
        end
    end),
    {reply, Result, State};

handle_call({remove_news, all}, _From, State) ->
    Result = mnesia:transaction(fun() ->
        lists:foreach(
            fun(Key) -> mnesia:delete({?DB_NEWS_TABLE, Key}) end,
            mnesia:all_keys(?DB_NEWS_TABLE)),
        mnesia:write(
            ?DB_RECENT_TABLE,
            #recent_news{id = last30, news_ids = []},
            write),
        ok
    end),
    {reply, Result, State};

handle_call({send_message, FromCharUid, ToCharUid, Subject, Body}, _From, State) ->
    Result = case {account_srv:get_character(FromCharUid),
                   account_srv:get_character(ToCharUid)} of
        {{ok, FromChar}, {ok, ToChar}} ->
            private_message_store:put_message(
                ToCharUid,
                FromCharUid,
                ToChar#account_character.call_sign,
                FromChar#account_character.call_sign,
                Subject,
                Body,
                erlang:system_time(seconds));
        {{ok, _}, not_found} ->
            {error, recipient_not_found};
        {{ok, _}, {error, _}} ->
            {error, recipient_not_found};
        _ ->
            {error, sender_not_found}
    end,
    {reply, Result, State};

handle_call({get_messages_for_character, CharUid}, _From, State) ->
    Result = private_message_store:list_messages(CharUid),
    {reply, Result, State};

handle_call({mark_message_read, CharUid, MessageId}, _From, State) ->
    Result = private_message_store:mark_read(CharUid, MessageId),
    {reply, Result, State};

handle_call({delete_message, CharUid, MessageId}, _From, State) ->
    Result = private_message_store:delete_message(CharUid, MessageId),
    {reply, Result, State};

handle_call({add_forum_topic, Faction, Title, Description}, _From, State) ->
    Tables = forum_tables_for(Faction, State),
    Result = forum_store:add_topic(Tables, Title, Description),
    {reply, Result, State};

handle_call({list_forum_topics, Faction}, _From, State) ->
    Result = forum_store:list_topics(forum_tables_for(Faction, State)),
    {reply, Result, State};

handle_call({create_forum_post, Faction, CharUid, CallSign, TopicId, Title, Content}, _From, State) ->
    Result = forum_store:create_post(
        forum_tables_for(Faction, State),
        CharUid, CallSign, TopicId, Title, Content),
    {reply, Result, State};

handle_call({delete_forum_post, Faction, CharUid, PostId}, _From, State) ->
    Result = forum_store:delete_post(
        forum_tables_for(Faction, State), CharUid, PostId),
    {reply, Result, State};

handle_call({reply_to_forum_post, Faction, CharUid, CallSign, PostId, Content}, _From, State) ->
    Result = forum_store:reply_to_post(
        forum_tables_for(Faction, State),
        CharUid, CallSign, PostId, Content),
    {reply, Result, State};

handle_call({list_forum_posts, Faction, TopicId, Page}, _From, State) ->
    Result = forum_store:list_posts(
        forum_tables_for(Faction, State), TopicId, Page),
    {reply, Result, State};

handle_call({list_forum_replies, Faction, PostId}, _From, State) ->
    Result = forum_store:list_replies(forum_tables_for(Faction, State), PostId),
    {reply, Result, State};

handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

forum_tables_for(Faction, #state{forum_tables = ForumTables}) ->
    #{Faction := Tables} = ForumTables,
    Tables.