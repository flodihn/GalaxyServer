-module(forum_store).

-include("comms_srv_defs.hrl").
-include("faction_defs.hrl").

-export([init/0]).

-export([
    add_topic/3,
    list_topics/1,
    create_post/6,
    delete_post/3,
    reply_to_post/5,
    list_posts/3,
    list_replies/2
]).

-define(POSTS_PAGE_SIZE, 30).
-define(TOP_LEVEL_POST, 0).

init() ->
    {ok, Factions} = faction_srv:get_factions(),
    ForumTables = maps:from_list(
        [{Name, ensure_faction_tables(Name)} || #faction{name = Name} <- Factions]),
    {ok, ForumTables}.

add_topic(#forum_tables{topic = TopicTable}, Title, Description)
    when is_binary(Title), is_binary(Description) ->
    TopicId = erlang:unique_integer([positive]),
    Topic = #forum_topic{id = TopicId, title = Title, description = Description},
    T = fun() ->
        mnesia:write(TopicTable, Topic, write),
        {ok, TopicId}
    end,
    mnesia:transaction(T).

list_topics(#forum_tables{topic = TopicTable}) ->
    T = fun() ->
        Topics = mnesia:match_object(
            TopicTable,
            #forum_topic{id = '_', title = '_', description = '_'},
            read),
        lists:sort(
            fun(#forum_topic{id = A}, #forum_topic{id = B}) ->
                A =< B
            end,
            Topics)
    end,
    mnesia:transaction(T).

create_post(
    #forum_tables{topic = TopicTable, post = PostTable},
    AuthorCharUid, AuthorCallSign, TopicId, Title, Content
) when is_binary(AuthorCharUid), is_binary(AuthorCallSign),
     is_integer(TopicId), is_binary(Title), is_binary(Content) ->
    T = fun() ->
        case mnesia:read(TopicTable, TopicId) of
            [_Topic] ->
                PostId = erlang:unique_integer([positive]),
                Post = #forum_post{
                    id = PostId,
                    topic_id = TopicId,
                    parent_post_id = ?TOP_LEVEL_POST,
                    author_char_uid = AuthorCharUid,
                    author_call_sign = AuthorCallSign,
                    title = Title,
                    content = Content,
                    created_timestamp = erlang:system_time(seconds)
                },
                mnesia:write(PostTable, Post, write),
                {ok, PostId};
            [] ->
                {error, topic_not_found}
        end
    end,
    mnesia:transaction(T).

delete_post(#forum_tables{post = PostTable}, OwnerCharUid, PostId)
    when is_binary(OwnerCharUid), is_integer(PostId) ->
    T = fun() ->
        case mnesia:read(PostTable, PostId) of
            [Post] when Post#forum_post.author_char_uid =:= OwnerCharUid ->
                case Post#forum_post.parent_post_id of
                    ?TOP_LEVEL_POST ->
                        delete_replies(PostTable, PostId),
                        mnesia:delete({PostTable, PostId}),
                        ok;
                    _ ->
                        mnesia:delete({PostTable, PostId}),
                        ok
                end;
            [_Post] ->
                {error, not_owner};
            [] ->
                {error, not_found}
        end
    end,
    mnesia:transaction(T).

reply_to_post(
    #forum_tables{post = PostTable},
    AuthorCharUid, AuthorCallSign, ParentPostId, Content
) when is_binary(AuthorCharUid), is_binary(AuthorCallSign),
     is_integer(ParentPostId), is_binary(Content) ->
    T = fun() ->
        case mnesia:read(PostTable, ParentPostId) of
            [Parent] when Parent#forum_post.parent_post_id =:= ?TOP_LEVEL_POST ->
                ReplyId = erlang:unique_integer([positive]),
                Reply = #forum_post{
                    id = ReplyId,
                    topic_id = Parent#forum_post.topic_id,
                    parent_post_id = ParentPostId,
                    author_char_uid = AuthorCharUid,
                    author_call_sign = AuthorCallSign,
                    title = <<>>,
                    content = Content,
                    created_timestamp = erlang:system_time(seconds)
                },
                mnesia:write(PostTable, Reply, write),
                {ok, ReplyId};
            [_Parent] ->
                {error, invalid_parent};
            [] ->
                {error, not_found}
        end
    end,
    mnesia:transaction(T).

list_posts(#forum_tables{topic = TopicTable, post = PostTable}, TopicId, Page)
    when is_integer(TopicId), is_integer(Page), Page >= 1 ->
    T = fun() ->
        case mnesia:read(TopicTable, TopicId) of
            [_Topic] ->
                Matches = mnesia:match_object(
                    PostTable,
                    #forum_post{
                        topic_id = TopicId,
                        parent_post_id = ?TOP_LEVEL_POST,
                        _ = '_'
                    },
                    read),
                Sorted = lists:sort(
                    fun(#forum_post{created_timestamp = A},
                       #forum_post{created_timestamp = B}) ->
                        A >= B
                    end,
                    Matches),
                Total = length(Sorted),
                TotalPages = total_pages(Total),
                Offset = (Page - 1) * ?POSTS_PAGE_SIZE,
                PagePosts = lists:sublist(Sorted, Offset + 1, ?POSTS_PAGE_SIZE),
                {ok, Page, TotalPages, PagePosts};
            [] ->
                {error, topic_not_found}
        end
    end,
    mnesia:transaction(T).

list_replies(#forum_tables{post = PostTable}, PostId) when is_integer(PostId) ->
    T = fun() ->
        case mnesia:read(PostTable, PostId) of
            [Post] when Post#forum_post.parent_post_id =:= ?TOP_LEVEL_POST ->
                Matches = mnesia:match_object(
                    PostTable,
                    #forum_post{parent_post_id = PostId, _ = '_'},
                    read),
                Sorted = lists:sort(
                    fun(#forum_post{created_timestamp = A},
                       #forum_post{created_timestamp = B}) ->
                        A =< B
                    end,
                    Matches),
                {ok, Sorted};
            [_Post] ->
                {error, invalid_parent};
            [] ->
                {error, not_found}
        end
    end,
    mnesia:transaction(T).

total_pages(0) ->
    0;
total_pages(Total) ->
    (Total + ?POSTS_PAGE_SIZE - 1) div ?POSTS_PAGE_SIZE.

delete_replies(PostTable, PostId) ->
    Replies = mnesia:match_object(
        PostTable,
        #forum_post{parent_post_id = PostId, _ = '_'},
        read),
    lists:foreach(
        fun(#forum_post{id = ReplyId}) ->
            mnesia:delete({PostTable, ReplyId})
        end,
        Replies).

ensure_faction_tables(Faction) ->
    TopicTable = table_atom("forum_topics_", Faction),
    PostTable = table_atom("forum_posts_", Faction),
    ok = ensure_topic_table(TopicTable),
    ok = ensure_post_table(PostTable),
    #forum_tables{topic = TopicTable, post = PostTable}.

ensure_topic_table(Table) ->
    change_to_disc_schema(),
    case mnesia:create_table(Table, [
        {record_name, forum_topic},
        {disc_copies, [node()]},
        {type, set},
        {attributes, record_info(fields, forum_topic)}
    ]) of
        {atomic, ok} ->
            ok;
        {aborted, {already_exists, Table}} ->
            ok;
        {aborted, {already_exists, Table, _}} ->
            ok;
        {aborted, Reason} ->
            error({create_table_failed, Table, Reason})
    end.

ensure_post_table(Table) ->
    change_to_disc_schema(),
    case mnesia:create_table(Table, [
        {record_name, forum_post},
        {disc_copies, [node()]},
        {type, set},
        {attributes, record_info(fields, forum_post)}
    ]) of
        {atomic, ok} ->
            ensure_post_indexes(Table);
        {aborted, {already_exists, Table}} ->
            ensure_post_indexes(Table);
        {aborted, {already_exists, Table, _}} ->
            ensure_post_indexes(Table);
        {aborted, Reason} ->
            error({create_table_failed, Table, Reason})
    end.

ensure_post_indexes(Table) ->
    ensure_index(Table, topic_id),
    ensure_index(Table, parent_post_id).

ensure_index(Table, Field) ->
    case lists:member(Field, mnesia:table_info(Table, index)) of
        true ->
            ok;
        false ->
            ok = add_table_index_result(mnesia:add_table_index(Table, Field))
    end.

add_table_index_result({atomic, ok}) ->
    ok;
add_table_index_result({aborted, {already_exists, _Table, _Index}}) ->
    ok.

change_to_disc_schema() ->
    mnesia:change_config(extra_db_nodes, [node()]),
    mnesia:change_table_copy_type(schema, node(), disc_copies).

table_atom(Prefix, Faction) ->
    list_to_atom(Prefix ++ binary_to_list(Faction)).