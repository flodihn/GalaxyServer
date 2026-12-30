-record(news, {
    id,
    title,
    content,
    timestamp
}).

-record(recent_news, {
    id,
    news_ids = []
}).

-record(private_message, {
    id,
    to_char_uid,
    from_char_uid,
    to_call_sign,
    from_call_sign,
    subject,
    body,
    received_timestamp,
    read = 0
}).

-record(forum_topic, {
    id,
    title,
    description
}).

-record(forum_post, {
    id,
    topic_id,
    parent_post_id = 0,
    author_char_uid,
    author_call_sign,
    title,
    content,
    created_timestamp
}).

-record(forum_tables, {
    topic :: atom(),
    post :: atom()
}).