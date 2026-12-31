%% @author Cflow
%% @doc @todo Add description to rest_callback.
-module(web_callback).

-include("_build/default/lib/elli/include/elli.hrl").
-behaviour(elli_handler).

-export([handle/2, handle/4, handle_event/3]).

-define(DEFAULT_REQUEST_HEADERS, [
    {<<"Content-Type">>, <<"application/json">>},
	{<<"Access-Control-Allow-Origin">>, <<"*">>},
	{<<"Access-Control-Allow-Methods">>, <<"GET, POST">>}]).

-define(INDEX_HTML, <<"priv/index.html">>).
-define(LOGO_PNG, <<"priv/logo.png">>).

handle(Req, WebCache) ->
    handle(Req#req.method, elli_request:path(Req), Req, WebCache).

handle('GET',[], _Req, WebCache) ->
    {ok, Env} = application:get_env(sws_web, env), 
    case {Env, ets:lookup(WebCache, index)} of 
        {_, [{index, CachedData}]} ->
            {200, [], CachedData};
        {dev, []} ->
            {ok, Data} = file:read_file(?INDEX_HTML),
            {200, [], Data};
        {prod, []} ->
            {ok, Data} = file:read_file(?INDEX_HTML),
            ets:insert(WebCache, {index, Data}),
            {200, [], Data}
    end;

handle('GET',[<<"logo.png">>], _Req, WebCache) ->
    {ok, Env} = application:get_env(sws_web, env), 
    case {Env, ets:lookup(WebCache, index)} of 
        {_, [{index, CachedData}]} ->
            {200, [], CachedData};
        {dev, []} ->
            {ok, Data} = file:read_file(?LOGO_PNG),
            {200, [], Data};
        {prod, []} ->
            {ok, Data} = file:read_file(?LOGO_PNG),
            ets:insert(WebCache, {index, Data}),
            {200, [], Data}
    end;

handle(_, _, _Req, _WebCache) ->
    rest_util:response404().

%% @doc: Handle request events, like request completed, exception
%% thrown, client timeout, etc. Must return 'ok'.
handle_event(_Event, _Data, _Args) ->
    ok.
