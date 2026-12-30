-module(sws_srv_logger).

-export([configure/0, info/2, filter_supervisor/2]).

%% Drop routine supervisor progress (e.g. "started"); keep warnings/errors/crashes.
%% Must never throw: a failing primary filter is removed by the logger.
filter_supervisor(Event, Extra) ->
    try filter_supervisor_safe(Event, Extra) of
        stop -> stop;
        _ -> log
    catch
        _:_ -> log
    end.

filter_supervisor_safe(#{level := Level} = Event, _Extra) ->
    case is_notice_or_lower(Level) andalso is_supervisor_started_progress(Event) of
        true -> stop;
        false -> log
    end;
filter_supervisor_safe(_Event, _Extra) ->
    log.

is_notice_or_lower(Level) when is_integer(Level) ->
    Level =< 3;
is_notice_or_lower(Level) ->
    Level =:= debug orelse Level =:= info orelse Level =:= notice.

is_supervisor_started_progress(#{msg := {report, Report}} = Event) ->
    case format_report(Event, Report) of
        {ok, Bin} ->
            has_supervisor_started_text(Bin);
        error ->
            is_supervisor_started_report(Report)
    end;
is_supervisor_started_progress(#{msg := {string, Msg}}) ->
    case safe_to_binary(Msg) of
        {ok, Bin} -> has_supervisor_started_text(Bin);
        error -> false
    end;
is_supervisor_started_progress(_) ->
    false.

format_report(#{meta := #{report_cb := Fun}}, Report) when is_function(Fun, 1) ->
    safe_to_binary(Fun(Report));
format_report(#{meta := #{report_cb := {Mod, Fun}}}, Report)
  when is_atom(Mod), is_atom(Fun) ->
    safe_to_binary(apply(Mod, Fun, [Report]));
format_report(#{meta := #{report_cb := {Mod, Fun, Extra}}}, Report)
  when is_atom(Mod), is_atom(Fun), is_list(Extra) ->
    safe_to_binary(apply(Mod, Fun, [Report | Extra]));
format_report(_, _) ->
    error.

has_supervisor_started_text(Bin) when is_binary(Bin) ->
    binary:match(Bin, <<"supervisor">>) /= nomatch andalso
        binary:match(Bin, <<"started">>) /= nomatch andalso
        binary:match(Bin, <<"child_terminated">>) =:= nomatch andalso
        binary:match(Bin, <<"errorContext">>) =:= nomatch;
has_supervisor_started_text(_) ->
    false.

is_supervisor_started_report(#{label := {supervisor, _}, report := Report}) ->
    report_has_started(Report);
is_supervisor_started_report(Report) when is_list(Report) ->
    proplists:get_value(supervisor, Report) /= undefined andalso
        proplists:get_value(started, Report) /= undefined;
is_supervisor_started_report(_) ->
    false.

report_has_started(Report) when is_list(Report) ->
    lists:any(
      fun
          ({started, _}) -> true;
          ({progress, _}) -> true;
          (_) -> false
      end,
      Report);
report_has_started(_) ->
    false.

safe_to_binary(IOList) ->
    try {ok, iolist_to_binary(IOList)} catch _:_ -> error end.

%% Ensure info-level logs appear on the Erlang shell console via logger_std_h.
configure() ->
    ok = logger:set_primary_config(level, info),
    ok = ensure_primary_filter(),
    HandlerConfig = #{
        level => info,
        filter_default => log,
        config => #{
            type => standard_io,
            burst_limit_enable => false
        },
        formatter => {logger_formatter, #{
            single_line => true,
            template => [time, " [", level, "] ", msg, "\n"]
        }}
    },
    _ = logger:remove_handler(default),
    case logger:add_handler(sws_console, logger_std_h, HandlerConfig) of
        ok ->
            ok;
        {error, {already_exist, _}} ->
            logger:update_handler_config(sws_console, HandlerConfig);
        {error, Reason} ->
            io:format(user, "sws_srv: failed to configure console logger: ~p~n",
                      [Reason])
    end.

ensure_primary_filter() ->
    Filter = {fun ?MODULE:filter_supervisor/2, none},
    case logger:add_primary_filter(supervisor_quiet, Filter) of
        ok ->
            ok;
        {error, {already_exist, _}} ->
            logger:remove_primary_filter(supervisor_quiet),
            logger:add_primary_filter(supervisor_quiet, Filter)
    end.

info(Format, Args) ->
    logger:info(Format, Args).