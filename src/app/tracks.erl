-module(tracks).

-include_lib("kernel/include/logger.hrl").
-include_lib("redmine_tracker/include/track.hrl").

%% clean functions
-export([
    summary/1,
    format_daily_summary/1,
    format_total_summary_task/1,
    format_total_summary_date/1
]).

%% dirty functions
-export([
    all_sorted_by_timestamp_start/0,
    all_sorted_by_id/0,
    all/0,
    max_tracking/0,
    remove_all/0
]).

-eqwalizer({nowarn_function, all/0}).
-eqwalizer({nowarn_function, all_sorted_by_timestamp_start/0}).
%% eqwalizer doesn't like returning type.
%% it's impossible to prove, that map has correct key => value pairs.
-eqwalizer({nowarn_function, tracks_by_date_by_task/1}).

-type total_summary_task() ::
    #{Task :: unicode:unicode_binary() => Hours :: float()}.

-type total_summary_date() ::
    #{Date :: calendar:date() => Hours :: float()}.

-type daily_summary() ::
    #{
        {calendar:date(), Task :: unicode:unicode_binary()} => Hours :: float()
    }.

-type daily_summary_sorted() ::
    [{{calendar:date(), Task :: unicode:unicode_binary()}, Hours :: float()}].

%%--------------------------------------------------------------------
-spec format_total_summary_task(TotalSummaryTask :: total_summary_task()) ->
    io_lib:chars().
%%--------------------------------------------------------------------
format_total_summary_task(TotalSummaryTask) ->
    total_summary_task_to_table(
        total_summary_task_sorted(TotalSummaryTask)
    ).

%% reverse order
-spec total_summary_task_sorted(X :: total_summary_task()) ->
    [{Task :: unicode:unicode_binary(), Hours :: float()}].
total_summary_task_sorted(X) ->
    lists:sort(
        fun(_A = {_TaskA, HoursA}, _B = {_TaskB, HoursB}) ->
            not (HoursA =< HoursB)
        end,
        maps:to_list(X)
    ).

-spec total_summary_task_to_table(
    X :: [{Task :: unicode:unicode_binary(), Hours :: float()}]
) ->
    io_lib:chars().
total_summary_task_to_table(X) ->
    Body =
        lists:map(
            fun({Task, Hours}) ->
                io_lib:format("|~10s|~10s|", [Task, format_hours(Hours)])
            end,
            X
        ),

    lists:join(
        "\n",
        [
            _Header = io_lib:format("|~10s|~10s|", ["Task", "Hours"]),
            _Sep = [$- || _ <- lists:seq(1, 23)]
            | Body
        ]
    ).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec format_total_summary_date(X :: total_summary_date()) ->
    io_lib:chars().
format_total_summary_date(X) ->
    total_summary_date_to_table(
        total_summary_date_sorted(X)
    ).

-spec total_summary_date_sorted(TotalSummaryDate :: total_summary_date()) ->
    [{Date :: calendar:date(), Hours :: float()}].
total_summary_date_sorted(TotalSummaryDate) ->
    lists:sort(
        fun(_A = {DateA, _HoursA}, _B = {DateB, _HoursB}) ->
            datetime:date_less_or_equal(DateA, DateB)
        end,
        maps:to_list(TotalSummaryDate)
    ).

-spec total_summary_date_to_table(X :: [{Date :: calendar:date(), Hours :: float()}]) ->
    io_lib:chars().
total_summary_date_to_table(X) ->
    Body =
        lists:map(
            fun({Date, Hours}) ->
                io_lib:format(
                    "|~10s|~10s|",
                    [datetime:format_date(Date), format_hours(Hours)]
                )
            end,
            X
        ),

    lists:join(
        "\n",
        [
            _Header = io_lib:format("|~10s|~10s|", ["Date", "Hours"]),
            _Sep = [$- || _ <- lists:seq(1, 23)]
            | Body
        ]
    ).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec format_daily_summary(DailySummary :: daily_summary()) ->
    io_lib:chars().
%%--------------------------------------------------------------------
format_daily_summary(DailySummary) ->
    daily_summary_to_table(
        daily_summary_sorted(DailySummary)
    ).

-spec daily_summary_sorted(daily_summary()) ->
    daily_summary_sorted().
daily_summary_sorted(DailySummary) ->
    lists:sort(
        fun(_A = {{DateA, _TaskA}, _HoursA}, _B = {{DateB, _TaskB}, _HoursB}) ->
            datetime:date_less_or_equal(DateA, DateB)
        end,
        maps:to_list(DailySummary)
    ).

%% all table parameters in 1 function (context)
-spec daily_summary_to_table(daily_summary_sorted()) ->
    io_lib:chars().
daily_summary_to_table(X) ->
    Body =
        lists:map(
            fun({{Date, Task}, Hours}) ->
                io_lib:format(
                    "|~10s|~10s|~10s|",
                    [datetime:format_date(Date), Task, format_hours(Hours)]
                )
            end,
            X
        ),

    lists:join(
        "\n",
        [
            _Header = io_lib:format("|~10s|~10s|~10s|", ["Date", "Task", "Hours"]),
            _Sep = [$- || _ <- lists:seq(1, 34)]
            | Body
        ]
    ).

-spec format_hours(Hours :: float()) ->
    string().
format_hours(Hours) ->
    erlang:float_to_list(Hours, [{decimals, 2}]).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
%% @doc
-spec summary(Tracks :: [track:track()]) ->
    {total_summary_task(), total_summary_date(), daily_summary()}.
%%--------------------------------------------------------------------
summary(Tracks) ->
    X = tracks_by_date_by_task(Tracks),
    X2 = daily_summary(X),
    TotalSummaryTask = total_summary_task(X2),
    TotalSummaryDate = total_summary_date(X2),
    {TotalSummaryTask, TotalSummaryDate, X2}.

-spec tracks_by_date_by_task(Tracks :: [track:track()]) ->
    #{{Date :: calendar:date(), Task :: unicode:unicode_binary()} => [track:track()]}.
tracks_by_date_by_task(Tracks) ->
    lists:foldl(
        fun(Track, Acc) ->
            maps:update_with(
                {_Date = track:date_begin(Track), _Task = track:task(Track)},
                fun(L) -> [Track | L] end,
                [Track],
                Acc
            )
        end,
        #{},
        Tracks
    ).

-spec daily_summary(
    #{
        {Date :: calendar:date(), Task :: unicode:unicode_binary()} => [track:track()]
    }
) ->
    daily_summary().
daily_summary(X) ->
    maps:map(
        fun({_Date, _Task}, Tracks2) ->
            lists:sum([track:hours(Track) || Track <- Tracks2])
        end,
        X
    ).

-spec total_summary_task(DailySummary :: daily_summary()) ->
    total_summary_task().
total_summary_task(DailySummary) ->
    X =
        maps:fold(
            fun({_Date, Task}, V, Acc) ->
                maps:update_with(
                    Task,
                    fun(L) -> [V | L] end,
                    [V],
                    Acc
                )
            end,
            #{},
            DailySummary
        ),
    maps:map(fun(_Task, L) -> lists:sum(L) end, X).

-spec total_summary_date(DailySummary :: daily_summary()) ->
    total_summary_date().
total_summary_date(DailySummary) ->
    X =
        maps:fold(
            fun({Date, _Task}, V, Acc) ->
                maps:update_with(
                    Date,
                    fun(L) -> [V | L] end,
                    [V],
                    Acc
                )
            end,
            #{},
            DailySummary
        ),
    maps:map(fun(_Task, L) -> lists:sum(L) end, X).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
%% TODO переименовать, надо ли внурь track запихать функцию
-spec all_sorted_by_timestamp_start() ->
    [track:track()].
%%--------------------------------------------------------------------
all_sorted_by_timestamp_start() ->
    lists:sort(
        fun(TrackA, TrackB) ->
            track:is_timestamps_positive(
                TrackA,
                TrackB#track.timestamp_begin
            )
        end,
        all()
    ).
%%--------------------------------------------------------------------

all_sorted_by_id() ->
    lists:keysort(#track.id, all()).

%%--------------------------------------------------------------------
-spec all() ->
    [track:track()].
all() ->
    mnesia:match_object(#track{_ = '_'}).
%%--------------------------------------------------------------------

%% TODO может запихать в track? Т.к. жёстко нарушаем инкапсуляцию track
%% TODO может использовать какую-нибудь proplists, key* - функцию?
%% TODO надо по времени сравнивать, а не id
max_tracking() ->
    L = mnesia:match_object(#track{state = tracking, _ = '_'}),
    ?LOG_ERROR("~p", [L]),
    list_max(
        fun(X, Acc) ->
            %% TODO спрятать в track?
            A = X#track.id,
            B = Acc#track.id,
            case {A, B} of
                {A, A} -> eq;
                {B, B} -> eq;
                {A, B} when A > B -> gt;
                _ -> lt
            end
        end,
        L
    ).

remove_all() ->
    [mnesia:delete({track, Track#track.id}) || Track <- all()],
    ok.

list_max(F, []) -> [];
list_max(F, L) -> list_max_(F, L, erlang:hd(L)).

list_max_(F, [], Acc) ->
    Acc;
list_max_(F, [H | T], Acc) ->
    case F(H, Acc) of
        gt -> list_max_(F, T, H);
        eq -> list_max_(F, T, H);
        lt -> list_max_(F, T, Acc)
    end.

%%%===================================================================
%%% Tests
%%%===================================================================

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

summary_test_() ->
    [
        {"simple data test", fun simple_data_test/0},
        {"simple table format test", fun simple_table_format_test/0}
    ].

simple_data_test() ->
    ?assertEqual(
        {
            #{~"228" => 1.0, ~"322" => 0.5},
            #{{2026, 07, 19} => 1.5},
            #{
                {{2026, 07, 19}, ~"228"} => 1.0,
                {{2026, 07, 19}, ~"322"} => 0.5
            }
        },
        tracks:summary(
            [
                track(#{
                    id => 1,
                    task => ~"228",
                    timestamp_begin => {{2026, 07, 19}, {10, 00, 00}},
                    timestamp_end => {{2026, 07, 19}, {10, 30, 00}}
                }),
                track(#{
                    id => 2,
                    task => ~"228",
                    timestamp_begin => {{2026, 07, 19}, {11, 00, 00}},
                    timestamp_end => {{2026, 07, 19}, {11, 30, 00}}
                }),
                track(#{
                    id => 3,
                    task => ~"322",
                    timestamp_begin => {{2026, 07, 19}, {18, 00, 00}},
                    timestamp_end => {{2026, 07, 19}, {18, 30, 00}}
                })
            ]
        )
    ).

simple_table_format_test() ->
    L =
        [
            track(#{
                id => 1,
                task => ~"228",
                timestamp_begin => {{2026, 07, 19}, {10, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {10, 30, 00}}
            }),
            track(#{
                id => 2,
                task => ~"228",
                timestamp_begin => {{2026, 07, 19}, {11, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {11, 30, 00}}
            }),
            track(#{
                id => 2,
                task => ~"228",
                timestamp_begin => {{2026, 07, 20}, {11, 00, 00}},
                timestamp_end => {{2026, 07, 20}, {11, 30, 00}}
            }),
            track(#{
                id => 3,
                task => ~"322",
                timestamp_begin => {{2026, 07, 20}, {18, 00, 00}},
                timestamp_end => {{2026, 07, 20}, {18, 30, 00}}
            })
        ],
    {TotalSummaryTask, TotalSummaryDate, DailySummary} = tracks:summary(L),
    ?assertEqual(
        ~"""
        |      Date|      Task|     Hours|
        ----------------------------------
        |2026-07-19|       228|      1.00|
        |2026-07-20|       228|      0.50|
        |2026-07-20|       322|      0.50|
        """,
        unicode:characters_to_binary(format_daily_summary(DailySummary))
    ),
    ?assertEqual(
        ~"""
        |      Date|     Hours|
        -----------------------
        |2026-07-19|      1.00|
        |2026-07-20|      1.00|
        """,
        unicode:characters_to_binary(format_total_summary_date(TotalSummaryDate))
    ),
    ?assertEqual(
        ~"""
        |      Task|     Hours|
        -----------------------
        |       228|      1.50|
        |       322|      0.50|
        """,
        unicode:characters_to_binary(format_total_summary_task(TotalSummaryTask))
    ),
    ok.

track(Args = #{}) ->
    track:from_map(
        maps:merge(
            #{
                project_id => ~"test_project",
                activity => {1, ~"Code"},
                state => finished,
                desc => ~"test"
            },
            Args
        )
    ).

-endif.

