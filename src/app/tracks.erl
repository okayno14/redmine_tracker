-module(tracks).

-include_lib("kernel/include/logger.hrl").
-include_lib("redmine_tracker/include/track.hrl").

%% clean functions
-export([
    summary/1
]).

%% dirty functions
-export([
    all_sorted_by_timestamp_start/0,
    all_sorted_by_id/0,
    all/0,
    max_tracking/0,
    remove_all/0
]).

-eqwalizer({nowarn_function, from_csv_all/2}).
-eqwalizer({nowarn_function, all/0}).
%% eqwalizer doesn't like returning type.
%% it's impossible to prove, that map has correct key => value pairs.
-eqwalizer({nowarn_function, tracks_by_date_by_task/1}).

-type total_summary() ::
    #{
        Task :: unicode:unicode_binary() => Hours :: float()
    }.

-type daily_summary() ::
    #{
        {calendar:date(), Task :: unicode:unicode_binary()} => Hours :: float()
    }.

%% TODO format total_summary

format_daily_summary(DailySummary) ->
    X =
        lists:sort(
            fun(A = {{DateA, TaskA}, HoursA}, B = {{DateB, TaskB}, HoursB}) ->
                %% TODO move to datetime
                (calendar:date_to_gregorian_days(DateA) -
                    calendar:date_to_gregorian_days(DateB)) =< 0
            end,
            maps:to_list(DailySummary)
        ),
    X2 =
        lists:map(
            fun({{Date, Task}, Hours}) ->
                io_lib:format("|~10s|~10s|~10w|\n", [format_date(Date), Task, Hours])
            end,
            X
        ),
    [
        "Daily Summary:\n",
        io_lib:format("|~10s|~10s|~10s|\n", ["Date", "Task", "Hours"]),
        ["-" || _ <- lists:seq(1, 34)],
        "\n" | X2
    ].

%% TODO move to datetime
format_date(Date) ->
    {Y, Month, D} = Date,
    FormatNumber =
        fun
            (X) when is_integer(X), X >= 0, X =< 9 -> io_lib:format("0~p", [X]);
            (X) when is_integer(X), X > 9 -> io_lib:format("~p", [X])
        end,
    erlang:list_to_binary(
        io_lib:format(
            "~p-~s-~s",
            [
                Y,
                FormatNumber(Month),
                FormatNumber(D)
            ]
        )
    ).

%%--------------------------------------------------------------------
%% @doc
-spec summary(Tracks :: [track:track()]) ->
    {total_summary(), daily_summary()}.
%%--------------------------------------------------------------------
summary(Tracks) ->
    X = tracks_by_date_by_task(Tracks),
    X2 = daily_summary(X),
    Total2 = total_summary(X2),
    {Total2, X2}.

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

-spec total_summary(DailySummary :: daily_summary()) ->
    total_summary().
total_summary(DailySummary) ->
    X = maps:fold(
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
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
%% TODO переименовать, надо ли внурь track запихать функцию
all_sorted_by_timestamp_start() ->
    lists:sort(
        fun(TrackA, TrackB) ->
            track:is_timestamps_positive(TrackA, TrackB#track.timestamp_begin)
        end,
        all()
    ).

all_sorted_by_id() ->
    lists:keysort(#track.id, all()).

all() ->
    mnesia:match_object(#track{_ = '_'}).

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

some_test() ->
    %% TODO make_track вынести
    MakeTrack =
        fun(Args = #{}) ->
            Defaults =
                #{
                    project_id => ~"test_project",
                    activity => {1, ~"Code"},
                    state => finished,
                    desc => ~"test"
                },
            track:from_map(maps:merge(Defaults, Args))
        end,
    L =
        [
            MakeTrack(#{
                id => 1,
                task => ~"228",
                timestamp_begin => {{2026, 07, 19}, {10, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {10, 30, 00}}
            }),
            MakeTrack(#{
                id => 2,
                task => ~"228",
                timestamp_begin => {{2026, 07, 19}, {11, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {11, 30, 00}}
            }),
            MakeTrack(#{
                id => 3,
                task => ~"322",
                timestamp_begin => {{2026, 07, 19}, {18, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {18, 30, 00}}
            })
        ],
    ?assertEqual(
        {
            #{~"228" => 1.0, ~"322" => 0.5},
            #{
                {{2026, 07, 19}, ~"228"} => 1.0,
                {{2026, 07, 19}, ~"322"} => 0.5
            }
        },
        tracks:summary(L)
    ).


%% TODO сделать нормальный тест, который проверяет сгенерированную таблицу
%% TODO сделать нормальную композицию тестов, нейминг
some_2_test() ->
    %% TODO make_track вынести
    MakeTrack =
        fun(Args = #{}) ->
            Defaults =
                #{
                    project_id => ~"test_project",
                    activity => {1, ~"Code"},
                    state => finished,
                    desc => ~"test"
                },
            track:from_map(maps:merge(Defaults, Args))
        end,
    L =
        [
            MakeTrack(#{
                id => 1,
                task => ~"228",
                timestamp_begin => {{2026, 07, 19}, {10, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {10, 30, 00}}
            }),
            MakeTrack(#{
                id => 2,
                task => ~"228",
                timestamp_begin => {{2026, 07, 19}, {11, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {11, 30, 00}}
            }),
            MakeTrack(#{
                id => 3,
                task => ~"322",
                timestamp_begin => {{2026, 07, 19}, {18, 00, 00}},
                timestamp_end => {{2026, 07, 19}, {18, 30, 00}}
            })
        ],
    {TotalSummary, DailySummary} = tracks:summary(L),
    io:format(user, "~s\n", [format_daily_summary(DailySummary)]),
    ok.

-endif.

