-module(track_composed).

-include_lib("kernel/include/logger.hrl").

-export([
    begin_track/4,
    %% если последний трекинг незавершённый, то завершаем его
    end_track_last/0,
    %% напечатать таблицу со статистикой
    summary/0,
    %% экспортировать всю базу в формат
    export/1,
    %% переписать всю базу содержимым формата
    import/2,
    %% очистить всю базу и отправить в redmine_api
    push_to_redmine/0
]).

%% TODO проработать формат ошибок
%% Создать новый объект track в состоянии tracking с текущим системным временем начала
%% Положить в базу
-spec begin_track(
    ProjectID :: unicode:unicode_binary(),
    ActivityDesc :: unicode:unicode_binary(),
    Task :: unicode:unicode_binary(),
    Desc :: unicode:unicode_binary()
) ->
    db:transaction_ret(
        {error, Msg :: unicode:unicode_binary()} | track:validate_err(),
        ok
    ).
begin_track(ProjectID, ActivityDesc, Task, Desc) ->
    F = fun() ->
        compose:compose(
            [
                fun db:either_throw/1,
                fun(X) -> either:map(X, fun track:set/1) end,
                fun(X) ->
                    either:flatmap(
                        X,
                        fun(Track) ->
                            compose:if_else(
                                fun(ErrorList) -> ErrorList =:= [] end,
                                fun(_) -> either:right(Track) end,
                                fun either:left/1,
                                track:validate(Track)
                            )
                        end
                    )
                end,
                fun(X) ->
                    either:map(
                        X,
                        fun(Activity) ->
                            track:make(
                                track:next_id(),
                                ProjectID,
                                Activity,
                                Task,
                                calendar:local_time(),
                                Desc
                            )
                        end
                    )
                end,
                fun(X) ->
                    either:flatmap(
                        X,
                        fun(Activities) ->
                            either:leftmap(
                                track:activity(ActivityDesc, Activities),
                                fun(_) ->
                                    {
                                        error,
                                        unicode:characters_to_binary(
                                            [
                                                ~"No such Activity:", ActivityDesc,
                                                ~" in Activities-db"
                                            ]
                                        )
                                    }
                                end
                            )
                        end
                    )
                end,
                fun(X) ->
                    either:flatmap(
                        X,
                        fun
                            (Activities) when is_binary(ActivityDesc) ->
                                X;
                            (_) ->
                                either:left({error, <<"ActivityDesc must be a binary">>})
                        end
                    )
                end,
                fun(X) ->
                    either:flatmap(
                        X,
                        fun([]) ->
                            compose:if_else(
                                fun either:is_right/1,
                                fun(EitherActivities) -> either:right(either:extract(EitherActivities)) end,
                                fun(_) -> either:left({error, <<"Activities DB empty">>}) end,
                                track:activities()
                            )
                        end
                    )
                end,
                fun([]) ->
                    compose:if_else(
                        fun(X2) -> ?LOG_ERROR("~p", [X2]), X2 == [] end,
                        fun(_) -> either:right([]) end,
                        fun(_) -> either:left({error, <<"There is already an active tracking">>}) end,
                        tracks:max_tracking()
                    )
                end
            ],
            []
        )
    end,
    db:transaction(F).

-spec end_track_last() ->
    db:transaction_ret(
        {error, Msg :: unicode:unicode_binary()},
        ok
    ).
end_track_last() ->
    F = fun() ->
        compose:compose(
            [
                fun db:either_throw/1,
                %% TODO надо сделать каррирование для функций монад, можно красиво композиции писать
                fun(X) -> either:map(X, fun track:set/1) end,
                %% TODO сплитануть на 2 функции, чтобы: если негативная разница, то юзер поправил ошибку руками, если больше дня - то сделать сплит таски
                fun(X) ->
                    either:flatmap(
                        X,
                        fun(Track) ->
                            TsEnd = calendar:local_time(),
                            compose:if_else(
                                fun(_) ->
                                    track:is_timestamps_at_one_date(Track, TsEnd) andalso
                                    track:is_timestamps_positive(Track, TsEnd)
                                end,
                                fun(_) ->
                                    either:right(track:finish(Track, TsEnd))
                                end,
                                fun(_) ->
                                    either:left({error, <<"bad timestamp">>})
                                end,
                                Track
                            )
                        end
                    )
                end,
                fun(_) ->
                    compose:if_else(
                        fun(X2) ->
                            X2 == []
                        end,
                        fun(_) ->
                            either:left({error, <<"There is no track to finish">>})
                        end,
                        fun either:right/1,
                        tracks:max_tracking()
                    )
                end
            ],
            []
        )
    end,
    db:transaction(F).

%%--------------------------------------------------------------------
-spec summary() ->
    db:transaction_ret(unicode:unicode_binary()).
%%--------------------------------------------------------------------
summary() ->
    db:transaction(
        fun() ->
            {TotalSummaryTask, TotalSummaryDate, DailySummary} = tracks:summary(tracks:all()),
            TotalHours =
                erlang:float_to_list(
                    maps:fold(fun(_K, V, Acc) -> Acc + V end, 0, TotalSummaryDate),
                    [{decimals, 2}]
                ),
            Bin =
                unicode:characters_to_binary([
                    "Daily summary:\n\n",
                    tracks:format_daily_summary(DailySummary), "\n\n",
                    "Total summary by date:\n\n",
                    tracks:format_total_summary_date(TotalSummaryDate), "\n\n",
                    "Total summary by task:\n\n",
                    tracks:format_total_summary_task(TotalSummaryTask), "\n\n",
                    "Total hours:", " ", TotalHours, "\n"
                ]),
            %% made eqwalizer happy
            true = is_binary(Bin),
            Bin
        end
    ).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec export(Format :: unicode:unicode_binary()) ->
    db:transaction_ret(
        {error, {unknown_format, Format :: unicode:unicode_binary()}},
        Data :: unicode:unicode_binary()
    ).
%%--------------------------------------------------------------------
export(Format) when is_binary(Format) ->
    db:transaction(
        fun() ->
            compose:compose(
                [
                    fun db:either_throw/1,
                    fun export_process_ret/1,
                    fun maps_to_format/1,
                    fun tracks_to_maps/1,
                    fun tracks_all/1,
                    fun(X) -> export_track_translator(X, Format) end
                ],
                either:right(
                    #{
                        track_translator => undefined,
                        data => [],
                        timestamp => {{0, 0, 0}, {0, 0, 0}}
                    }
                )
            )
         end
     ).

export_process_ret(X) ->
    either:map(X, fun(Args) -> maps:get(data, Args) end).

maps_to_format(X) ->
    either:map(
        X,
        fun(Args) ->
            #{data := Tracks, track_translator := TrackTranslator} = Args,
            Args#{data => track_translator:export(TrackTranslator, Tracks)}
        end
    ).

tracks_to_maps(X) ->
    either:map(
        X,
        fun(Args) ->
            #{data := Tracks} = Args,
            Args#{data => [track:to_map(Track) || Track <- Tracks]}
        end
    ).

tracks_all(X) ->
    either:map(
        X,
        fun(Args) ->
            Args#{data => tracks:all_sorted_by_timestamp_start()}
        end
    ).

export_track_translator(X, Format) ->
    either:flatmap(
        X,
        fun(Args) ->
            either:cata(
                track_translator_strategy:make(Format),
                fun({error, unknown_format}) -> {error, {unknown_format, Format}} end,
                %% TODO переименовать
                fun(TrackTranslator) -> Args#{track_translator => TrackTranslator} end
            )
        end
    ).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec import(
    Data :: unicode:unicode_binary(),
    Format :: unicode:unicode_binary()
) ->
    db:transaction_ret(
        {error, {unknown_format, Format :: unicode:unicode_binary()}}
        | {error, {import, Msg :: unicode:unicode_binary()}}
        | {error, {invalid, {TrackID :: pos_integer(), track:validate_err()}}}
        | {error, {activities, not_found}},
        ok
    ).
%%--------------------------------------------------------------------
import(Data, Format) when is_binary(Data), is_binary(Format) ->
    db:transaction(
        fun() ->
            compose:compose(
                [
                    %% TODO добавить перегенерацию обратного csv из export (чтобы было разделение по датам)
                    fun db:either_throw/1,
                    fun maybe_inc_id/1,
                    fun tracks_set/1,
                    fun remove_all/1,
                    fun validate_tracks/1,
                    fun tracks_from_map/1,
                    fun import_tracks/1,
                    fun activities/1,
                    fun(X) -> import_track_translator(X, Format) end
                ],
                either:right(Data)
            )
        end
    ).

maybe_inc_id(X) ->
    either:map(
        X,
        fun(Tracks) ->
            LastIDImported = lists:max([track:id(Track) || Track <- Tracks]),
            LastID = track:last_id(),
            compose:if_else(
                fun(X2) -> X2 > 0 end,
                fun(X2) -> track:inc_id(X2), ok end,
                fun(_X2) -> ok end,
                LastIDImported - LastID
            )
        end
    ).

tracks_set(X) ->
    either:map(X, fun(Tracks) -> lists:foreach(fun track:set/1, Tracks), Tracks end).

remove_all(X) ->
    either:flatmap(X, fun(_Tracks) -> tracks:remove_all(), X end).

validate_tracks(X) ->
    either:flatmap(
        X,
        fun(L) ->
            ErrorList = [{track:id(Track), track:validate(Track)} || Track <- L],
            ErrorList2 =
                lists:filter(
                    fun({TrackID, ValidateErr}) -> ValidateErr =/= [] end,
                    ErrorList
                ),
            compose:if_else(
                fun
                    ([]) -> true;
                    ([_ | _]) -> false
                end,
                fun(_) -> either:right(L) end,
                fun(_) -> either:left({error, {invalid, ErrorList2}}) end,
                ErrorList2
            )
        end
    ).

tracks_from_map(X) ->
    either:map(X, fun(L) -> lists:map(fun track:from_map/1, L) end).

import_tracks(X) ->
    either:flatmap(
        X,
        fun({TrackTranslator, Data, Activities}) ->
            either:leftmap(
                track_translator:import(TrackTranslator, Data, Activities),
                fun({error, Msg}) -> {error, {import, Msg}} end
            )
        end
    ).

activities(X) ->
    either:flatmap(
        X,
        fun({TrackTranslator, Data}) ->
            either:cata(
                track:activities(),
                fun({error, not_found}) -> {error, {activities, not_found}} end,
                fun(Activities) -> {TrackTranslator, Data, Activities} end
            )
        end
    ).

import_track_translator(X, Format) ->
    either:flatmap(
        X,
        fun(Data) ->
            either:cata(
                track_translator_strategy:make(Format),
                fun({error, unknown_format}) -> {error, {unknown_format, Format}} end,
                fun(TrackTranslator) -> {TrackTranslator, Data} end
            )
        end
    ).
%%--------------------------------------------------------------------

-spec push_to_redmine() ->
    db:transaction_ret(
        %% TODO change to track_id()
        {error, [{Id :: pos_integer(), track:push_to_redmine_reason()}]}
        | {error, {not_configured, Key :: atom()}},
        ok
    ).
push_to_redmine() ->
    db:transaction(fun push_to_redmine_/0).

push_to_redmine_() ->
    Param =
        fun(Config, Key) ->
            case proplists:get_value(Key, Config, not_found) of
                not_found -> either:left({error, not_found});
                V -> either:right(V)
            end
        end,

    UpdateParam =
            fun(Either, Key) ->
                either:flatmap(
                    Either,
                    fun(X) ->
                        #{config := Config} = X,
                        ?LOG_DEBUG("X:~p Param:~p", [X, Param(Config, Key)]),
                        compose:if_else(
                            fun either:is_right/1,
                            fun(X2) -> either:right(maps:put(Key, either:extract(X2), X)) end,
                            fun(_) -> either:left({error, {not_configured, Key}}) end,
                            Param(Config, Key)
                        )
                    end
                )
            end,

    compose:compose(
        [
            fun db:either_throw/1,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun(X) ->
                        #{tracks := Tracks, error_list := ErrorList} = X,
                        [track:delete(Track) || Track <- Tracks],
                        case ErrorList of
                            [] -> either:right(ok);
                            _ -> either:left(ErrorList)
                        end
                    end
                )
            end,
            fun(Either) ->
                either:map(
                    Either,
                    fun(X) ->
                        #{
                            user_id := UserId,
                            redmine_instance := RedmineInstance,
                            api_key := ApiKey,
                            tracks := Tracks
                        } = X,
                        {Tracks3, ErrorList2} =
                            lists:foldl(
                                fun(Track, {Tracks2, ErrorList}) ->
                                    case track:push_to_redmine(Track, UserId, RedmineInstance, ApiKey) of
                                        ok -> {[Track | Tracks2], ErrorList};
                                        {error, Reason} -> {Tracks2, [{track:id(Track), Reason} | ErrorList]}
                                    end
                                end,
                                {[], []},
                                Tracks
                            ),
                        X#{tracks => Tracks3, error_list => ErrorList2}
                    end
                )
            end,
            %% TODO можно переписать: параметры всегда лежат в конфиге, дефолт настроен -> можно написать проще
            fun(Either) -> UpdateParam(Either, api_key) end,
            fun(Either) -> UpdateParam(Either, redmine_instance) end,
            fun(Either) -> UpdateParam(Either, user_id) end,
            fun(Either) ->
                either:map(
                    Either,
                    fun(X) ->
                        %% TODO вынести в модуль Config
                        X#{config => application:get_all_env(redmine_tracker)}
                    end
                )
            end,
            fun(X) -> either:right(X#{tracks => tracks:all()}) end
        ],
        #{}
    ).

