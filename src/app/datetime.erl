-module(datetime).

-export([
    is_datetime/1,
    is_date/1,
    is_time/1,
    from_binary/1,
    at_one_date/2,
    date_less_or_equal/2,
    to_binary/1,
    format_date/1,
    format_time/1
]).

%%--------------------------------------------------------------------
is_datetime({Date, Time}) ->
    is_date(Date) andalso is_time(Time);
is_datetime(_) ->
    false.
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec is_date(term()) ->
    boolean().
is_date({Y, Month, D})
when
    is_integer(Y),
    is_integer(Month), Month >= 1, Month =< 12,
    is_integer(D), D >= 1, D =< 31
->
    true;
is_date(_) ->
    false.
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
is_time({H, Min, S})
when
    is_integer(H), H >= 0, H =< 23,
    is_integer(Min), Min >= 0, Min =< 59,
    is_integer(S), S >= 0, S =< 59
->
    true;
is_time(_) ->
    false.
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
at_one_date(DateTimeA, DateTimeB) ->
    {{Y1, M1, D1}, _} = DateTimeA,
    {{Y2, M2, D2}, _} = DateTimeB,
    Y1 == Y2, M1 == M2, D1 == D2.
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec date_less_or_equal(DateA :: calendar:date(), DateB :: calendar:date()) ->
    boolean().
%%--------------------------------------------------------------------
date_less_or_equal(DateA, DateB) ->
    (calendar:date_to_gregorian_days(DateA) -
        calendar:date_to_gregorian_days(DateB)) =< 0.
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec to_binary(DateTime :: calendar:datetime()) ->
    binary().
to_binary(DateTime) ->
    {Date, Time} = DateTime,
    erlang:list_to_binary(
        [format_date(Date), " ", format_time(Time)]
    ).

-spec format_date(calendar:date()) ->
    io_lib:chars().
format_date(_Date = {Y, Month, D}) ->
    io_lib:format(
        "~p-~s-~s",
        [Y, format_number(Month), format_number(D)]
    ).

-spec format_time(calendar:time()) ->
    io_lib:chars().
format_time(_Time = {H, Min, S}) ->
    io_lib:format(
        "~s:~s:~s",
        [
            format_number(H), format_number(Min), format_number(S)
        ]
    ).

-spec format_number(X :: non_neg_integer()) ->
    io_lib:chars().
format_number(X) when is_integer(X), X >= 0, X =< 9 -> io_lib:format("0~p", [X]);
format_number(X) when is_integer(X), X > 9 -> io_lib:format("~p", [X]).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec from_binary(DateTimeBin :: unicode:unicode_binary()) ->
    either:either(
        {error, {bad_datetime, Msg :: unicode:unicode_binary()}},
        calendar:datetime()
    ).
%%--------------------------------------------------------------------
from_binary(DateTimeBin) ->
    compose:compose(
        [
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun({_Date, Time}) ->
                        try
                            either:right(
                                {_Date,
                                    erlang:list_to_tuple(
                                        lists:map(
                                            fun(X) when is_binary(X) -> erlang:binary_to_integer(X) end, Time
                                        )
                                    )}
                            )
                        catch
                            _:_:_ ->
                                either:left(
                                    {error,
                                        {bad_datetime,
                                            <<"Time contains non-numeric symbols">>}}
                                )
                        end
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun({_Date, Time}) ->
                        case string:split(Time, <<":">>, all) of
                            L = [H, M, S] ->
                                either:right({_Date, L});
                            _ ->
                                either:left(
                                    {error, {bad_datetime, <<"Failed to split time">>}}
                                )
                        end
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun({Date, _Time}) ->
                        try
                            either:right({
                                erlang:list_to_tuple(
                                    lists:map(fun(X) when is_binary(X) -> erlang:binary_to_integer(X) end, Date)
                                ),
                                _Time
                            })
                        catch
                            _:_:_ ->
                                either:left(
                                    {error,
                                        {bad_datetime,
                                            <<"Date contains non-numeric symbols">>}}
                                )
                        end
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun({Date, _Time}) ->
                        case string:split(Date, <<"-">>, all) of
                            L = [Y, M, D] ->
                                either:right({L, _Time});
                            _ ->
                                either:left(
                                    {error, {bad_datetime, <<"Failed to split date">>}}
                                )
                        end
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun(X) ->
                        case
                            string:split(
                                string:trim(X, both, "\""), <<" ">>, all
                            )
                        of
                            [DateBin, TimeBin] ->
                                either:right({DateBin, TimeBin});
                            _ ->
                                either:left(
                                    {error,
                                        {bad_datetime,
                                            <<"Failed to split date and time">>}}
                                )
                        end
                    end
                )
            end
        ],
        either:right(DateTimeBin)
    ).
%%--------------------------------------------------------------------

