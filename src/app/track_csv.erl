-module(track_csv).

-behaviour(track_translator).

-export([
    make/0,
    header/0
]).

%% behaviour track_translator
-export([
    export/1,
    import/2
]).

-type from_csv_reason() ::
    {state, Msg :: unicode:unicode_binary()}
    | {timestamp_end, {bad_datetime, Msg :: unicode:unicode_binary()}}
    | {timestamp_begin, {bad_datetime, Msg :: unicode:unicode_binary()}}
    | {id, Msg :: unicode:unicode_binary()}
    | {activity, not_found}
    %% bad csv format
    | {bad_format, Msg :: unicode:unicode_binary()}
    %% data isn't csv
    | {bad_csv, Msg :: unicode:unicode_binary()}.

%%--------------------------------------------------------------------
%% @doc constructor of track_translator-object
%%--------------------------------------------------------------------
-spec make() ->
    track_translator:track_translator().
%%--------------------------------------------------------------------
make() ->
    #{
        import => fun track_csv:import/2,
        export => fun track_csv:export/1
    }.
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec export([track:external_map()]) ->
    CSV :: unicode:unicode_binary().
%%--------------------------------------------------------------------
export([]) ->
    ~"";
export(L) ->
    H = #{} = erlang:hd(L),
    Args2 =
        lists:foldl(
            fun(Map = #{}, #{csv := CSV, timestamp := TS}) ->
                Sep =
                    compose:if_else(
                        fun(Map2) ->
                            datetime:at_one_date(
                                maps:get(timestamp_begin, Map2),
                                TS
                            )
                        end,
                        fun(_) -> ~"\n" end,
                        fun(_) -> ~"\n\n" end,
                        Map
                    ),
                Record = export_(Map),
                Record2 = <<Record/binary, Sep/binary>>,
                #{
                    csv => <<CSV/binary, Record2/binary>>,
                    timestamp => maps:get(timestamp_begin, Map)
                }
            end,
            #{
                csv => <<>>,
                timestamp => maps:get(timestamp_begin, H)
            },
            L
        ),
    #{csv := CSV} = Args2,

    Header = header(),
    <<Header/binary, CSV/binary>>.

export_(Map) ->
    #{
        id := Id,
        project_id := ProjectID,
        activity := {_ActivityID, Activity},
        state := State,
        task := Task,
        timestamp_begin := TsBegin,
        timestamp_end := TsEnd,
        desc := Desc
    } = Map,
    TsBeginBin = datetime:to_binary(TsBegin),
    TsEndBin = datetime:to_binary(TsEnd),
    string:trim(
        csv_record(
            [],
            [
                [Id, ProjectID, Task, Activity, TsBeginBin, TsEndBin, Desc, State]
            ]
        ),
        trailing,
        "\n"
    ).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec import(CSV :: unicode:unicode_binary(), Activities :: track:activities()) ->
    either:either(
        {error, Reason :: unicode:unicode_binary()},
        [track:external_map()]
    ).
%%--------------------------------------------------------------------
import(Bin, Activities) ->
    compose:compose(
        [
            fun import_format_err/1,
            fun(X) -> import_from_csv(X, Bin) end
        ],
        either:right(Activities)
    ).

import_format_err(X) ->
    either:leftmap(X, fun format_import_error/1).

import_from_csv(X, Bin) ->
    either:flatmap(X, fun(Activities) -> from_csv(Bin, Activities) end).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec from_csv(CSV :: unicode:unicode_binary(), Activities :: track:activities()) ->
    either:either(
        {error, {from_csv_reason(), Line :: unicode:unicode_binary()}},
        [track:track()]
    ).
from_csv(CSV, Activities) ->
    X =
        either:leftmap(
            parse_records(CSV, [], []),
            fun({error, {bad_record, Record}}) ->
                Line = unicode:characters_to_binary([Record, <<"\n">>]),
                {error, {bad_record, Line}}
            end
        ),
    X2 =
        either:map(
            X,
            fun
                ([]) -> [];
                (CsvParsed = [H | T]) ->
                    case H == header_spec() of
                        true -> T;
                        false -> CsvParsed
                    end
            end
        ),
    X3 =
        either:flatmap(
            X2,
            fun(CsvParsed) ->
                lists:foldl(
                    fun
                        ([<<>>], Either) ->
                            Either;
                        (RecordParsed, Either) ->
                            either:flatmap(
                                Either,
                                fun(Acc) ->
                                    either:cata(
                                        from_csv_(RecordParsed, Activities),
                                        fun({error, Reason}) ->
                                            Line = unicode:characters_to_binary(RecordParsed),
                                            {error, {Reason, Line}}
                                        end,
                                        fun(Map) -> [Map | Acc] end
                                    )
                                end
                            )
                    end,
                    either:right([]),
                    CsvParsed
                )
            end
        ),
    either:map(X3, fun lists:reverse/1).

-spec from_csv_(CSV :: unicode:unicode_binary(), Activities :: track:activities()) ->
    either:either(
        from_csv_reason(),
        track:track()
    ).
%% TODO отрефакторить: поделить на шаги, переименовать переменные, вохможно сделать import 1-й большой композицией
from_csv_(CSV, Activities) ->
    compose:compose(
        [
            fun(Either) ->
                either:map(
                    Either,
                    fun([IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin]) ->
                        #{
                            id => IDBin,
                            project_id => ProjectID,
                            activity => Activity,
                            task => TaskBin,
                            timestamp_begin => TsBeginBin,
                            timestamp_end => TsEndBin,
                            desc => DescBin,
                            state => StateBin
                        }
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun
                        ([IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin])
                        when
                            StateBin == <<"tracking">>; StateBin == <<"finished">>
                        ->
                            either:right([IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, erlang:binary_to_atom(StateBin)]);
                        ([IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin]) ->
                            either:left({error, {state, ~"State must be \"finished\" or \"tracking\""}})
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    %% TODO переименовать с Bin на просто ID
                    fun([IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin]) ->
                        either:cata(
                            datetime:from_binary(TsEndBin),
                            fun({error, Reason}) -> {error, {timestamp_end, Reason}} end,
                            fun(TsEndBin2) -> [IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin2, DescBin, StateBin] end
                        )
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    %% TODO переименовать с Bin на просто ID
                    fun([IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin]) ->
                        either:cata(
                            datetime:from_binary(TsBeginBin),
                            fun({error, Reason}) -> {error, {timestamp_begin, Reason}} end,
                            fun(TsBeginBin2) -> [IDBin, ProjectID, TaskBin, Activity, TsBeginBin2, TsEndBin, DescBin, StateBin] end
                        )
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun([IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin]) ->
                        try
                            either:right([erlang:binary_to_integer(IDBin), ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin])
                        catch
                            Class:Reason:StackTrace ->
                                either:left({error, {id, ~"Id contains non-numeric symbols"}})
                        end
                    end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun([IDBin, ProjectID, TaskBin, ActivityDesc, TsBeginBin, TsEndBin, DescBin, StateBin]) ->
                        either:cata(
                            track:activity(ActivityDesc, Activities),
                            fun(_) -> {error, {activity, not_found}} end,
                            fun(Activity) -> [IDBin, ProjectID, TaskBin, Activity, TsBeginBin, TsEndBin, DescBin, StateBin] end
                        )
                    end
                )
            end,
            %% Any csv field can be enclosed in double quotes
            fun(Either) ->
                either:map(
                    Either,
                    fun(L) -> lists:map(fun(X) -> string:trim(X, both, "\"") end, L) end
                )
            end,
            fun(Either) ->
                either:flatmap(
                    Either,
                    fun
                        (X = [_, _, _, _, _, _, _, _]) -> either:right(X);
                        (_) -> either:left({error, {bad_format, ~"Failed to split csv-line"}})
                    end
                )
            end
        ],
        either:right(CSV)
    ).
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec format_import_error(
    {error, {from_csv_reason(), Line :: unicode:unicode_binary()}}
) ->
    {error, Reason :: unicode:unicode_binary()}.

format_import_error({error, {Reason, Line}}) ->
    {
        error,
        unicode:characters_to_binary([
            ~"Error: ", format_from_csv_reason(Reason), ~"\n",
            ~"csv-line: ", Line
        ])
    }.

format_from_csv_reason({state, Msg}) ->
    <<"state: ", Msg/binary>>;
format_from_csv_reason({timestamp_end, {bad_datetime, Msg}}) ->
    <<"timestamp_end: ", Msg/binary>>;
format_from_csv_reason({timestamp_begin, {bad_datetime, Msg}}) ->
    <<"timestamp_begin: ", Msg/binary>>;
format_from_csv_reason({id, Msg}) ->
    <<"id: ", Msg/binary>>;
format_from_csv_reason({activity, not_found}) ->
    ~"activity: not found";
format_from_csv_reason({bad_format, Msg}) ->
    <<"bad format: ", Msg/binary>>;
format_from_csv_reason(bad_record) ->
    unicode:characters_to_binary(<<"csv parsing failed. bad record.">>).
%%--------------------------------------------------------------------

header() ->
    csv_record(header_spec(), []).

header_spec() ->
    [
        <<"Id">>,
        <<"Project Id">>,
        <<"Task">>,
        <<"Activity">>,
        <<"Timestamp Begin">>,
        <<"Timestamp End">>,
        <<"Description">>,
        <<"State">>
    ].

%%%===================================================================
%%% csv_lib
%%%===================================================================

%%--------------------------------------------------------------------
%% BNF for CSV
%%
%% <file>        ::= <record> | <record> <CRLF> <file>
%% <record>      ::= <field> | <field> "," <record>
%% <field>       ::= <escaped> | <non-escaped>
%%
%% <escaped>     ::= '"' <escaped-body> '"'
%% <escaped-body>::= "" | <escaped-char> <escaped-body>
%% <escaped-char>::= <TEXTDATA> | "," | <CR> | <LF> | '""'
%%
%% <non-escaped> ::= "" | <TEXTDATA> <non-escaped>

%% @doc Parses CSV-binary to list of records.
%% @returns
%% <pre>
%% Out: List of CSV-records. For quoted fields returns binary as is - without csv escapings
%% error: Some line doesn't have record separator (CRLF | LF)
%% </pre>
%% @end
-spec parse_records(
    unicode:unicode_binary(),
    Record :: [unicode:unicode_binary()],
    Out :: [[unicode:unicode_binary()]]
) ->
    either:either(
        {error, {bad_record, [unicode:unicode_binary()]}},
        [[unicode:unicode_binary()]]
    ).
parse_records(<<>>, _, Out) ->
    Out2 =
        lists:reverse(
            % elp:ignore W0066 (lists_map_to_comprehension)
            lists:map(fun lists:reverse/1, Out)
        ),
    either:right(Out2);
parse_records({error, Rest}, Record, _Out) ->
    either:left({error, {bad_record, lists:reverse([Rest | Record])}});
parse_records(Rest, Record, Out) ->
    case parse_field(Rest, start, <<>>) of
        {Rest2, {out, end_of_record}, Field} ->
            parse_records(
                Rest2,
                [],
                [[Field | Record] | Out]
            );
        {Rest2, {out, field}, Field} ->
            parse_records(
                Rest2,
                [Field | Record],
                Out
            );
        error ->
            parse_records({error, Rest}, Record, Out)
    end.

parse_field(<<"\"", EscapedBody/binary>>, start, Out = <<>>) ->
    parse_field(EscapedBody, escaped, Out);
parse_field(Body, start, Out = <<>>) ->
    parse_field(Body, non_escaped, Out);

parse_field(Rest, State = {out, _}, Out) ->
    {Rest, State, Out};

parse_field(<<"\"\"", Rest/binary>>, escaped, Out) ->
    parse_field(Rest, escaped, <<Out/binary, "\"">>);
parse_field(<<"\"\n", Rest/binary>>, escaped, Out) ->
    parse_field(Rest, {out, end_of_record}, Out);
parse_field(<<"\"\r\n", Rest/binary>>, escaped, Out) ->
    parse_field(Rest, {out, end_of_record}, Out);
parse_field(<<"\",", Rest/binary>>, escaped, Out) ->
    parse_field(Rest, {out, field}, Out);
parse_field(<<Char:1/binary, Rest/binary>>, escaped, Out) ->
    parse_field(Rest, escaped, <<Out/binary, Char/binary>>);
parse_field(<<>>, escaped, Out) ->
    error;

parse_field(<<"\n", Rest/binary>>, non_escaped, Out) ->
    parse_field(Rest, {out, end_of_record}, Out);
parse_field(<<"\r\n", Rest/binary>>, non_escaped, Out) ->
    parse_field(Rest, {out, end_of_record}, Out);
parse_field(<<",", Rest/binary>>, non_escaped, Out) ->
    parse_field(Rest, {out, field}, Out);
parse_field(<<Char:1/binary, Rest/binary>>, non_escaped, Out) ->
    parse_field(Rest, non_escaped, <<Out/binary, Char/binary>>);
parse_field(<<>>, non_escaped, Out) ->
    error.
%%--------------------------------------------------------------------

%%--------------------------------------------------------------------
-spec csv_record(Header, Body) ->
    CSV
when
    Header :: [unicode:unicode_binary()],
    Body :: [Record],
    Record :: [unicode:unicode_binary() | integer() | atom()],
    CSV :: unicode:unicode_binary().
%%--------------------------------------------------------------------
csv_record(Header, Body) ->
    unicode:characters_to_binary([
        csv_header(Header),
        csv_body(Body)
    ]).

csv_header([]) -> <<"">>;
csv_header(Header) -> [lists:join(<<",">>, Header), <<"\n">>].

csv_body([]) ->
    <<>>;
csv_body(Body) ->
    X2 = fields(Body),
    X3 = records(X2),
    csv(X3).

fields(X) ->
    % elp:ignore W0066 (lists_map_to_comprehension)
    lists:map(fun(Record) -> lists:map(fun field_to_csv/1, Record) end, X).

records(X) ->
    % elp:ignore W0066 (lists_map_to_comprehension)
    lists:map(fun(Record) -> lists:join(<<",">>, Record) end, X).

csv(X) ->
    [lists:join(<<"\n">>, X), <<"\n">>].

field_to_csv(V) when is_integer(V) -> erlang:integer_to_binary(V);
field_to_csv(V) when is_atom(V) -> erlang:atom_to_binary(V);
field_to_csv(V) when is_binary(V) -> escape_binary_string(V).

escape_binary_string(Bin) ->
    X = 'to_escape?'(Bin),
    X2 = replace_double_quote(X),
    X3 = surround_with_double_quote(X2),
    either:extract(X3).

'to_escape?'(Bin) ->
    {ok, MP} = re:compile(",|\n|\r\n"),
    case re:run(Bin, MP) of
        nomatch -> either:left(Bin);
        _ -> either:right(Bin)
    end.

replace_double_quote(X) ->
    either:map(
        X,
        fun(Bin) ->
            binary:replace(Bin, <<"\"">>, <<"\"\"">>, [global])
        end
    ).

surround_with_double_quote(X) ->
    either:map(X, fun(Bin) -> <<"\"", Bin/binary, "\"">> end).
%%--------------------------------------------------------------------

%%%===================================================================
%%% Tests
%%%===================================================================

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

parse_records_test() ->
    ?assertEqual(
        [
            [<<"q">>, <<"w">>, <<"e">>],
            [<<"a">>, <<"b">>, <<"c">>]
        ],
        either:extract(
            parse_records(
                <<
                    "q,w,e\r\n",
                    "a,b,c\r\n"
                >>,
                [],
                []
            )
        )
    ).

parse_records_2_test() ->
    ?assertEqual(
        [
            [<<"blabla">>, <<"w">>, <<"e">>],
            [<<"a">>, <<"b">>, <<"c">>]
        ],
        either:extract(
            parse_records(
                <<
                    "blabla,w,e\r\n",
                    "a,b,c\r\n"
                >>,
                [],
                []
            )
        )
    ).

parse_records_3_test() ->
    ?assertEqual(
        [
            [<<"escaped, with comma">>, <<"w">>, <<"e">>],
            [<<"a">>, <<"b">>, <<"c">>]
        ],
        either:extract(
            parse_records(
                <<
                    "\"escaped, with comma\",w,e\r\n",
                    "a,b,c\r\n"
                >>,
                [],
                []
            )
        )
    ).

parse_records_5_test() ->
    ?assertEqual(
        [
            [<<"1">>, <<"Redmine Tracker">>, <<"228">>, <<"Code">>, <<"2026-02-25 22:42:00">>, <<"2026-02-25 22:50:00">>, <<"tested csv-export">>, <<"tracking;">>]
        ],
        either:extract(
            parse_records(
                <<"1,\"Redmine Tracker\",\"228\",Code,\"2026-02-25 22:42:00\",\"2026-02-25 22:50:00\",\"tested csv-export\",tracking;\r\n">>,
                [],
                []
            )
        )
    ).


to_csv_test() ->
    ?assertEqual(
        <<
            begin header() end/binary,
            "1,Redmine Tracker,228,Code,2026-02-25 22:42:00,2026-02-25 22:50:00,tested csv-export,tracking\n"
        >>,
        export([
            track:to_map(
                track:make(
                    1,
                    <<"Redmine Tracker">>,
                    {1, <<"Code">>},
                    <<"228">>,
                    {{2026, 02, 25}, {22, 42, 00}},
                    {{2026, 02, 25}, {22, 50, 00}},
                    <<"tested csv-export">>
                )
            )
        ])
    ).

to_csv_2_test() ->
    ?assertEqual(
        <<
            begin header() end/binary,
            "1,Redmine Tracker,228,Code,2026-02-25 22:42:00,2026-02-25 22:50:00,\"some action a, some action b\",tracking\n"
        >>,
        export([
            track:to_map(
                track:make(
                    1,
                    <<"Redmine Tracker">>,
                    {1, <<"Code">>},
                    <<"228">>,
                    {{2026, 02, 25}, {22, 42, 00}},
                    {{2026, 02, 25}, {22, 50, 00}},
                    <<"some action a, some action b">>
                )
            )
        ])
    ).

to_csv_3_test() ->
    ?assertEqual(
        <<
            begin header() end/binary,
            "1,Redmine Tracker,228,Code,2026-02-25 22:42:00,2026-02-25 22:50:00,did \"some action\",tracking\n"
        >>,
        export([
            track:to_map(
                track:make(
                    1,
                    <<"Redmine Tracker">>,
                    {1, <<"Code">>},
                    <<"228">>,
                    {{2026, 02, 25}, {22, 42, 00}},
                    {{2026, 02, 25}, {22, 50, 00}},
                    <<"did \"some action\"">>
                )
            )
        ])
    ).

to_csv_4_test() ->
    ?assertEqual(
        <<
            begin header() end/binary,
            "1,Redmine Tracker,228,Code,2026-02-25 22:42:00,2026-02-25 22:50:00,\"a, \"\"b\"\", c\",tracking\n"
        >>,
        export([
            track:to_map(
                track:make(
                    1,
                    <<"Redmine Tracker">>,
                    {1, <<"Code">>},
                    <<"228">>,
                    {{2026, 02, 25}, {22, 42, 00}},
                    {{2026, 02, 25}, {22, 50, 00}},
                    <<"a, \"b\", c">>
                )
            )
        ])
    ).

to_csv_5_test() ->
    ?assertEqual(
        <<
            begin header() end/binary,
            "1,Redmine Tracker,228,Code,2026-02-25 22:42:00,2026-02-25 22:50:00,\"a\nb\nc\",tracking\n"
        >>,
        export([
            track:to_map(
                track:make(
                    1,
                    <<"Redmine Tracker">>,
                    {1, <<"Code">>},
                    <<"228">>,
                    {{2026, 02, 25}, {22, 42, 00}},
                    {{2026, 02, 25}, {22, 50, 00}},
                    <<"a\nb\nc">>
                )
            )
        ])
    ).

from_csv_test() ->
    Activities =
        #{
            <<"Design">> => 8,
            <<"Code">> => 9,
            <<"Code Review">> => 90,
            <<"Analysis">> => 96,
            <<"Discuss">> => 10,
            <<"Test">> => 11,
            <<"Management">> => 12,
            <<"Documentation">> => 13,
            <<"Support">> => 14
        },
    Track =
        track:new(
            1,
            <<"Redmine Tracker">>,
            {9, <<"Code">>},
            <<"228">>,
            {{2026, 02, 25}, {22, 42, 00}},
            {{2026, 02, 25}, {22, 50, 00}},
            <<"tested csv-export">>,
            finished
        ),
    ?assertEqual(
        Track,
        compose:compose(
            [
                fun track:from_map/1,
                fun erlang:hd/1,
                fun either:extract/1,
                fun(X) -> import(X, Activities) end,
                fun(X) ->
                    [_ | [Record]] = binary:split(X, <<"\n">>, [trim]),
                    Record
                end,
                fun export/1
            ],
            [track:to_map(Track)]
        )
    ).

-endif.
