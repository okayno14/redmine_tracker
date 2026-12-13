-module(redmine_tracker_ctl).

%% API exports
-export([main/1]).

%% escript Entry point
main(Args) ->
    argparse:run(Args, cli(), #{progname => ?MODULE}).

cli() ->
    #{
        arguments => [],
        commands => #{
            "summary" => #{
                arguments => [],
                handler => fun summary/1
            },
            "export" => #{
                arguments => [
                    #{
                        name => format,
                        default => <<"csv">>,
                        type => binary,
                        help => <<"Type format for exported tracks">>
                    }
                ],
                handler => fun export/1
            },
            "import" => #{
                arguments => [
                    #{
                        name => data,
                        default => <<"stdin">>,
                        type => binary,
                        help => <<"\"stdin\"  or \"Path\" - path to file">>
                    },
                    #{
                        name => format,
                        default => <<"csv">>,
                        type => binary,
                        help => <<"Type format for imported tracks">>
                    }
                ],
                handler => fun import/1
            },
            "begin_track" => #{
                arguments => [
                    #{
                        name => project_id,
                        type => binary,
                        help => ~"ProjectID in redmine"
                    },
                    #{
                        name => activity_desc,
                        type => binary,
                        help => ~"Track activity"
                    },
                    #{
                        name => task,
                        type => binary,
                        help => ~"Task ID (only number without #)"
                    },
                    #{
                        name => desc,
                        type => binary,
                        help => ~"Track description"
                    }
                ],
                handler => fun begin_track/1
            },
            "end_track_last" => #{
                arguments => [],
                handler => fun end_track_last/1
            },
            "push_to_redmine" => #{
                arguments => [],
                handler => fun push_to_redmine/1
            }
        }
    }.

summary(_Arg = #{}) ->
    Req =
        fun() ->
            either:right(
                request:encode(
                    #{request => <<"summary">>},
                    oneline
                )
            )
        end,
    Resp = fun(_) -> nomatch end,
    process_request(Req, Resp).

export(Arg = #{}) ->
    Req =
        fun() ->
            either:right(
                request:encode(
                    #{
                        request => <<"export">>,
                        format => maps:get(format, Arg)
                    },
                    oneline
                )
            )
        end,
    ProcessResp =
        fun
            (#{type := ok, data := Data}) ->
                io:format("~ts\n", [Data]),
                ok;
            (_) ->
                nomatch
        end,
    process_request(Req, ProcessResp).

import(Arg = #{data := <<"stdin">>}) ->
    Req =
        fun() ->
            Data = unicode:characters_to_binary(read_all_io(standard_io, [])),
            either:right(
                request:encode(
                    #{
                        request => <<"import">>,
                        data => Data,
                        format => maps:get(format, Arg)
                    },
                    oneline
                )
            )
        end,
    ProcessResp =
        fun
            (#{type := ok, data := Data}) ->
                io:format("~ts\n", [Data]);
            (_) ->
                nomatch
        end,
    process_request(Req, ProcessResp);
import(Arg = #{data := Path}) ->
    Req =
        fun() ->
            case file:read_file(Path) of
                {ok, Binary} ->
                    Data = unicode:characters_to_binary(Binary),
                    either:right(
                        request:encode(
                            #{
                                request => <<"import">>,
                                data => Data,
                                format => maps:get(format, Arg)
                            },
                            oneline
                        )
                    );
                {error, Reason} ->
                    either:left(
                        response:error_response(
                            read_import_file,
                            unicode:characters_to_binary(file:format_error(Reason))
                        )
                    )
            end
        end,
    ProcessResp =
        fun
            (#{type := ok, data := Data}) ->
                io:format("~ts\n", [Data]);
            (_) ->
                nomatch
        end,
    process_request(Req, ProcessResp).

begin_track(Args = #{}) ->
    Req = fun() -> either:right(request:encode(Args#{request => ~"begin_track"}, oneline)) end,
    ProcessResp = fun(_) -> nomatch end,
    process_request(Req, ProcessResp).

end_track_last(Args = #{}) ->
    Req = fun() -> either:right(request:encode(#{request => ~"end_track_last"}, oneline)) end,
    ProcessResp = fun(_) -> nomatch end,
    process_request(Req, ProcessResp).

push_to_redmine(Args = #{}) ->
    Req = fun() -> either:right(request:encode(#{request => ~"push_to_redmine"}, oneline)) end,
    ProcessResp = fun(_) -> nomatch end,
    process_request(Req, ProcessResp).

%% TODO спеки бля
process_request(Req, ProcessResp) ->
    compose:compose(
        [
            fun(X) ->
                either:map(
                    X,
                    fun(Resp) ->
                        case ProcessResp(Resp) of
                            ok -> ok;
                            nomatch -> io:format("~ts", [response:format(Resp)])
                        end
                    end
                )
            end,
            fun(X) ->
                case {either:is_right(X), either:extract(X)} of
                    {true, Req2} ->
                        either:cata(
                            send_req(Req2),
                            fun(X2) ->
                                format_req_2_error(X2),
                                X2
                            end,
                            fun(X2) -> X2 end
                        );
                    {false, _} ->
                        either:swap(X)
                end
            end
        ],
        Req()
    ).

-spec format_req_2_error(send_req_2_err()) ->
    ok.
format_req_2_error({error, {connect, Reason}}) ->
    io:format("Failed to connect by reason:~ts", [inet:format_error(Reason)]);
format_req_2_error({error, {send, Reason}}) ->
    case Reason of
        closed -> io:format("Failed to send, already closed", []);
        {timeout, _} -> io:format("Failed to send by timeout", []);
        _ -> io:format("Failed to send by reason:~ts", [inet:format_error(Reason)])
    end;
format_req_2_error({error, {recv, Reason}}) ->
    case Reason of
        closed -> io:format("Failed to recv, already closed", []);
        _ -> io:format("Failed to reccv by reason:~ts", [inet:format_error(Reason)])
    end;
format_req_2_error({error, {resp, Resp, bad_response}}) ->
    io:format("Got malformed response from server:\n~ts", [Resp]);
format_req_2_error({error, {resp, Resp, {invalid_byte, Byte}}}) ->
    io:format(
        "Got malformed response from server:\n~ts\nReason: invalid_byte: ~ts (~p)", [
            Resp, <<Byte/integer>>, Byte
        ]
    );
format_req_2_error({error, {resp, Resp, {unexpected_sequence, Bytes}}}) ->
    io:format(
        "Got malformed response from server:\n~ts\nReason: unexpected_sequence: ~ts (~p)",
        [Resp, Bytes, Bytes]
    ).

read_all_io(Device, Acc) ->
    io:setopts(standard_io, [binary]),
    case io:get_line(Device, "") of
        eof -> lists:reverse(Acc);
        String -> read_all_io(Device, [String | Acc])
    end.

send_req(Req) ->
    {ok, Path} = path:expand(<<"$XDG_RUNTIME_DIR/redmine_tracker.sock">>),
    send_req(Path, Req).

%%--------------------------------------------------------------------
-type send_req_2_err() ::
    {error, {connect, Reason :: inet:posix()}}
    | {error, {send, closed | {timeout, RestData :: binary() | erlang:iovec()} | inet:posix()}}
    | {error, {recv, closed | inet:posix()}}
    | {error, {resp, Resp :: unicode:unicode_binary(), json2:decode_reason()}}.
-spec send_req(Path :: unicode:unicode_binary(), Req :: unicode:unicode_binary()) ->
    either:either(
        send_req_2_err(),
        response:response()
    ).

send_req(Path, Req) ->
    compose:compose(
        [
            fun(X) ->
                either:flatmap(
                    X,
                    fun(#{resp := Resp, socket := Socket}) ->
                        gen_tcp:close(Socket),
                        either:cata(
                            response:decode(Resp),
                            fun({error, Reason}) -> {error, {resp, Resp, Reason}} end,
                            fun(X2) -> X2 end
                        )
                    end
                )
            end,
            fun(X) ->
                either:flatmap(
                    X,
                    fun(Arg = #{socket := Socket}) ->
                        case gen_tcp:recv(Socket, 0) of
                            {ok, Bin} -> either:right(Arg#{resp => Bin});
                            {error, Reason} -> either:left({error, {recv, Reason}})
                        end
                    end
                )
            end,
            fun(X) ->
                either:flatmap(
                    X,
                    fun(#{socket := Socket, req := Req2}) ->
                        case gen_tcp:send(Socket, Req2) of
                            ok -> either:right(#{socket => Socket, req => Req2});
                            {error, Reason} -> either:left({error, {send, {Reason}}})
                        end
                    end
                )
            end,
            fun(X) ->
                either:flatmap(
                    X,
                    fun(#{path := Path2, req := Req2}) ->
                        case gen_tcp:connect({local, Path2}, 0, [{active, false}, binary, {packet, 4}], 1000) of
                            {ok, Socket} -> either:right(#{socket => Socket, req => Req2});
                            {error, Reason} -> either:left({error, {connect, Reason}})
                        end
                    end
                )
            end
        ],
        either:right(#{path => Path, req => Req})
    ).
%%--------------------------------------------------------------------

