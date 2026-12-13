-module(redmine_tracker_controller).

-include_lib("kernel/include/logger.hrl").

-behaviour(controller_2).

-export([route/1]).

route(_Arg = #{request := <<"summary">>}) ->
    {
        fun() -> track_composed:summary() end,
        fun(Either) ->
            case {either:is_right(Either), either:extract(Either)} of
                {true, Bin} -> response:ok_response(Bin);
                {false, _} -> nomatch
            end
        end
    };
route(Arg = #{request := <<"export">>}) ->
    #{<<"format">> := Format} = Arg,
    {
        fun() ->
            track_composed:export(Format)
        end,
        fun(Either) ->
            case {either:is_right(Either), either:extract(Either)} of
                {true, Data} -> response:ok_response(Data);
                {false, {throw, {error, {unknown_format, Format}}}} ->
                    response:error_response(
                        unknown_format,
                        %% TODO вынести в отдельную функцию
                        %% TODO надо написать опасный characters_to_binary, чтобы eqwalizer перестал триггериться
                        unicode:characters_to_binary([
                            ~"No translator for ", ~"\"", Format, ~"\"", ~" ", ~"format."
                        ])
                    );
                _ -> nomatch
            end
        end
    };
route(Arg = #{request := <<"import">>}) ->
    #{<<"data">> := Data, <<"format">> := Format} = Arg,
    {
        fun() ->
            track_composed:import(Data, Format)
        end,
        fun(Either) ->
            case {either:is_right(Either), either:extract(Either)} of
                {true, ok} ->
                    response:ok_response(Data);
                {false, {throw, {error, Msg}}} when is_binary(Msg) ->
                    response:error_response(bad_import, Msg);
                {false, {throw, {error, {import, Msg}}}} ->
                    response:error_response(import_error, Msg);
                {false, {throw, {error, {unknown_format, Format}}}} ->
                    response:error_response(
                        unknown_format,
                        %% TODO вынести в отдельную функцию
                        unicode:characters_to_binary([
                            ~"No translator for ", ~"\"", Format, ~"\"", ~" ", ~"format."
                        ])
                    );
                {false, {throw, {error, {invalid, ErrorList}}}} ->
                    ErrorList2 =
                        lists:map(
                            fun({TrackID, ValidateErr}) ->
                                [
                                    ~"Track:", ~" ", erlang:integer_to_binary(TrackID), ~"\n",
                                    io_lib:format("~p\n", [ValidateErr])
                                ]
                            end,
                            ErrorList
                        ),
                    response:error_response(
                        invalid,
                        unicode:characters_to_binary([~"Validation error:\n" | ErrorList2])
                    );
                {false, {throw, {error, {activities, not_found}}}} ->
                    response:error_response(
                        activities,
                        ~"Activities DB not found. Impossible to import."
                    );
                _V ->
                    nomatch
            end
        end
    };
route(Req = #{request := ~"begin_track"}) ->
    {
        fun() ->
            #{
                ~"project_id" := ProjectID,
                ~"activity_desc" := ActivityDesc,
                ~"task" := Task,
                ~"desc" := Desc
            } = Req,
            track_composed:begin_track(ProjectID, ActivityDesc, Task, Desc)
        end,
        fun(Either) ->
            FormatValidateErr =
                fun(Err) ->
                    case Err of
                        {error, {project_id, ProjectID, Msg}} ->
                            unicode:characters_to_binary([
                                ~"Validation.",
                                ~"ProjectID: ", io_lib:format("~p", [ProjectID]), ~". ",
                                Msg
                            ]);
                        {error, {activity, ActivityID, Msg}} ->
                            unicode:characters_to_binary([
                                ~"Validation.",
                                ~"ActivityID: ", io_lib:format("~p", [ActivityID]), ~". ",
                                Msg
                            ]);
                        {error, {task, Task, Msg}, _AnotherError} ->
                            unicode:characters_to_binary([
                                ~"Validation.",
                                ~"Task: ", io_lib:format("~p", [Task]), ~". ",
                                Msg
                            ]);
                        {error, {task, Task, Msg}} ->
                            unicode:characters_to_binary([
                                ~"Validation.",
                                ~"Task: ", io_lib:format("~p", [Task]), ~". ",
                                Msg
                            ]);
                        {error, {desc, Desc, Msg}} ->
                            unicode:characters_to_binary([
                                ~"Validation.",
                                ~"Desc: ", io_lib:format("~p", [Desc]), ~". ",
                                Msg
                            ])
                        end
                end,

            case {either:is_right(Either), either:extract(Either)} of
                {true, ok} ->
                    response:ok_response(ok);
                {false, {throw, {error, Msg}}} when is_binary(Msg) ->
                    response:error_response(begin_track, Msg);
                {false, {throw, ErrorList}} when is_list(ErrorList) ->
                    response:error_response(
                        begin_track,
                        unicode:characters_to_binary(
                            lists:join(
                                ~"\n",
                                lists:map(FormatValidateErr, ErrorList)
                            )
                        )
                    )
            end
        end
    };
route(#{request := ~"end_track_last"}) ->
    {
        fun() -> track_composed:end_track_last() end,
        fun(Either) ->
            case {either:is_right(Either), either:extract(Either)} of
                {true, ok} ->
                    response:ok_response(ok);
                {false, {throw, {error, Msg}}} ->
                    response:error_response(end_track_last, Msg)
            end
        end
    };
route(#{request := ~"push_to_redmine"}) ->
    {
        fun() -> track_composed:push_to_redmine() end,
        fun(_) -> nomatch end
    };
route(_UnknownReq) ->
    ?LOG_ERROR("Unkown Req:~p", [_UnknownReq]),
    {
        fun() -> ok end,
        fun(_) -> response:error_response(no_route, <<"Unknown request">>) end
    }.

