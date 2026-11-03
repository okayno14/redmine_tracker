-module(track_translator_strategy).

-export([make/1]).

-spec make(Format :: unicode:unicode_binary()) ->
    either:either(
        {error, unknown_format},
        track_translator:track_translator()
    ).
make(<<"csv">>) ->
    either:right(track_csv:make());
make(_) ->
    either:left({error, unknown_format}).



