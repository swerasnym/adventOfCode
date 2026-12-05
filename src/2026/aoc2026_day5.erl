-module(aoc2026_day5).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day5_ex.txt", star1, 4268},
        {"examples/2026/day5_ex.txt", star2, 35332647}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 5},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Buttons) ->
    Push = push_buttons([{0, 3, ""}], #{0 => "(no buttons pushed)"}, Buttons),
    maps:foreach(fun(K, V) -> io:format("~p: ~s~n", [K, V]) end, maps:iterator(Push, ordered)),

    %io:format("~kp~n", [Push]),
    lists:sum(maps:keys(Push)).

star2(Buttons) ->
    Push = push_buttons([{0, -1, ""}], #{0 => "(no buttons pushed)"}, Buttons),
    % io:format("~kp~n", [Push]),
    lists:sum(maps:keys(Push)).

read(File) ->
    String = tools:read_string(File),
    Buttons = string:split(String, " ", all),
    [{parse_button(B), B} || B <- Buttons].

parse_button("[oct]") -> oct;
parse_button("[bksp]") -> bksp;
parse_button("[*" ++ [D, $]]) -> {multiply, D - $0};
parse_button("[/" ++ [D, $]]) -> {divide, D - $0};
parse_button("[" ++ [D1, $-, $>, D2, $]]) -> {swap, [D1], [D2]};
parse_button("[" ++ [D, $]]) -> {append, D - $0}.

apply_button_press(Display, oct) ->
    erlang:list_to_integer(erlang:integer_to_list(Display, 8));
apply_button_press(Display, {append, D}) ->
    Display * 10 + D;
apply_button_press(Display, {multiply, D}) ->
    Display * D;
apply_button_press(Display, {divide, D}) ->
    Display div D;
apply_button_press(Display, {swap, A, B}) ->
    String = erlang:integer_to_list(Display),
    Replaced = string:replace(String, A, B, all),
    erlang:list_to_integer(lists:flatten(Replaced));
apply_button_press(Display, bksp) ->
    Display div 10.

push_buttons([{_, 0, _} | Rest], Results, Buttons) ->
    push_buttons(Rest, Results, Buttons);
push_buttons([{D, N, T} | Rest], Results, Buttons) ->
    Res = [{apply_button_press(D, B), Text} || {B, Text} <- Buttons],
    New = [{R, N - 1, T ++ Text} || {R, Text} <- Res, not maps:is_key(R, Results), R < 10000],
    NewResults = #{R => Text || {R, _, Text} <- New},
    push_buttons(Rest ++ New, maps:merge(Results, NewResults), Buttons);
push_buttons([], Results, _) ->
    Results.
