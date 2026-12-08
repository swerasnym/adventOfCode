-module(aoc2026_day7).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, star2/2, read/1]).

info() ->
    Examples = [
        {"examples/2026/day7_ex.txt", star1, "10185,13797"},
        {"examples/2026/day7_ex.txt", {star2, "SHOVEL"}, "10185,13797"}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 7},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Data) ->
    {Found, _Unknown} = find_pos(Data, #{}),
    [X, Y] = maps:get("SHOVEL", Found),
    tools:format_string("~p,~p", [X, Y]).

star2(Data) ->
    star2(Data, "X").

star2(Data, Want) ->
    Rows = [to_eqn(D) || D <- Data],
    {Known, _Rest} = aoc_vector:gaussian(Rows),
    [RX, RY] = maps:get(Want, Known),
    tools:format_string("~p,~p", [erlang:trunc(RX), erlang:trunc(RY)]).

read(File) ->
    tools:read_lines(File, fun parse_line/1).

parse_line(Line) ->
    Tokens = string:split(Line, " ", all),
    case Tokens of
        [X, "is", "at", Interval] -> {X, at, tools:parse_integers(Interval, ",")};
        [X, "is", Interval, "from", Y] -> {X, from, Y, tools:parse_integers(Interval, ",")};
        [X, "is", "between", Y, "and", Z] -> {X, between, Y, Z}
    end.

find_pos(Items, Found) ->
    case find_pos(Items, Found, []) of
        {Found0, Items} ->
            {Found0, Items};
        {Found0, ToProcess} ->
            io:format("Loop ~p ~n", [length(ToProcess)]),
            find_pos(ToProcess, Found0)
    end.

find_pos([], Found, Process) ->
    {Found, lists:reverse(Process)};
find_pos([Item | Items], Found, Process) ->
    case Item of
        {X, at, Pos} ->
            find_pos(Items, Found#{X => Pos}, Process);
        {X, from, Y, Pos} when is_map_key(Y, Found) ->
            YPos = maps:get(Y, Found),
            find_pos(Items, Found#{X => aoc_vector:add(YPos, Pos)}, Process);
        {X, from, Y, Pos} when is_map_key(X, Found) ->
            XPos = maps:get(X, Found),
            find_pos(Items, Found#{Y => aoc_vector:sub(XPos, Pos)}, Process);
        {X, between, Y, Z} when is_map_key(Y, Found), is_map_key(Z, Found) ->
            YPos = maps:get(Y, Found),
            ZPos = maps:get(Z, Found),
            XPos = aoc_vector:div_i(aoc_vector:add(YPos, ZPos), 2),
            find_pos(Items, Found#{X => XPos}, Process);
        {X, between, Y, Z} when is_map_key(Y, Found), is_map_key(X, Found) ->
            YPos = maps:get(Y, Found),
            XPos = maps:get(X, Found),
            ZPos = aoc_vector:sub(aoc_vector:mul(2, XPos), YPos),
            find_pos(Items, Found#{Z => ZPos}, Process);
        {X, between, Y, Z} when is_map_key(Z, Found), is_map_key(X, Found) ->
            ZPos = maps:get(Z, Found),
            XPos = maps:get(X, Found),
            YPos = aoc_vector:sub(aoc_vector:mul(2, XPos), ZPos),
            find_pos(Items, Found#{Y => YPos}, Process);
        _ ->
            %io:format("~p ~p", [Item, length(Items)]),
            find_pos(Items, Found, [Item | Process])
    end.

to_eqn({X, at, Pos}) -> {#{X => 1}, Pos};
to_eqn({X, from, Y, Pos}) -> {#{X => 1, Y => -1}, Pos};
to_eqn({X, between, Y, Z}) -> {#{X => 2, Y => -1, Z => -1}, [0, 0]}.
