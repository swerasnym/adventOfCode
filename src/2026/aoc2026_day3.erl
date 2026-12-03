-module(aoc2026_day3).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day3_ex.txt", star1, 5},
        {"examples/2026/day3_ex.txt", star2, 6}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 3},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Map) ->
    Trees = [Pos || Pos := $# <- Map],
    Squares = get_squares(Trees, Map),
    length(Squares).

star2(Map) ->
    Trees = [Pos || Pos := $# <- Map],
    Squares = get_squares2(Trees, Map),
    length(Squares).

read(File) ->
    tools:read_grid(File).

get_squares(Trees, Map) ->
    [{P1, P2} || P1 <- Trees, P2 <- Trees, is_square(P1, P2, Map)].

is_square({X, Y1}, {X, Y2}, Map) when Y1 < Y2 ->
    D = Y2 - Y1,
    maps:get({X + D, Y1}, Map, $.) =:= $# andalso maps:get({X + D, Y2}, Map, $.) =:= $#;
is_square(_, _, _) ->
    false.

get_squares2(Trees, Map) ->
    Possible = [is_square2(P1, P2, Map) || P1 <- Trees, P2 <- Trees, P1 > P2],
    Squares = [Sq || Sq <- Possible, Sq /= none],
    lists:usort(Squares).

is_square2(P1, P2, Map) ->
    {Dx, Dy} = aoc_vector:sub(P1, P2),
    P3 = aoc_vector:add(P1, {Dy, -Dx}),
    P4 = aoc_vector:add(P2, {Dy, -Dx}),
    case maps:get(P3, Map, $.) =:= $# andalso maps:get(P4, Map, $.) =:= $# of
        true ->
            lists:sort([P1, P2, P3, P4]);
        false ->
            none
    end.
