-module(aoc2026_day6).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, star2/2, read/1]).

info() ->
    Examples = [
        {"examples/2026/day6_ex.txt", star1, 6},
        {"examples/2026/day6_ex.txt", {star2, {7, #{1 => {11, 20}, 2 => {10, 22}, 3 => {12, 20}}}},
            "12,22"}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 6},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Data) ->
    %  io:format("~lkp~n", [Data]),
    {Center, _} = find_center(Data),
    Center.

star2(Data) ->
    star2(Data, {2026, #{1 => {47, 30}, 2 => {29, 59}, 3 => {56, 35}}}).

star2(Data, {Wanted, KnownPos}) ->
    {Center, _} = find_center(Data),
    D1 = dist(1, Wanted, Data),
    D2 = dist(2, Wanted, Data),
    D3 = dist(3, Wanted, Data),
    find_pos([D1, D2, D3], KnownPos).

read(File) ->
    Raw = tools:read_lines(File, fun parse_connections/1),
    Map = maps:from_list(Raw),
    lists:foldl(fun add_edges/2, Map, Raw).

parse_connections(Line) ->
    {[Head], List} = tools:parse_format(Line, "~d-", rest),
    Connections = tools:parse_integers(List, ","),
    {Head, Connections}.

add_edges({From, Tos}, Map) ->
    New = #{T => lists:usort([From | maps:get(T, Map, [])]) || T <- Tos},
    maps:merge(Map, New).

del_edge({From, Tos}, Map) ->
    New = #{T => lists:delete(From, maps:get(T, Map, [])) || T <- Tos},
    maps:merge(Map, New).

find_center(Map) ->
    {Edges, Middle} = lists:partition(fun({_, L}) -> length(L) < 4 end, maps:to_list(Map)),
    io:format("~p, ~p~n", [length(Edges), length(Middle)]),
    case Middle of
        [E] ->
            E;
        [_, _ | _] ->
            Map1 = lists:foldl(fun del_edge/2, Map, Edges),
            Keys = [K || {K, _} <- Edges],
            find_center(maps:without(Keys, Map1))
    end.

dist(A, B, Map) ->
    Neighbours = fun(P) -> maps:get(P, Map) end,
    {Dist, B, _} = aoc_graph:bfs(A, B, Neighbours),
    Dist.

find_pos(Distances, Known) ->
    [
        {X, Y}
     || X <- lists:seq(-1000, 1000), Y <- lists:seq(-1000, 1000), matches(Distances, Known, {X, Y})
    ].

manhattan({X1, Y1}, {X2, Y2}) -> abs(X1 - X2) + abs(Y1 - Y2).

matches(Distances, Known, Pos) ->
    P1 = maps:get(1, Known),
    P2 = maps:get(2, Known),
    P3 = maps:get(3, Known),

    Distances == [manhattan(P1, Pos), manhattan(P2, Pos), manhattan(P3, Pos)].
