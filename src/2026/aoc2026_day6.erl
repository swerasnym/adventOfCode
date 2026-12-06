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

star1(Map) ->
    {Center, _} = find_center(Map),
    Center.

star2(Map) ->
    star2(Map, {2026, #{1 => {47, 30}, 2 => {29, 59}, 3 => {56, 35}}}).

star2(Map, {Wanted, KnownPos}) ->
    PossibleCorners = locate_corners(Map, KnownPos),
    [{X, Y}] = lists:usort(lists:flatten([find_pos(Map, Wanted, K) || K <- PossibleCorners])),
    tools:format_string("~p,~p", [X, Y]).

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
    io:format("Edges: ~p, Middle: ~p~n", [length(Edges), length(Middle)]),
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

find_pos(Map, Wanted, Known) ->
    {{Xmin, Xmax}, {Ymin, Ymax}} = tools:min_max_grid(#{V => K || K := V <- Known}),
    Side = erlang:trunc(math:sqrt(maps:size(Map) - 1)),
    Dx = Side - (Xmax - Xmin),
    Dy = Side - (Ymax - Ymin),
    io:format("Wanted: ~p Side: ~p Dx: ~p Dy: ~p ~n", [Wanted, Side, Dx, Dy]),

    KnownIds = maps:keys(Known),
    Distances = [dist(ID, Wanted, Map) || ID <- KnownIds],
    [
        {X, Y}
     || X <- lists:seq(Xmin - Dx, Xmax + Dx),
        Y <- lists:seq(Ymin - Dx, Ymax + Dx),
        Distances == [manhattan(maps:get(ID, Known), {X, Y}) || ID <- KnownIds]
    ].

manhattan({X1, Y1}, {X2, Y2}) -> abs(X1 - X2) + abs(Y1 - Y2).

locate_corners(Map, Known) ->
    Corner = [K || K := V <- Map, length(V) == 2],
    [C1 | Rest] = Corner,
    [{D, C2}, {D, C3}, {_D2, C4}] = lists:sort([{dist(C1, R, Map), R} || R <- Rest]),
    PosC1 = find_pos(Map, C1, Known),
    PosC2 = find_pos(Map, C2, Known),
    PosC3 = find_pos(Map, C3, Known),
    PosC4 = find_pos(Map, C4, Known),

    P1P2 = [
        {P1, P2}
     || {X1, Y1} = P1 <- PosC1,
        {X2, Y2} = P2 <- PosC2,
        X1 == X2 orelse Y1 == Y2,
        manhattan(P1, P2) == D
    ],
    P1P3 = [
        {P1, P3}
     || {X1, Y1} = P1 <- PosC1,
        {X3, Y3} = P3 <- PosC3,
        X1 == X3 orelse Y1 == Y3,
        manhattan(P1, P3) == D
    ],
    P1P4 = [
        {P1, P4}
     || {X1, Y1} = P1 <- PosC1, {X4, Y4} = P4 <- PosC4, abs(X1 - X4) == D, abs(Y1 - Y4) == D
    ],
    [
        #{C1 => P1, C2 => P2, C3 => P3, C4 => P4}
     || {P1, P2} <- P1P2, {P13, P3} <- P1P3, {P14, P4} <- P1P4, P1 == P13, P1 == P14
    ].
