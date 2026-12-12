-module(aoc2026_day12).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day12_ex.txt", star1, unknown},
        {"examples/2026/day12_ex.txt", star2, unknown}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 12},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Rooms) ->
    MundaneC = #{R => mundane_cost(M) || {R, _, M} <- Rooms},
    Exp = #{[R] => expand(Req, MundaneC) || {R, Req, _} <- Rooms},
    {MundaneC, Exp}.

star2(Data) ->
    Data,
    unknown.

read(File) ->
    [parse_room(R) || R <- tools:group(3, tools:read_blocks(File))].

parse_room({"\n" ++ Room, Grid1, Grid2}) ->
    parse_room({Room, Grid1, Grid2});
parse_room({"Room " ++ Room, Grid1, Grid2}) ->
    [$", C, $", $:] = Room,
    {C, tools:parse_grid(Grid1), tools:parse_grid(Grid2)}.

mundane_cost(Mundane) ->
    {Dim, Dim} = lists:max(maps:keys(Mundane)),
    Mid = Dim div 2,
    Doors = [{0, Mid}, {Mid, 0}, {Mid, Dim}, {Dim, Mid}],
    Dps = [{-1, 0}, {0, -1}, {0, 1}, {1, 0}],
    ExitDps = #{Door => Dp || Door <- Doors && Dp <- Dps},
    Entry = [{Dim, Mid}, {Mid, Dim}, {Mid, 0}, {0, Mid}],
    ExitEntry = #{Door => E || Door <- Doors && E <- Entry},

    [$. = maps:get(Door, Mundane) || Door <- Doors],
    Unfiltered =
        #{
            S =>
                #{
                    E => {Dist + 1, maps:get(E, ExitDps), maps:get(E, ExitEntry)}
                 || E <- Doors, S /= E, Dist <- bfs(S, E, neighbours(Mundane)), Dist /= none
                }
         || S <- Doors
        },
    #{S => N || S := N <- Unfiltered, maps:size(N) /= 0}.

neighbours(Map) ->
    fun(Pos) ->
        Ns = [aoc_vector:add(Pos, Dp) || Dp <- [{1, 0}, {0, 1}, {0, -1}, {-1, 0}]],
        [N || N <- Ns, maps:get(N, Map, $#) /= $#]
    end.

bfs(Start, End, Neighbours) ->
    case aoc_graph:bfs(Start, End, Neighbours) of
        {Dist, _, _} -> [Dist];
        {no_path, _} -> [none]
    end.

expand(Recursive, Costs) ->
    {Dim, Dim} = lists:max(maps:keys(Recursive)),
    Mid = Dim div 2,
    tools:print_grid(Recursive),
    Edges = [{{0, X}, {0, Mid}}, {{X,0} ,{Mid, 0}}, {{X,Dim}, {Mid, Dim}}, {{Dim, X},{Dim, Mid}}  || X <- lists:seq(0, Dim)],
    #{E => dijkstra(E, Recursive, Costs, Edges) || E <- lists:sort(Edges)}.

dijkstra({Pos, _} = From, Recursive, Costs, Edges) ->
    io:format("----~p~n", [From]),
    {no_path, Visited} = aoc_graph:dijkstra(
        From, fun(_) -> false end, neighbours(Recursive, Costs)
    ),
    Res = #{K => V || {P, _} = K := V <- Visited, not maps:is_key(P, Recursive)},
    io:format("~p~n~n", [Res]),

    Res.

neighbours(Map, CostsMaps) ->
    fun({Pos, SubPos}) ->
        Room = maps:get(Pos, Map, []),
        CostsMap = maps:get(Room, CostsMaps, #{}),
        Costs = maps:get(SubPos, CostsMap, #{}),
        N = [{Dist, {aoc_vector:add(Pos, Dp), SubPosN}} || _ := {Dist, Dp, SubPosN} <- Costs],
        io:format("~s: ~p ~p : ~p~n", [[Room], Pos, SubPos, N]),
        N
    end.

% trivial_costs(Map) ->
%     Keys = maps:keys(Map),
%     #{{K1, K2} => 1 || K1 <- Keys, K2 <- Keys}.

% calculate_cost(Start, End, Map, Costs) ->
%     {Dist, _, _} = aoc_graph:dijkstra(Start, End, neighbours(Map, Costs)),
%     Dist.


% move(Pos, $^) -> aoc_vector:add(Pos, {0, -1});
% move(Pos, $v) -> aoc_vector:add(Pos, {0, 1});
% move(Pos, $>) -> aoc_vector:add(Pos, {1, 0});
% move(Pos, $<) -> aoc_vector:add(Pos, {-1, 0}).



% ##.## ##.## ##.## ##.## ##.##
% ###.# #..## ##..# ##..# ###.#
% ..#.. ..#.. ..#.. ..#.. ..#..
% #.### ##..# #..## #..## #.###
% ##.## ##.## ##.## ##.## ##.##
%
% ##.## ##.## ##.## ##.## ##.##
% #..## ###.# #..## ###.# ##..#
% ..#.. ..#.. ..#.. ..#.. ..#..
% ##..# #.### ##..# #.### #..##
% ##.## ##.## ##.## ##.## ##.##
%
% ##.## ##.## ##.## ##.## ##.##
% ##..# ##..# ##..# #..## ##..#
% SO#OO OO#OO OO#.. ..#OO OO#OO
% #OOO# #OOO# #OO## ##OO# #OOO#
% ##.## ##.## ##O## ##O## ##.##
%
% ##.## ##.## ##O## ##O## ##.##
% ##..# ##..# ##OO# #OO## ###.#
% ..#.. ..#.. ..#OO OO#.. ..#..
% #..## #..## #..## ##..# #.###
% ##.## ##.## ##.## ##.## ##.##
%
% ##.## ##.## ##.## ##.## ##.##
% ###.# ###.# ##..# ###.# ##..#
% ..#.. ..#.. ..#.. ..#.. ..#..
% #.### #.### #..## #.### #..##
% ##.## ##.## ##.## ##.## ##.##
