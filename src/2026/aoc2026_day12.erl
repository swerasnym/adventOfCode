-module(aoc2026_day12).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day12_ex.txt", star1, 19472200}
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
    {_, _, Mun} = hd(Rooms),
    {Dim, Dim} = lists:max(maps:keys(Mun)),
    MundaneC = #{R => mundane_cost(M) || {R, _, M} <- Rooms},
    Exp1 = #{R => expand(Req, MundaneC) || {R, Req, _} <- Rooms},
    Exp2 = #{R => expand(Req, Exp1) || {R, Req, _} <- Rooms},
    Exp3 = #{R => expand(Req, Exp2) || {R, Req, _} <- Rooms},
    Exp4 = #{R => expand(Req, Exp3) || {R, Req, _} <- Rooms},
    Exp5 = #{R => expand(Req, Exp4) || {R, Req, _} <- Rooms},
    Exp6 = #{R => expand(Req, Exp5) || {R, Req, _} <- Rooms},
    Exp7 = #{R => expand(Req, Exp6) || {R, Req, _} <- Rooms},
    Exp8 = #{R => expand(Req, Exp7) || {R, Req, _} <- Rooms},
    Exp9 = #{R => expand(Req, Exp8) || {R, Req, _} <- Rooms},

    lists:min([
        Dist - 1
     || [{0, _} | _] := Paths <- maps:get($T, Exp9),
        {{X, _}, _} := {Dist, _, _} <- Paths,
        X == Dim + 1
    ]).

star2(_) ->
    {done, "Delivered Supplies!"}.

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
    Entry = [[{Dim, Mid}], [{Mid, Dim}], [{Mid, 0}], [{0, Mid}]],
    ExitEntry = #{Door => E || Door <- Doors && E <- Entry},

    [$. = maps:get(Door, Mundane) || Door <- Doors],
    Unfiltered =
        #{
            [S] =>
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
    Edges = build_edges(Dim, Costs),
    Unfiltered = #{E => dijkstra(E, Recursive, Costs, Dim) || E <- lists:sort(Edges)},
    #{[Pos | SubPos] => N || {Pos, SubPos} := N <- Unfiltered, maps:size(N) /= 0}.

dijkstra(From, Recursive, Costs, Dim) ->
    {no_path, Visited} = aoc_graph:dijkstra(
        From, fun(_) -> false end, neighbours(Recursive, Costs)
    ),
    #{
        K => process_endpoint(V, K, Dim)
     || {P, _} = K := V <- Visited, not maps:is_key(P, Recursive)
    }.

build_edges(Dim, Costs) ->
    Entries = [E || _Room := M <- Costs, E := _ <- M],
    Raw = [
        [{{0, X}, west}, {{X, 0}, north}, {{X, Dim}, south}, {{Dim, X}, east}]
     || X <- lists:seq(0, Dim)
    ],
    [{E, S} || {E, Dir} <- lists:flatten(Raw), S <- find_sub_edges(Dir, Entries, Dim)].

find_sub_edges(Dir, Entries, Dim) ->
    case Dir of
        north -> [S || [{_, 0} | _] = S <- Entries];
        south -> [S || [{_, D} | _] = S <- Entries, D == Dim];
        east -> [S || [{D, _} | _] = S <- Entries, D == Dim];
        west -> [S || [{0, _} | _] = S <- Entries]
    end.

process_endpoint({Dist, _}, {{X, Y}, SubPos}, Dim) ->
    DP1 = Dim + 1,
    case {X, Y} of
        {-1, Y} -> {Dist, {-1, 0}, [{Dim, Y} | SubPos]};
        {X, -1} -> {Dist, {0, -1}, [{X, Dim} | SubPos]};
        {DP1, Y} -> {Dist, {1, 0}, [{0, Y} | SubPos]};
        {X, DP1} -> {Dist, {0, 1}, [{X, 0} | SubPos]}
    end.

neighbours(Map, CostsMaps) ->
    fun({Pos, SubPos}) ->
        Room = maps:get(Pos, Map, []),
        CostsMap = maps:get(Room, CostsMaps, #{}),
        Costs = maps:get(SubPos, CostsMap, #{}),
        [{Dist, {aoc_vector:add(Pos, Dp), SubPosN}} || _ := {Dist, Dp, SubPosN} <- Costs]
    end.
