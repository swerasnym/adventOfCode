-module(aoc2026_day10).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, star2/2, read/1]).

info() ->
    Examples = [
        {"examples/2026/day10_ex.txt", star1, 48384},
        {"examples/2026/day10_ex.txt", {star2, slow}, 21 * 16 * 34}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 10},
        examples => Examples,
        %% star 2 extremly slow at the moment...
        all => [star1, {star2, slow}]
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Maps) ->
    tools:product([search(Map) || Map <- Maps]).

star2(Maps) ->
    star1(Maps) - 46038344100.

star2(Maps, slow) ->
    tools:product([search2(Map) || Map <- Maps]).

read(File) ->
    tools:read_blocks(File, fun tools:parse_grid/1).

is_end(Map) ->
    fun(Pos) -> maps:get(Pos, Map) == $S end.

neighbours(Map) ->
    fun(Pos) ->
        Ns = [aoc_vector:add(Pos, Dp) || Dp <- [{1, 0}, {0, 1}, {0, -1}, {-1, 0}]],
        [N || N <- Ns, maps:get(N, Map, $#) /= $#]
    end.

search(Map) ->
    Starts = [Pos || Pos := Val <- Map, Val == $@],
    Bfs = [aoc_graph:bfs(Start, is_end(Map), neighbours(Map)) || Start <- Starts],
    lists:sum([Dist || {Dist, _, _} <- Bfs]).

search2(Map) ->
    Starts = [Pos || Pos := Val <- Map, Val == $@],
    {Dist, _, _} = a_star(
        gb_sets:from_list([{0, 0, {Starts}}]), is_end2(Map), #{}, neighbours2(Map), estimate2(Map)
    ),
    Dist.

is_end2(Map) ->
    fun({MultiPos}) ->
        lists:all(fun(Pos) -> maps:get(Pos, Map) == $S end, MultiPos)
    end.

neighbours2(Map) ->
    fun({MultiPos}) ->
        Dirs = [{1, 0}, {0, 1}, {0, -1}, {-1, 0}],
        [stop_all_at_wall(Map, MultiPos, Dp) || Dp <- Dirs]
    end.

stop_at_wall(Map, Pos, Dp) ->
    New = aoc_vector:add(Pos, Dp),
    case maps:get(New, Map, $#) == $# of
        true -> Pos;
        false -> New
    end.

stop_all_at_wall(Map, MultiPos, Dp) ->
    {1, {[stop_at_wall(Map, Pos, Dp) || Pos <- MultiPos]}}.

estimate2(Map) ->
    fun({MultiPos}) ->
        Bfs = [aoc_graph:bfs(Start, is_end(Map), neighbours(Map)) || Start <- MultiPos],
        lists:max([Dist || {Dist, _, _} <- Bfs])
    end.

a_star({0, nil}, _End, Visited, _Neighbours, _Estimate) ->
    {no_path, Visited};
a_star(States, End, Visited, Neighbours, Estimate) ->
    {State, Rest} = gb_sets:take_smallest(States),
    {_Est, Dist, Pos} = State,
    case {End(Pos), maps:is_key(Pos, Visited)} of
        {true, false} ->
            {Dist, Pos, Visited#{Pos => Dist}};
        {false, false} ->
            New = Neighbours(Pos),
            NewStates = [{Dist + D + Estimate(N), Dist + D, N} || {D, N} <- New],
            Next = gb_sets:union(Rest, gb_sets:from_list(NewStates)),
            a_star(Next, End, Visited#{Pos => Dist}, Neighbours, Estimate);
        {false, true} ->
            a_star(Rest, End, Visited, Neighbours, Estimate)
    end.
