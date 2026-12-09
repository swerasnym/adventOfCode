-module(aoc2026_day9).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day9_ex.txt", star1, 290521},
        {"examples/2026/day9_ex.txt", star2, 662985},
        {"examples/2026/day9_ex2.txt", star1, 50104},
        {"examples/2026/day9_ex2.txt", star2, 50104},
        {"examples/2026/day9_ex3.txt", star1, 1853455},
        {"examples/2026/day9_ex3.txt", star2, 2663193},
        {"examples/2026/day9_ex4.txt", star1, 1853455},
        {"examples/2026/day9_ex5.txt", star2, 319393}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 9},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Board) ->
    Board1 = add_obvious_traces(Board),
    print(Board1),
    lists:sum([time(Pos, Symbol) || Pos := Symbol <- Board1]).

star2(Board) ->
    {ok, Board2} = add_traces(Board),
    print(Board2),
    lists:sum([time(Pos, Symbol) || Pos := Symbol <- Board2]).

read(File) ->
    tools:read_grid(File).

print(Grid) ->
    Replaced = tools:replace(Grid, #{F => T || F <- "#.7FLJ-|" && T <- "░𜹍┓┏┗┛━┃"}),
    tools:print_grid(Replaced).

base_time($|) -> 2;
base_time($-) -> 3;
base_time($F) -> 5;
base_time($7) -> 7;
base_time($L) -> 11;
base_time($J) -> 13;
base_time($#) -> 0;
base_time($.) -> 0.

time({X, Y}, Symbol) -> (Y + 1 + X * 1000) * base_time(Symbol).

add_obvious_traces(Board) ->
    New = #{Pos => N || Pos := Symbol <- Board, Symbol == $., N <- [obvious(Board, Pos)], N /= $.},
    case maps:size(New) of
        0 ->
            Board;
        _ ->
            add_obvious_traces(maps:merge(Board, New))
    end.

add_traces(Board1) ->
    Open = [Pos || Pos := Symbol <- Board1, Symbol == $.],
    NonBlocked = [Pos || Pos := Symbol <- Board1, Symbol /= $#],
    add_traces(Board1, length(NonBlocked), Open, [], false).

add_traces(Board, L, [], [], _) ->
    [{Pos, Symbol} | _] = [{K, V} || K := V <- Board, V /= $#],
    {[D1, D2], _} = connects_blocks(Symbol),
    case is_incomplete_loop(Board, L, move(Pos, D2), D1, move(Pos, D1), 2) of
        true -> {incomplete, Board};
        false -> {ok, Board}
    end;
add_traces(Board, L, [], Left, false) ->
    add_traces_branch(Board, L, Left, []);
add_traces(Board, L, [], Left, true) ->
    add_traces(Board, L, lists:reverse(Left), [], false);
add_traces(Board, L, [Pos | Rest], Left, Updated) when map_get(Pos, Board) == $. ->
    Connections = connections(Board, Pos),
    Update =
        case tools:count(trace, Connections) of
            1 -> non_obvious(Connections, Board, L, Pos);
            _ -> obvious(Board, Pos)
        end,
    case Update of
        $. -> add_traces(Board, L, Rest, [Pos | Left], Updated);
        S -> add_traces(Board#{Pos => S}, L, Rest, Left, true)
    end.

add_traces_branch(Board, _, [], Empty) ->
    {error, {no_branch_point, Board, Empty}};
add_traces_branch(Board, L, [Pos | Rest], Empty) ->
    Connections = connections(Board, Pos),
    case tools:count(trace, Connections) of
        1 ->
            {StartDir, Ends, Symbols} = loop_start_ends(Connections),

            NewBoards =
                [
                    Board#{Pos => S}
                 || End <- Ends && S <- Symbols,
                    maps:get(End, Connections) /= obs,
                    not is_incomplete_loop(
                        Board, L, move(Pos, End), StartDir, move(Pos, StartDir), 2
                    )
                ],
            branch(NewBoards, L, Rest ++ Empty);
        _ ->
            add_traces_branch(Board, L, Rest, [Pos | Empty])
    end.

branch([], _, _) ->
    {error, branch_failed};
branch([Board | Rest], L, Open) ->
    io:format("Branch: ~p ~p~n", [1 + length(Rest), length(Open)]),
    print(Board),
    case add_traces(Board, L, Open, [], false) of
        {ok, BoardOut} -> {ok, BoardOut};
        _ -> branch(Rest, L, Open)
    end.

connections(Board, Pos) ->
    #{Dir => connection(Board, Pos, Dir) || Dir <- [north, south, east, west]}.

connection(Board, Pos, north) ->
    case maps:get(move(Pos, north), Board, $#) of
        $# -> obs;
        $L -> obs;
        $J -> obs;
        $- -> obs;
        $. -> dmg;
        _ -> trace
    end;
connection(Board, Pos, south) ->
    case maps:get(move(Pos, south), Board, $#) of
        $# -> obs;
        $7 -> obs;
        $F -> obs;
        $- -> obs;
        $. -> dmg;
        _ -> trace
    end;
connection(Board, Pos, west) ->
    case maps:get(move(Pos, west), Board, $#) of
        $# -> obs;
        $7 -> obs;
        $J -> obs;
        $| -> obs;
        $. -> dmg;
        _ -> trace
    end;
connection(Board, Pos, east) ->
    case maps:get(move(Pos, east), Board, $#) of
        $# -> obs;
        $F -> obs;
        $L -> obs;
        $| -> obs;
        $. -> dmg;
        _ -> trace
    end.

obvious(Board, Pos) ->
    obvious(connections(Board, Pos)).

obvious(#{north := trace, south := trace}) -> $|;
obvious(#{north := trace, east := trace}) -> $L;
obvious(#{north := trace, west := trace}) -> $J;
obvious(#{south := trace, east := trace}) -> $F;
obvious(#{south := trace, west := trace}) -> $7;
obvious(#{east := trace, west := trace}) -> $-;
obvious(#{north := obs, south := obs}) -> $-;
obvious(#{north := obs, east := obs}) -> $7;
obvious(#{north := obs, west := obs}) -> $F;
obvious(#{south := obs, east := obs}) -> $J;
obvious(#{south := obs, west := obs}) -> $L;
obvious(#{east := obs, west := obs}) -> $|;
obvious(_) -> $..

non_obvious(Connections, Board, L, Pos) ->
    {StartDir, Ends, _} = loop_start_ends(Connections),

    HiddenObstructions =
        #{
            End => obs
         || End <- Ends,
            maps:get(End, Connections) /= obs,
            is_incomplete_loop(Board, L, move(Pos, End), StartDir, move(Pos, StartDir), 2)
        },
    obvious(maps:merge(Connections, HiddenObstructions)).

loop_start_ends(#{north := trace}) -> {north, [south, east, west], "|LJ"};
loop_start_ends(#{south := trace}) -> {south, [north, east, west], "|F7"};
loop_start_ends(#{east := trace}) -> {east, [north, south, west], "LF-"};
loop_start_ends(#{west := trace}) -> {west, [north, south, east], "J7-"}.

is_incomplete_loop(_, L, End, _, End, N) ->
    N < L;
is_incomplete_loop(Board, L, End, Dir, Pos, N) ->
    case maps:get(Pos, Board) of
        $. ->
            false;
        Symbol ->
            {Exits, _} = connects_blocks(Symbol),
            [NewDir] = Exits -- opposite(Dir),
            is_incomplete_loop(Board, L, End, NewDir, move(Pos, NewDir), N + 1)
    end.

connects_blocks($|) -> {[north, south], [east, west]};
connects_blocks($L) -> {[north, east], [south, west]};
connects_blocks($J) -> {[north, west], [south, east]};
connects_blocks($F) -> {[south, east], [north, west]};
connects_blocks($7) -> {[south, west], [north, east]};
connects_blocks($-) -> {[east, west], [north, south]}.

move({X, Y}, north) -> {X, Y - 1};
move({X, Y}, south) -> {X, Y + 1};
move({X, Y}, east) -> {X + 1, Y};
move({X, Y}, west) -> {X - 1, Y}.

opposite(north) -> [south];
opposite(south) -> [north];
opposite(east) -> [west];
opposite(west) -> [east].
