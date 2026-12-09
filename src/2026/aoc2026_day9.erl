-module(aoc2026_day9).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day9_ex.txt", star1, 290521},
        {"examples/2026/day9_ex2.txt", star1, 50104},
        {"examples/2026/day9_ex3.txt", star1, 1853455},
        {"examples/2026/day9_ex4.txt", star1, 1853455},
        {"examples/2026/day9_ex.txt", star2, unknown}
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
    tools:print_grid(Board1),
    lists:sum([time(Pos, Symbol) || Pos := Symbol <- Board1]).

star2(Data) ->
    Data,
    unknown.

read(File) ->
    tools:read_grid(File).

add_obvious_traces(Board) ->
    % tools:print_grid(Board),
    %  io:format("~n~n"),
    New = #{Pos => N || Pos := Symbol <- Board, Symbol == $., N <- [obvious(Board, Pos)], N /= $.},
    case maps:size(New) of
        0 ->
            Board;
        _ ->
            add_obvious_traces(maps:merge(Board, New))
    end.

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
    case [connection(Board, Pos, Dir) || Dir <- [north, south, west, east]] of
        [obs, obs, A, B] when A /= obs, B /= obs -> $-;
        [obs, A, obs, B] when A /= obs, B /= obs -> $F;
        [obs, A, B, obs] when A /= obs, B /= obs -> $7;
        [A, obs, obs, B] when A /= obs, B /= obs -> $L;
        [A, obs, B, obs] when A /= obs, B /= obs -> $J;
        [A, B, obs, obs] when A /= obs, B /= obs -> $|;
        [trace, trace, A, B] when A /= trace, B /= trace -> $|;
        [trace, A, trace, B] when A /= trace, B /= trace -> $J;
        [trace, A, B, trace] when A /= trace, B /= trace -> $L;
        [A, trace, trace, B] when A /= trace, B /= trace -> $7;
        [A, trace, B, trace] when A /= trace, B /= trace -> $F;
        [A, B, trace, trace] when A /= trace, B /= trace -> $-;
        _ -> $.
    end.

move({X, Y}, north) ->
    {X, Y - 1};
move({X, Y}, south) ->
    {X, Y + 1};
move({X, Y}, east) ->
    {X + 1, Y};
move({X, Y}, west) ->
    {X - 1, Y}.

base_time($|) -> 2;
base_time($-) -> 3;
base_time($F) -> 5;
base_time($7) -> 7;
base_time($L) -> 11;
base_time($J) -> 13;
base_time($#) -> 0;
base_time($.) -> 0.

time({X, Y}, Symbol) -> (Y + 1 + X * 1000) * base_time(Symbol).
