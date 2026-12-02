-module(aoc2026_day2).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
    {{data, "obbvb"}, star1, 16},
    {{data, "roygbv"}, star1, 11},
    {{data, "vbgyor"}, star1, 30},
    {{data, "vvvvvv"}, star1, 35},
    {{data, "rrbbyy"}, star1, 32},
    {{data, "rybryb"}, star2, 32}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 2},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Data) ->
    waypoint(0, $r, Data).


star2(Data) ->
    Counts = tools:count(Data),
    Sequence = rearrange(Counts, "rvbgyo", []),
    io:format("~p -> ~p ~n", [Data, Sequence]),
    waypoint(0, $r, Sequence).


read(File) ->
    tools:read_string(File).

%pattern roygbv repeats
val($r) -> 0;
val($o) -> 1;
val($y) -> 2;
val($g) -> 3;
val($b) -> 4;
val($v) -> 5.

waypoint(Pos, _,  []) ->
    Pos;
waypoint(Pos, Color, [Next | Rest]) ->
    waypoint(Pos + dist(Color, Next), Next, Rest).

dist(C, C) ->
    6;
dist(Cs, Ce) ->
    case val(Ce) - val(Cs) of
        N when N > 0 -> N;
        N when N < 0 -> N + 6
    end.


rearrange(_Counts, [], Output) ->
    Output;
rearrange(Counts, [Color | Rest], Output) ->
    rearrange(Counts, Rest,  Output ++ lists:duplicate(maps:get(Color, Counts, 0), Color)).