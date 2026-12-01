-module(aoc2026_day1).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day1_ex.txt", star1, 186276},
        {"examples/2026/day1_ex.txt", star2, 193050}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 1},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Data) ->
    Counts = tools:count(Data),
    CountList = tools:reverse_sort([{V, K} || K := V <- Counts]),
    Max = lists:sublist(CountList, 3),
    io:format("~p~n", [Max]),
    tools:product([K || {_, K} <- Max]).

star2(Data) ->
    Counts = tools:count(Data),
    CountList = lists:sort([{V, K} || K := V <- Counts]),
    Min = lists:sublist(CountList, 3),
    io:format("~p~n", [Min]),
    tools:product([K || {_, K} <- Min]).

read(File) ->
    tools:read_integers(File).
