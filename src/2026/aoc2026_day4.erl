-module(aoc2026_day4).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day4_ex.txt", star1, 16},
        {"examples/2026/day4_ex.txt", star2, 29},
        {"examples/2026/day4_ex2.txt", star2, 16}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 4},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Data) ->
    Matches = [find_match(String, 1) || String <- Data],
    Lengths = [length(M) || M <- Matches],
    lists:sum(Lengths).

star2(Data) ->
    Match = find_match(lists:flatten(Data), 1),
    io:format("~kp ~n", [Match]),
    length(Match).

read(File) ->
    tools:read_lines(File).

find_match(String, L) ->
    {Print, Str} = lists:split(L, String),
    case matches(Print, Str) of
        {true, Print1} -> Print1;
        false -> find_match(String, L + 1)
    end.

matches(Print, []) ->
    {true, Print};
matches(Print, Print) ->
    {true, Print};
matches(Print, String) ->
    case {length(Print), length(String)} of
        {P, S} when P =< S ->
            {HS, TS} = lists:split(P, String),
            case match_chars(Print, HS, []) of
                {true, Print1} -> matches(Print1, TS);
                false -> false
            end;
        {P, S} when P > S ->
            {HP, TP} = lists:split(S, Print),
            case match_chars(HP, String, []) of
                {true, HP1} -> {true, HP1 ++ TP};
                false -> false
            end
    end.

match_chars(Print, Print, Res) ->
    {true, lists:reverse(Res, Print)};
match_chars([A | Print], [A | String], Res) ->
    match_chars(Print, String, [A | Res]);
match_chars([$? | Print], [A | String], Res) ->
    match_chars(Print, String, [A | Res]);
match_chars([A | Print], [$? | String], Res) ->
    match_chars(Print, String, [A | Res]);
match_chars(_, _, _) ->
    false.
