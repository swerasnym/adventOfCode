-module(aoc2026_day8).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day8_ex.txt", star1, "dceacbed"},
        {"examples/2026/day8_ex.txt", star2, "edebcaac"}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 8},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1([Seed, Start, Length]) ->
    generate_password(Seed, Start, Length).

star2([Seed, Start, Length]) ->
    Offset = 100000000000000,
    Flips = generate_flips(1, length(Seed), Start + Length + Offset, []),
    length(Flips),
    [
        find_letter(Seed, Pos, Flips)
     || Pos <- lists:seq(Offset + Start, Offset + Start + Length - 1)
    ].

read(File) ->
    tools:parse_format(
        tools:read_string(File), "Seed: ~s\nPassword start: ~d\nPassword length: ~d"
    ).

generate_password(Seed, Start, Length) ->
    {_, Seed1} = extend_seed(1, Seed, Start + Length),
    lists:sublist(Seed1, Start, Length).

extend_seed(N, Seed, Stop) when length(Seed) > Stop ->
    {N, Seed};
extend_seed(N, Seed, Stop) ->
    Sub = lists:sublist(Seed, N, N),
    extend_seed(N + 1, Seed ++ lists:reverse(Sub), Stop).

generate_flips(_N, Length, Stop, Out) when Length > Stop ->
    Out;
generate_flips(N, Length, Stop, Out) ->
    generate_flips(N + 1, Length + N, Stop, [{N, Length + 1} | Out]).

find_letter(Seed, Pos, []) ->
    io:format("-- ~p ~n", [Pos]),
    [L] = lists:sublist(Seed, Pos, 1),
    L;
find_letter(Seed, Pos, [{_, F} | Flips]) when Pos < F ->
    find_letter(Seed, Pos, Flips);
find_letter(Seed, Pos, [{N, F} | Flips]) ->
    DPos = Pos - F,
    io:format("Pos: ~p F: ~p, N: ~p, DPos: ~p ~n", [Pos, F, N, DPos]),

    find_letter(Seed, 2 * N - DPos - 1, Flips).

% abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccd
%           ^^^^^^^^^^^                                       vvvvvvvvvvv
% abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
%          1         2         3         4         5         6         7
% 12345678901234567890123456789012345678901234567890123456789012345678901
