-module(aoc2026_day8).
-behaviour(aoc_solution).

-export([run/0, run/2, star2/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day8_ex.txt", star1, "dceacbed"},
        {"examples/2026/day8_ex.txt", star2, "edebcaac"}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 8},
        all => [star1, star2, {star2, old}],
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
    First = Offset + Start,
    Last = First + Length - 1,
    [find_letter(Seed, Pos) || Pos <- lists:seq(First, Last)].

star2([Seed, Start, Length], old) ->
    Offset = 100000000000000,
    First = Offset + Start,
    Last = First + Length - 1,
    Flips = generate_flips(1, length(Seed), Start + Length + Offset, []),
    [find_letter(Seed, Pos, Flips) || Pos <- lists:seq(First, Last)].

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

find_letter(Seed, Pos) ->
    lists:nth(find_pos(length(Seed), Pos), Seed).

find_pos(S, Pos) when Pos =< S ->
    Pos;
find_pos(S, Pos) ->
    {F, N} = get_fn(S, Pos),
    DPos = Pos - F,
    find_pos(S, 2 * N - DPos + 1).

get_fn(S, Pos) ->
    N0 = erlang:trunc(math:sqrt(2 * Pos)),
    get_fn(S, N0, Pos).

get_fn(S, N, Pos) ->
    F = (N * (N + 1)) div 2 + S + 1,
    case {F =< Pos, Pos < F + N + 1} of
        {true, true} -> {F, N};
        {true, false} -> get_fn(S, N + 1, Pos);
        {false, true} -> get_fn(S, N - 1, Pos)
    end.

%% old
generate_flips(_N, Length, Stop, Out) when Length > Stop ->
    Out;
generate_flips(N, Length, Stop, Out) ->
    generate_flips(N + 1, Length + N, Stop, [{N, Length + 1} | Out]).

find_letter(Seed, Pos, []) ->
    [L] = lists:sublist(Seed, Pos, 1),
    io:format("-- ~p : ~c ~n", [Pos, L]),
    L;
find_letter(Seed, Pos, [{_, F} | Flips]) when Pos < F ->
    find_letter(Seed, Pos, Flips);
find_letter(Seed, Pos, [{N, F} | Flips]) ->
    DPos = Pos - F,
    io:format("Pos: ~p F: ~p, N: ~p, DPos: ~p~n", [Pos, F, N, DPos]),
    find_letter(Seed, 2 * N - DPos - 1, Flips).
