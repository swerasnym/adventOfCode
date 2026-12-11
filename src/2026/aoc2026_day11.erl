-module(aoc2026_day11).
-behaviour(aoc_solution).

-export([run/0, run/2]).

%% callbacks
-export([info/0, star1/1, star2/1, read/1]).

info() ->
    Examples = [
        {"examples/2026/day11_ex.txt", star1, 3545},
        {"examples/2026/day11_ex.txt", star2, 40}
    ],

    maps:merge(aoc_solution:default_info(), #{
        problem => {2026, 11},
        examples => Examples
    }).

run() ->
    aoc_solution:run(?MODULE).

run(StarOrStars, FileOrData) ->
    aoc_solution:run(?MODULE, StarOrStars, FileOrData).

star1(Program) ->
    lists:foldl(fun run_line/2, 2026, Program).

star2(Program) ->
    Intervals =
        lists:foldl(fun run_intervals/2, [{{neg_inf, inf}, 1}], Program),
    Ends = [Count || {End, Count} <- Intervals, contains_2026(End)],
    lists:sum(Ends).

read(File) ->
    tools:read_lines(File, fun parse_line/1).
parse_line("acc = " ++ Input) ->
    case string:split(Input, " ", all) of
        ["acc", "+" = Op, Num | Rest] ->
            {{acc, Op, erlang:list_to_integer(Num)}, parse_optional(Rest)};
        [Num, "-" = Op, "acc" | Rest] ->
            {{erlang:list_to_integer(Num), Op, acc}, parse_optional(Rest)}
    end.

parse_optional([]) -> true;
parse_optional(["if", "acc", Op, Num]) -> {acc, Op, erlang:list_to_integer(Num)}.

run_line({Func, When}, Acc) ->
    io:format("~p ~p ~p ~n", [Func, When, Acc]),
    case run_operator(When, Acc) of
        true -> run_operator(Func, Acc);
        false -> Acc
    end.

run_intervals(Op, Intervals) ->
    io:format("~p ~p~n", [Op, length(Intervals)]),

    Flat = lists:flatten([run_interval(Op, I) || I <- Intervals]),
    combine(lists:sort(Flat), []).

run_interval({Func, true}, {{AccMin, AccMax}, C}) ->
    %  io:format("A: ~p ~p ~p ~p", [Func, true, Orig, {AccMin, AccMax}]),
    Res = [{sort({run_operator(Func, AccMin), run_operator(Func, AccMax)}), C}],
    %   io:format("->~p ~n", [Res]),
    Res;
run_interval({Func, {acc, Op, Num} = When}, {{AccMin, AccMax}, C}) ->
    %  io:format("B: ~p ~p ~p ~p", [Func, When, Orig, {AccMin, AccMax}]),
    Res =
        case {run_operator(When, AccMin), run_operator(When, AccMax)} of
            {true, true} ->
                %   io:format(" A "),
                [{sort({run_operator(Func, AccMin), run_operator(Func, AccMax)}), C}];
            {false, false} ->
                % io:format(" B "),
                [{{AccMin, AccMax}, C}];
            {true, false} when Op == "<" ->
                % io:format(" C "),

                [
                    {
                        sort({
                            run_operator(Func, AccMin), run_operator(Func, Num - 1)
                        }),
                        C
                    },
                    {{Num, AccMax}, C}
                ];
            {false, true} when Op == ">" ->
                [
                    {{AccMin, Num}, C},
                    {
                        sort({
                            run_operator(Func, Num + 1), run_operator(Func, AccMax)
                        }),
                        C
                    }
                ]
        end,
    Res.

run_operator(true, _) -> true;
run_operator({Num, "-", acc}, Num) -> 0;
run_operator({acc, "+", _}, inf) -> inf;
run_operator({acc, "+", _}, neg_inf) -> neg_inf;
run_operator({_, "-", acc}, inf) -> neg_inf;
run_operator({_, "-", acc}, neg_inf) -> inf;
run_operator({acc, "<", _}, neg_inf) -> true;
run_operator({acc, "<", _}, inf) -> false;
run_operator({acc, ">", _}, neg_inf) -> false;
run_operator({acc, ">", _}, inf) -> true;
run_operator({acc, "+", Num}, Acc) -> Acc + Num;
run_operator({acc, "+", Num}, Acc) -> Acc + Num;
run_operator({neg_inf, "-", acc}, _) -> neg_inf;
run_operator({inf, "-", acc}, _) -> inf;
run_operator({Num, "-", acc}, Acc) -> Num - Acc;
run_operator({acc, "<", Num}, Acc) -> Acc < Num;
run_operator({acc, ">", Num}, Acc) -> Acc > Num.

sort({inf, A}) -> {A, inf};
sort({A, inf}) -> {A, inf};
sort({A, neg_inf}) -> {neg_inf, A};
sort({neg_inf, A}) -> {neg_inf, A};
sort({A, B}) when A > B -> {B, A};
sort(Int) -> Int.

contains_2026({2026, _}) -> true;
contains_2026({_, 2026}) -> true;
contains_2026({A, B}) -> A < 2026 andalso B > 2026.

combine([], Res) ->
    Res;
% combine([A | Rest], []) ->
%     combine(Rest, [A]);
combine([{A, C1} | Rest], [{A, C2} | Out]) ->
    combine(Rest, [{A, C1 + C2} | Out]);
combine([A | Rest], Out) ->
    combine(Rest, [A | Out]).
