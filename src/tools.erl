-module(tools).

-export([parallel_map/2]).
-moduledoc """
tools used for solving AdventOfCode
""".

-export([
    whitespace/0,
    count/1, count/2,
    product/1,
    reverse_sort/1,
    rotate/2,
    rotate_while/2,
    repeat/3,
    group/2,
    group/3,
    replace/2, replace/3, replace/4,
    format_string/2
]).
-export([read_string/1, read_tokens/2]).
-export([
    read_multiple_formats/2,
    read_integers/1, read_integers/2, read_integers/3,
    read_lines/1,
    read_lines/2,
    read_blocks/1, read_blocks/2
]).
-export([
    parse_multiple_formats/2,
    parse_lines/1, parse_lines/2,
    parse_integers/1, parse_integers/2, parse_integers/3,
    parse_blocks/1, parse_blocks/2
]).
-export([as_term/1]).
-export([
    read_grid/1, read_grid/2,
    parse_grid/1, parse_grid/2,
    rotate_grid/1,
    rotate_grid/2,
    flip_grid/1, flip_grid/2,
    print_grid/1,
    sub_grid/3,
    drop_max/1,
    lists_to_grid/1,
    grid_to_lists/1, grid_to_lists/2,
    translate_grid/2,
    min_max_grid/1,
    add_max/1
]).
-export([
    sign/1,
    gcd/1, gcd/2,
    lcm/1, lcm/2,
    egcd/2,
    pow/2,
    mod_inv/2,
    mod/2,
    chinese_remainder/1
]).
-export([interval_from_length/2]).
-export([intervals_overlap/2]).
-export([interval_sort/1]).
-export([interval_split/2]).
-export([interval_inside/2]).
-export([interval_after/2]).
-export([interval_before/2]).
-export([interval_shift/2]).
-export([overlap/1]).
-export([overlap/2]).
-export([chinese_multi_reminder/1]).
-export([interval_length/1]).
-export([interval_inside/1]).
-export([parse_format/3]).
-export([parse_format/2]).
-export([parse_multiple_formats/3]).
-export([insert_if_smaller/3]).
-export([insert_if_larger/3]).
-export([insert_if/4]).
-export([insert_if_larger/2]).
-export([insert_if_smaller/2]).
-export([perms/1]).
-export([inc_on_true/2]).
-export([max_or/2]).
-export([min_or/2]).
-export([repeat_with_memory/3]).
-export([find_cycle/2]).
-export([group_kv/1]).
-export([binary_to_hex_string/1]).
-export([binary_to_bit_string/1]).

-export_type([pos2d/0, grid/0, grid/1, grid/2, grid_fun3/1, max_grid/1, grid_transform/1]).

-spec whitespace() -> string().
whitespace() ->
    "\s\t\n\r\v".

-doc """
Generates a map of counts of the terms in the collection.
""".

-spec count
    (Map) -> #{Value => integer()} when Map :: #{_ => Value};
    (List) -> #{Value => integer()} when List :: [Value].
count(Map) when is_map(Map) ->
    count(maps:values(Map));
count(Binary) when is_binary(Binary) ->
    count([B || <<B>> <= Binary]);
count(List) when is_list(List) ->
    Fun = fun(V) -> V + 1 end,
    lists:foldl(fun(Value, Map) -> maps:update_with(Value, Fun, 1, Map) end, #{}, List).

-doc """
Counts the number of occurrences of 'Value' in the Collection.
""".
-spec count(Value, [Value | any()] | map() | binary()) -> integer().
count(Value, List) when is_list(List) ->
    count(Value, List, 0);
count(Value, Binary) when is_binary(Binary) ->
    length([B || <<B>> <= Binary, B == Value]);
count(Value, Map) when is_map(Map) ->
    count(Value, maps:values(Map), 0).

count(_, [], Count) ->
    Count;
count(V, [V | Rest], Count) ->
    count(V, Rest, Count + 1);
count(V, List, Count) ->
    count(V, tl(List), Count).

inc_on_true(true, V) ->
    V + 1;
inc_on_true(_, V) ->
    V.

-doc """
Calculates the product of a list of numbers.
""".

-spec product([number()]) -> number().
product(List) ->
    lists:foldl(fun(Term, Product) -> Term * Product end, 1, List).

-doc """
Sorts in reverse order
""".
-spec reverse_sort([T]) -> [T].
reverse_sort(List) ->
    lists:sort(fun erlang:'>'/2, List).

rotate(N, List) ->
    {H, T} = lists:split(mod(N, length(List)), List),
    T ++ H.

rotate_while(Pred, List) ->
    {H, T} = lists:splitwith(Pred, List),
    T ++ H.

repeat(0, _, Acc) ->
    Acc;
repeat(N, Fun, Acc) when N >= 1, is_function(Fun, 1) ->
    repeat1(N, Fun, Acc);
repeat(N, Fun, Acc0) when N >= 1, is_function(Fun, 2) ->
    lists:foldl(Fun, Acc0, lists:seq(1, N)).

repeat1(0, _, Acc) ->
    Acc;
repeat1(N, Fun, Acc) ->
    repeat1(N - 1, Fun, Fun(Acc)).

repeat_with_memory(N, Fun, State0) when N >= 0, is_function(Fun, 1) ->
    repeat_with_memory(N, Fun, State0, #{}).

repeat_with_memory(0, _, State, _) ->
    State;
repeat_with_memory(N, Fun, State, Mem) ->
    case maps:is_key(State, Mem) of
        false ->
            repeat_with_memory(N - 1, Fun, Fun(State), Mem#{State => N});
        true ->
            Pn = maps:get(State, Mem),
            Dn = Pn - N,
            Cycles = N div Dn,
            repeat1(N - Dn * Cycles, Fun, State)
    end.

find_cycle(Fun, State0) ->
    find_cycle(0, Fun, State0, #{}).

find_cycle(N, Fun, State, Mem) ->
    case maps:is_key(State, Mem) of
        false ->
            find_cycle(N + 1, Fun, Fun(State), Mem#{State => N});
        true ->
            Length = N - maps:get(State, Mem),
            {N, Length, State, Mem}
    end.

group(N, List) ->
    group(N, List, tuple).

group(N, List, tuple) when length(List) rem N == 0 ->
    [list_to_tuple(G) || G <- group_(N, List, [])];
group(N, List, list) when length(List) rem N == 0 ->
    group_(N, List, []).

%% internal
group_(_, [], Acc) ->
    lists:reverse(Acc);
group_(N, List, Acc) ->
    {G, Rest} = lists:split(N, List),
    group_(N, Rest, [G | Acc]).

group_kv(List) ->
    maps:groups_from_list(
        fun({K, _}) -> K end,
        fun({_, V}) -> V end,
        List
    ).

replace(Map, Fun) when is_map(Map), is_function(Fun, 1) ->
    maps:map(fun(_, V) -> Fun(V) end, Map);
replace(Map, Fun) when is_map(Map), is_function(Fun, 2) ->
    maps:map(Fun, Map);
replace(Values, Replacements) when is_map(Replacements) ->
    replace(Values, Replacements, all).

-doc """
All for list
""".
-spec replace(maybe_improper_list() | map(), dynamic(), dynamic()) -> dynamic().
replace(List, Replacements, all) when is_list(List), is_map(Replacements) ->
    lists:map(fun(Value) -> maps:get(Value, Replacements, Value) end, List);
%% @doc All for map
replace(Map, Replacements, all) when is_map(Map), is_map(Replacements) ->
    maps:map(fun(_Key, Value) -> maps:get(Value, Replacements, Value) end, Map);
%% N for list
replace(List, Replacements, N) when is_list(List), is_map(Replacements), is_integer(N) ->
    replace_(List, Replacements, N, []);
%% No count at end, replace all...
replace(Values, Replace, With) ->
    replace(Values, #{Replace => With}, all).

-doc """
Replace up to Count occurrences off Replace with With in a list
""".
replace(Values, Replace, With, Count) ->
    replace(Values, #{Replace => With}, Count).

%% internal
replace_([], _Replacements, _N, Acc) ->
    lists:reverse(Acc);
replace_(List, Replacements, N, []) when N < 0 ->
    lists:reverse(replace_(lists:reverse(List), Replacements, -N, []));
replace_(List, _Replacements, 0, Acc) ->
    lists:reverse(Acc, List);
replace_([Head | Rest], Replacements, N, Acc) when is_map_key(Head, Replacements) ->
    replace_(Rest, Replacements, N - 1, [maps:get(Head, Replacements) | Acc]);
replace_([Head | Rest], Replacements, N, Acc) ->
    replace_(Rest, Replacements, N, [Head | Acc]).

format_string(Format, Args) ->
    lists:flatten(io_lib:format(Format, Args)).

%% ------------------------
%% read

-doc """
Reads a whole file into a string, without any trailing whitespace.
""".
read_string(File) ->
    case file:read_file(File) of
        {ok, Bin} ->
            string:trim(binary_to_list(Bin), trailing);
        Error ->
            erlang:error(Error, [File])
    end.

-doc """
Tokenizes a whole file using string:tokens/2 ignoring any trailing whitespace.
""".
read_tokens(File, Separators) ->
    string:tokens(read_string(File), Separators).

-doc """
Reads a whole file into a list of lines without trailing line breaks.
""".
read_lines(File) ->
    string:split(read_string(File), "\n", all).

-doc """
Reads a whole file into a list of lines without trailing line breaks and applies function
""".
read_lines(File, Fun) when is_function(Fun, 1) ->
    [Fun(Line) || Line <- read_lines(File)];
read_lines(File, {Fun, Params}) when is_function(Fun), is_list(Params) ->
    [erlang:apply(Fun, [Line | Params]) || Line <- read_lines(File)].

-doc """
Reads a whole file into a lists of blocks that where separated by a
single empty line.
""".
read_blocks(File) ->
    string:split(read_string(File), "\n\n", all).

-doc """
Reads a whole file into a lists of blocks that where separated by a
single empty line and applies function.
""".
read_blocks(File, Fun) when is_function(Fun, 1) ->
    [Fun(Block) || Block <- read_blocks(File)];
read_blocks(File, {Fun, Params}) when is_function(Fun), is_list(Params) ->
    [erlang:apply(Fun, [Block | Params]) || Block <- read_blocks(File)].

-doc """
Reads a file of whitespace separated integers to a list.
""".
read_integers(File) ->
    read_integers(File, whitespace()).

-doc """
Reads a file of whitespace separated integers to a list and sort them.
""".
read_integers(File, sort) ->
    lists:sort(read_integers(File));
read_integers(File, Separators) ->
    [list_to_integer(Int) || Int <- read_tokens(File, Separators)].

read_integers(File, Separators, sort) ->
    lists:sort(read_integers(File, Separators)).

-doc """
Reads a file of repeated formats ino a list of lits of terms.
See `m:io:format()`.
for format specification
""".
read_multiple_formats(File, Format) ->
    {ok, Device} = file:open(File, [read]),
    read_multiple_formats_(Device, Format, []).

%% internal implementation
read_multiple_formats_(Device, Format, Acc) ->
    case io:fread(Device, [], Format) of
        eof ->
            ok = file:close(Device),
            lists:reverse(Acc);
        {ok, Terms} ->
            read_multiple_formats_(Device, Format, [Terms | Acc]);
        {error, What} ->
            error({What, Format, Acc})
    end.

%% ------------------------
%% parse

parse_lines(String) ->
    string:split(String, "\n", all).

parse_lines(String, Fun) when is_function(Fun, 1) ->
    [Fun(Line) || Line <- parse_lines(String)];
parse_lines(String, {Fun, Params}) when is_function(Fun), is_list(Params) ->
    [erlang:apply(Fun, [Line | Params]) || Line <- parse_lines(String)].

parse_blocks(String) ->
    string:split(String, "\n\n", all).

parse_blocks(String, Fun) when is_function(Fun, 1) ->
    [Fun(Block) || Block <- parse_blocks(String)];
parse_blocks(String, {Fun, Params}) when is_function(Fun), is_list(Params) ->
    [erlang:apply(Fun, [Block | Params]) || Block <- parse_blocks(String)].

-doc """
Reads a string of whitespace separated integers to a list.
""".
parse_integers(String) ->
    parse_integers(String, whitespace()),
    lists:flatten(parse_multiple_formats(String, "~d")).

-doc """
Reads a file of whitespace separated integers to a list and sort them.
""".
parse_integers(String, sort) ->
    lists:sort(parse_integers(String));
parse_integers(String, Separators) ->
    [list_to_integer(Int) || Int <- string:tokens(String, Separators)].

parse_integers(String, Separators, sort) ->
    lists:sort(parse_integers(String, Separators)).

parse_multiple_formats(String, Format) ->
    parse_multiple_formats_(String, Format, []).

parse_multiple_formats(String, _Format, 0) ->
    {[], String};
parse_multiple_formats(String, Format, N) when N > 0 ->
    parse_multiple_formats_(String, Format, N, []).

parse_multiple_formats_(String, _Format, 0, Acc) ->
    {lists:reverse(Acc), String};
parse_multiple_formats_(String, Format, N, Acc) ->
    {Terms, Rest} = parse_format(String, Format),
    parse_multiple_formats_(Rest, Format, N - 1, [Terms | Acc]).

%% internal implementation
parse_multiple_formats_([], _Format, Acc) ->
    lists:reverse(Acc);
parse_multiple_formats_(String, Format, Acc) ->
    case io_lib:fread(Format, String) of
        {ok, Terms, Rest} ->
            parse_multiple_formats_(Rest, Format, [Terms | Acc]);
        {more, RestFormat, _NChars, InputStack} ->
            error({partial_match, RestFormat, [InputStack | Acc]});
        {error, What} ->
            error({What, Format, String, Acc})
    end.

parse_format(String, Format) ->
    parse_format(String, Format, empty).

parse_format(String, Format, empty) ->
    case io_lib:fread(Format, String) of
        {ok, Terms, []} ->
            Terms;
        {ok, Terms, Rest} ->
            error({parts_left_after_format, Terms, Rest});
        {more, RestFormat, _NChars, InputStack} ->
            error({partial_match, RestFormat, InputStack});
        {error, What} ->
            error({What, Format, String})
    end;
parse_format(String, Format, rest) ->
    case io_lib:fread(Format, String) of
        {ok, Terms, Rest} ->
            {Terms, Rest};
        {more, RestFormat, _NChars, InputStack} ->
            error({partial_match, RestFormat, InputStack});
        {error, What} ->
            error({What, Format, String})
    end.

ensure_period_at_end(String) ->
    case lists:last(String) of
        $. ->
            String;
        _ ->
            String ++ [$.]
    end.

as_term(String) ->
    {ok, Tokens, _} = erl_scan:string(ensure_period_at_end(String)),
    {ok, Term} = erl_parse:parse_term(Tokens),
    Term.

%% ------------------------
%% ## grid functions

-type pos2d() :: {integer(), integer()}.

-type grid() :: grid(pos2d(), char()).
-type grid(B) :: grid(pos2d(), B).
-type grid(A, B) :: #{A => B}.
-type max_grid(B) :: #{max := pos2d(), pos2d() => B}.

-type grid_fun3(A) :: fun((Grid :: #{} | A, Pos :: pos2d(), Char :: char()) -> A).

-type grid_transform(A) ::
    {[char()], [A]}
    | #{char() => A}
    | fun((Char :: char()) -> A)
    | fun((Pos :: pos2d(), Char :: char()) -> A)
    | grid_fun3(grid(A)).

-doc """
Drops the special key `max` from a grid, if it exists.
""".
-spec drop_max
    (Grid :: grid(A, B)) -> grid(A, B);
    (Grid :: max_grid(A)) -> grid(A).
drop_max(Grid) ->
    maps:remove(max, Grid).

-doc """
Inserts a key `max => {Xmax, Ymax}` into the grid, corresponding to the highest X and Y values respectively, for any position in the grid.

Note: this is different from calling
```erlang
lists:max(map:keys(Grid)).
```
""".
-spec add_max(Grid :: grid(A) | max_grid(A)) -> max_grid(A).
add_max(Grid) ->
    Grid#{max => max_grid(Grid)}.

-doc """
 Reads a file into a grid of characters.
""".
-doc #{equiv => read_grid(String, none)}.
-spec read_grid(File :: string()) -> grid().
read_grid(File) ->
    parse_grid(read_string(File), {0, 0}, #{}, none).

-doc """
 Reads a file into a grid, applying a transformation to its non newline characters depending on the transform.

 See `parse_grid/2` for a description of the transforms.
""".
-spec read_grid
    (File :: string(), 'none') -> grid();
    (File :: string(), Transform :: grid_transform(A)) -> grid(A);
    (File :: string(), Transform :: grid_fun3(B)) -> B.
read_grid(File, Transform) ->
    parse_grid(read_string(File), {0, 0}, #{}, Transform).

-doc """
 Parses a string into a grid of characters.
""".
-doc #{equiv => parse_grid(String, none)}.
-spec parse_grid(String :: string()) -> grid().
parse_grid(String) ->
    parse_grid(String, {0, 0}, #{}, none).

-doc """
 Parses a string into a grid, applying a transformation to its non newline characters depending on the transform.

- `none`: Keep the characters as is.
- `{From, To}`: Replaces each character in `From`, with the element at the same position in `To`.
- `#{From => To}`: Replaces each character given by `From` by the corresponding element `To`.
- `fun(Character) -> To`: Replaces each character with the result of calling the function.
- `fun(Pos, Character) -> To`: Replaces each character with the result of calling the function, with `Pos` being the current position in the grid.
- `fun(GridIn, Pos, Character) -> GridOut`: Folds the grid using the specified function. This allows to e.g. drop some positions from the grid.
""".
-spec parse_grid
    (String :: string(), 'none') -> grid();
    (String :: string(), Transform :: grid_transform(A)) -> grid(A);
    (String :: string(), Transform :: grid_fun3(B)) -> B.
parse_grid(String, {From, To}) when is_list(From), is_list(To) ->
    parse_grid(String, {0, 0}, #{}, #{F => T || F <- From && T <- To});
parse_grid(String, Transform) ->
    parse_grid(String, {0, 0}, #{}, Transform).

parse_grid([], _, Grid, _) ->
    Grid;
parse_grid([$\n], _, Grid, _) ->
    Grid;
parse_grid([$\n | Rest], {_X, Y}, Grid, Transform) ->
    parse_grid(Rest, {0, Y + 1}, Grid, Transform);
parse_grid([Char | Rest], {X, Y} = Pos, Grid, Transform) ->
    NewGrid =
        case Transform of
            none -> Grid#{Pos => Char};
            Map when is_map(Map) -> Grid#{Pos => maps:get(Char, Map)};
            Fun when is_function(Fun, 1) -> Grid#{Pos => Fun(Char)};
            Fun when is_function(Fun, 2) -> Grid#{Pos => Fun(Pos, Char)};
            Fun when is_function(Fun, 3) -> Fun(Grid, Pos, Char)
        end,
    parse_grid(Rest, {X + 1, Y}, NewGrid, Transform).

-doc """
 Transforms double nested list into a grid with the same elements.
""".
-spec lists_to_grid(NestledList :: [[A]]) -> grid(A).
lists_to_grid(NestledList) ->
    lists_to_grid({0, 0}, NestledList, #{}).

lists_to_grid({X, Y} = Pos, [[Front | RowRest] | Rest], Grid) ->
    lists_to_grid({X + 1, Y}, [RowRest | Rest], Grid#{Pos => Front});
lists_to_grid({_X, Y}, [[] | Rest], Grid) ->
    lists_to_grid({0, Y + 1}, Rest, Grid);
lists_to_grid(_, [], Grid) ->
    Grid.

-doc """
 Transforms a grid to a double nested list of its elements.
""".
-spec grid_to_lists(Grid :: grid(A) | max_grid(A)) -> [[A]].
grid_to_lists(#{max := {Xmax, Ymax}} = Grid) ->
    Grid1 = drop_max(Grid),
    [[maps:get({X, Y}, Grid1) || X <- lists:seq(0, Xmax)] || Y <- lists:seq(0, Ymax)];
grid_to_lists(Grid) ->
    grid_to_lists(grid_from_2d(Grid)).

-doc """
 Transforms a grid to a double nested list of its elements, inserting `Default` for positions missing an element.
""".
-spec grid_to_lists(Grid :: grid(A) | max_grid(A), Default :: B) -> [[A | B]].
grid_to_lists(#{max := {Xmax, Ymax}} = Grid, Default) ->
    Grid1 = drop_max(Grid),
    [[maps:get({X, Y}, Grid1, Default) || X <- lists:seq(0, Xmax)] || Y <- lists:seq(0, Ymax)];
grid_to_lists(Map, Default) ->
    grid_to_lists(grid_from_2d(Map), Default).

-doc """
 Rotates a grid 90 degrees counter clockwise.
""".
-doc #{equiv => rotate_grid(Grid, ccw)}.
-spec rotate_grid
    (Grid :: grid(A)) -> grid(A);
    (Grid :: max_grid(A)) -> max_grid(A).
rotate_grid(Grid) ->
    rotate_grid(Grid, ccw).

-doc """
 Rotates a grid 90 degrees, the parameter `Dir` determents the direction: `cw` for clockwise, `ccw` for counter clockwise.
""".
-doc #{group => "Grid"}.
-spec rotate_grid
    (Grid :: grid(A), Dir :: ccw | cw) -> grid(A);
    (Grid :: max_grid(A), Dir :: ccw | cw) -> max_grid(A).
rotate_grid(#{max := {Xmax, Ymax}} = Grid, ccw) ->
    NewGrid = #{{Y, Xmax - X} => Value || {X, Y} := Value <- drop_max(Grid)},
    NewGrid#{max => {Ymax, Xmax}};
rotate_grid(#{max := {Xmax, Ymax}} = Grid, cw) ->
    NewGrid = #{{Ymax - Y, X} => Value || {X, Y} := Value <- drop_max(Grid)},
    NewGrid#{max => {Ymax, Xmax}};
rotate_grid(Grid, Dir) ->
    drop_max(rotate_grid(add_max(Grid), Dir)).

-doc """
 Flips a grid around a line parallel with the X axis
""".
-doc #{equiv => flip_grid(Grid, x)}.
-spec flip_grid
    (Grid :: grid(A)) -> grid(A);
    (Grid :: max_grid(A)) -> max_grid(A).
flip_grid(Grid) ->
    flip_grid(Grid, x).

-doc """
 Flips a grid around a line parallel with the axis specified by `Axis`.
""".
-spec flip_grid
    (Grid :: grid(A), Axis :: x | y) -> grid(A);
    (Grid :: max_grid(A), Axis :: x | y) -> max_grid(A).
flip_grid(#{max := {Xmax, Ymax}} = Grid, y) ->
    NewGrid = #{{Xmax - X, Y} => Value || {X, Y} := Value <- drop_max(Grid)},
    NewGrid#{max => {Xmax, Ymax}};
flip_grid(#{max := {Xmax, Ymax}} = Grid, x) ->
    NewGrid = #{{X, Ymax - Y} => Value || {X, Y} := Value <- drop_max(Grid)},
    NewGrid#{max => {Xmax, Ymax}};
flip_grid(Grid, Axis) ->
    drop_max(flip_grid(add_max(Grid), Axis)).

-doc """
 Prints a grids string representation to `standard_io`, with missing positions represented by a space.
""".
-spec print_grid(Grid :: grid(A) | max_grid(A)) -> ok when A :: char().
print_grid(Grid) ->
    io:format("~ts~n", [grid_to_string(Grid)]).

-spec grid_to_string(Grid :: grid(A) | max_grid(A)) -> string() when A :: char().
grid_to_string(#{max := {Xmax, Ymax}} = Grid) ->
    Grid1 = drop_max(Grid),
    string:join(
        [
            [maps:get({X, Y}, Grid1, $\s) || X <- lists:seq(0, Xmax)]
         || Y <- lists:seq(0, Ymax)
        ],
        "\n"
    );
grid_to_string(Map) ->
    grid_to_string(grid_from_2d(Map)).

-doc """
 Selects the subsection bounded by `Min = {Xmin, Ymin}` and `Max = {Xmax, Ymax}`.
""".
-spec sub_grid(Grid :: grid(A) | max_grid(A), Min :: pos2d(), Max :: pos2d()) -> max_grid(A).
sub_grid(Grid, {Xmin, Ymin}, {Xmax, Ymax}) ->
    SubGrid =
        maps:from_list([
            {{X - Xmin, Y - Ymin}, Value}
         || {{X, Y}, Value} <- maps:to_list(Grid),
            X >= Xmin,
            X =< Xmax,
            Y >= Ymin,
            Y =< Ymax
        ]),
    SubGrid#{max => {Xmax - Xmin, Ymax - Ymin}}.

grid_from_2d(Map) ->
    {{Xmin, Xmax}, {Ymin, Ymax}} = min_max_grid(Map),
    Grid = translate_grid(Map, {-Xmin, -Ymin}),
    Grid#{max => {Xmax - Xmin, Ymax - Ymin}}.

max_grid(#{max := {Xmax, Ymax}}) ->
    {Xmax, Ymax};
max_grid(Grid) ->
    {{_, Xmax}, {_, Ymax}} = min_max_grid(Grid),
    {Xmax, Ymax}.

-doc """
 Finds `Min = {Xmin, Ymin}` and `Max = {Xmax, Ymax}` ignoring any hint from a max element.
""".
-spec min_max_grid(Grid :: grid(A) | max_grid(A)) -> {Min :: pos2d(), Max :: pos2d()} when
    A :: any().
min_max_grid(Grid) ->
    {XList, YList} = lists:unzip(maps:keys(drop_max(Grid))),
    {{lists:min(XList), lists:max(XList)}, {lists:min(YList), lists:max(YList)}}.

-doc """
 Translates the grid by adding `{Dx, Dy}` to all positions.
""".
-spec translate_grid
    (Grid :: grid(A), {Dx :: integer(), Dy :: integer()}) -> grid(A);
    (Grid :: max_grid(A), {Dx :: integer(), Dy :: integer()}) -> max_grid(A).
translate_grid(#{max := {Mx, My}} = Grid, {Dx, Dy}) ->
    M2 = #{{X + Dx, Y + Dy} => Value || {X, Y} := Value <- drop_max(Grid)},
    M2#{max => {Mx + Dx, My + Dy}};
translate_grid(Grid, {Dx, Dy}) ->
    #{{X + Dx, Y + Dy} => Value || {X, Y} := Value <- drop_max(Grid)}.

%%%%%%%%%%%%%%%%
%% math

sign(0) ->
    0;
sign(N) when is_number(N), N > 0 ->
    1;
sign(N) when is_number(N), N < 0 ->
    -1.

gcd([A]) ->
    A;
gcd([A, B | Rest]) ->
    gcd([gcd(A, B) | Rest]).

gcd(A, 0) ->
    abs(A);
gcd(A, B) ->
    gcd(B, A rem B).

lcm([A]) ->
    A;
lcm([A, B | Rest]) ->
    lcm([lcm(A, B) | Rest]).

lcm(A, B) ->
    A * B div gcd(A, B).

-doc """
egcd(A,B) calculates the tuple {R, X, Y} s.t. A*X + B*Y = R, with R = gcd(A, B).
Note that R is allowed to be negative.
""".
egcd(R, 0) ->
    {R, 1, 0};
egcd(A, B) ->
    {R, S, T} = egcd(B, A rem B),
    {R, T, S - A div B * T}.

mod_inv(A, B) ->
    {_R, X, Y} = egcd(A, B),
    case A * X + B * Y =:= 1 of
        true ->
            X;
        false ->
            %% TODO: check what happens for negative moduli
            %% io:format("~p~n", [_R]),
            undefined
    end.

-doc """
Calculates modulo of two numbers.
### Return
A positive integer
""".
mod(A, M) ->
    X = A rem M,
    case X < 0 of
        true ->
            X + abs(M);
        false ->
            X
    end.

-doc """
Calculates Base^Exponent for integer exponents.
""".
pow(Base, Exponent) -> pow(Base, Exponent, 1).

pow(_, 0, RunningTotal) ->
    RunningTotal;
pow(SquaredBase, Exponent, RunningTotal) when Exponent rem 2 =:= 0 ->
    pow(SquaredBase * SquaredBase, Exponent div 2, RunningTotal);
pow(SquaredBase, Exponent, RunningTotal) ->
    pow(SquaredBase * SquaredBase, Exponent div 2, SquaredBase * RunningTotal).

-spec chinese_remainder(Congruences) -> Result when
    Congruences :: [{Ri :: integer(), Mi :: integer()}],
    Result :: {X :: integer(), M :: integer()} | undefined.

-doc """
Solves a system of linear congruences:
```X + k*M ~ R1 (mod M1),
   X + k*M ~ R2 (mod M2),
   ...,
   X + k*M ~ Rn (mod Mn)```

returns {X, M} such that X + kM is a solution for all integers k; or undefined when no solution exists (i.e. when when gcd(Mi, Mj) does not divide (Ri-Rj) for some i /= j).
""".

chinese_remainder([V]) ->
    V;
chinese_remainder([{R1, M1}, {R2, M2} | Rest]) ->
    {G, P, Q} = egcd(M1, M2),
    case (R1 - R2) rem G of
        0 ->
            M1G = M1 div G,
            M2G = M2 div G,
            %% TODO Remove Sanity check below...
            {1, P, Q} = egcd(M1G, M2G),
            M = M1 * M2G,
            X = mod(R1 * M2G * Q + R2 * M1G * P, M),
            chinese_remainder([{X, M} | Rest]);
        _ ->
            undefined
    end.
-spec chinese_multi_reminder(Congruences) -> Result when
    Congruences :: [{[Ri :: integer()], Mi :: integer()}],
    Result :: {[X :: integer()], M :: integer()} | undefined.
-doc """
Solves a system of linear congruences with multiple valid residues:
""".
chinese_multi_reminder([A]) ->
    A;
chinese_multi_reminder([{As, Ma}, {Bs, Mb} | Rest]) ->
    Lcm = lcm(Ma, Mb),
    XsLcm = [
        R
     || Ra <- As, Rb <- Bs, R <- [chinese_remainder([{Ra, Ma}, {Rb, Mb}])], R /= undefined
    ],

    Xs = [X || {X, L} <- XsLcm, L == Lcm],
    %% Sanity check
    true = length(Xs) == length(XsLcm),
    case length(Xs) of
        0 ->
            undefined;
        _ ->
            chinese_multi_reminder([{lists:usort(Xs), Lcm} | Rest])
    end.

%% Intervals
interval_from_length(Start, 0) ->
    {Start, Start};
interval_from_length(Start, N) when N > 0 ->
    {Start, Start + N};
interval_from_length(Start, N) ->
    {Start + N, Start}.

interval_length(empty) ->
    0;
interval_length({Start, End}) when is_number(Start), is_number(End) ->
    End - Start.
intervals_overlap({A1, A2}, {B1, B2}) ->
    A1 < B2 andalso B1 < A2;
intervals_overlap(_, _) ->
    false.

interval_sort({A, B}) when A > B ->
    {B, A};
interval_sort(I) ->
    I.

interval_split({A1, A2} = A, {B1, B2} = B) ->
    case intervals_overlap(A, B) of
        false ->
            [A];
        true when A1 < B1, A2 > B2 ->
            %% A,B,B,A
            [{A1, B1}, B, {B2, A2}];
        true when A1 < B1 ->
            %% A,B,A,B
            [{A1, B1}, {B1, A2}];
        true when A2 > B2 ->
            %% B,A,B,A
            [{A1, B2}, {B2, A2}];
        true ->
            %% B,A,A,B
            [A]
    end;
interval_split(A, _) ->
    A.

-doc """
Returns the part of interval A that exists before B
""".
interval_before(A, {B}) ->
    interval_before(A, {B, B});
interval_before({_, A2} = A, {B1, _}) when A2 < B1 ->
    A;
interval_before({A1, _}, {B1, _}) when A1 >= B1 ->
    empty;
interval_before({A1, _}, {B1, _}) ->
    {A1, B1};
interval_before(A, _) ->
    A.

-doc """
Returns the part of interval A that exists after B
""".
interval_after(A, {B}) ->
    interval_after(A, {B, B});
interval_after({A1, _} = A, {_, B2}) when A1 > B2 ->
    A;
interval_after({_, A2}, {_, B2}) when A2 =< B2 ->
    empty;
interval_after({_, A2}, {_, B2}) ->
    {B2, A2};
interval_after(A, _) ->
    A.

interval_inside([A]) ->
    A;
interval_inside([A, B | Rest]) ->
    interval_inside([interval_inside(A, B) | Rest]).

interval_inside(_, empty) ->
    empty;
interval_inside({A1, A2}, {B1, B2}) when B2 < A1 orelse A2 < B1 ->
    empty;
interval_inside({A1, A2}, {B1, B2} = B) when A1 < B1 andalso B2 < A2 ->
    B;
interval_inside({A1, A2}, {B1, _}) when A1 < B1 ->
    {B1, A2};
interval_inside({A1, A2}, {_, B2}) when B2 < A2 ->
    {A1, B2};
interval_inside(A, _) ->
    A.
interval_shift(empty, _) ->
    empty;
interval_shift({A1, A2}, Amount) ->
    {A1 + Amount, A2 + Amount}.

overlap([]) ->
    [];
overlap([A]) ->
    A;
overlap([A, B | Rest]) ->
    overlap([overlap(A, B, []) | Rest]).

overlap(A, B) ->
    overlap(A, B, []).

overlap(A, B, Overlap) when length(A) == 0 orelse length(B) == 0 ->
    lists:reverse(Overlap);
overlap([A | Ra], [A | Rb], Overlap) ->
    overlap(Ra, Rb, [A | Overlap]);
overlap([A | Rest], B, Overlap) when A < hd(B) ->
    overlap(Rest, B, Overlap);
overlap(A, [B | Rest], Overlap) when B < hd(A) ->
    overlap(A, Rest, Overlap).

perms([]) ->
    [[]];
perms(L) ->
    [[H | T] || H <- L, T <- perms(L -- [H])].

insert_if_smaller({K, V}, Map) ->
    insert_if_smaller(K, V, Map).

insert_if_smaller(K, V, Map) when is_map_key(K, Map) ->
    case V < maps:get(K, Map) of
        true ->
            Map#{K := V};
        false ->
            Map
    end;
insert_if_smaller(K, V, Map) ->
    Map#{K => V}.

insert_if_larger({K, V}, Map) ->
    insert_if_larger(K, V, Map).

insert_if_larger(K, V, Map) when is_map_key(K, Map) ->
    case V > maps:get(K, Map) of
        true ->
            Map#{K := V};
        false ->
            Map
    end;
insert_if_larger(K, V, Map) ->
    Map#{K => V}.

insert_if(Pred, K, V, Map) when is_function(Pred, 2), is_map_key(K, Map) ->
    case Pred(V, maps:get(K, Map)) of
        true ->
            Map#{K := V};
        false ->
            Map
    end;
insert_if(Pred, K, V, Map) when is_function(Pred, 2) ->
    Map#{K => V}.

max_or([], V) ->
    V;
max_or(List, _) when is_list(List) ->
    lists:max(List).

min_or([], V) ->
    V;
min_or(List, _) when is_list(List) ->
    lists:min(List).

binary_to_hex_string(Bin) ->
    ToChar = fun
        (N) when N < 10 ->
            $0 + N;
        (N) ->
            N - 10 + $a
    end,
    [ToChar(N) || <<N:4>> <= Bin].

binary_to_bit_string(Bin) ->
    [B + $0 || <<B:1>> <= Bin].

parallel_map(Fun, List) ->
    Parent = self(),
    Job = fun(X) ->
        Ref = make_ref(),
        spawn(fun() -> Parent ! {Ref, Fun(X)} end),
        Ref
    end,
    Refs = [Job(X) || X <- List],
    [
        receive
            {Ref, Result} -> Result
        end
     || Ref <- Refs
    ].
