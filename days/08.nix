{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines |> map (splitWhitespace * last);
    seed = lns |> first;
    start = lns |> -get 1 |> -parseInt;
    length = lns |> last |> -parseInt;

    charAt =
        pos:
        seed
        |> get pos
        |> unwrapOr (
            let
                addPos = pos - (seed |> len);
                step = (1 + isqrt (1 + 8 * addPos)) / 2;
                off = addPos - (step * (step - 1) / 2);
                new = (2 * step - 2 - off);
            in
            charAt new
        );
    solve = start: range 0 length |> map (i: start - 1 + i |> charAt) |> concat;

    big = 100000000000000;

    part1 = solve (start);
    part2 = solve (start + big);

in
{
    inherit part1 part2;
}
