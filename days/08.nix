{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines |> map (x: x |> split " ");
    seed = lns |> first |> last;
    start =
        lns
        |> -get 1
        |> last
        |> -parseInt;
    length =
        lns
        |> -get 2
        |> last
        |> -parseInt;

    solve =
        total: step: str:
        if str |> len |> ge total then
            str
        else
            solve (total) (step + 1) (
                "${str}${
                    str
                    |> skip (step - 1)
                    |> take step
                    |> rev
                }"
                |> dbg
            );

    part1 = solve (start + length) (0) seed |> skip (start - 1) |> take length;

    charAt =
        pos:
        seed
        |> get pos
        |> unwrapOr (
            let
                addPos = pos - (seed |> len);
                step = (1 + isqrt (1 + 8 * addPos)) / 2;
                off = addPos - (step * (step - 1) / 2);
                new = (2 * step - 2 - off) |> dbg;
            in
            charAt new
        );

    big = 100000000000000;
    part2 = range 0 (length) |> map (i: charAt (start + big - 1 + i)) |> join "";
in
{
    inherit part1 part2;
}
