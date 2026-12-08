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
    part2 = input;
in
{
    inherit part1 part2;
}
