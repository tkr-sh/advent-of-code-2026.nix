{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;
    part1 =
        range 0 (lns |> len)
        |> map (
            idx:
            let
                curr = lns |> -get idx;
            in
            range 0 ((lns |> len))
            |> map (
                jdx:
                let
                    char = lns |> -get idx |> -get jdx;

                in
                if char == "#" then
                    range 1 ((lns |> len) - (idx |> max jdx))
                    |> map (
                        x:
                        (lns |> -get (idx + x) |> -get jdx) == "#"
                        && (lns |> -get idx |> -get (jdx + x)) == "#"
                        && (lns |> -get (idx + x) |> -get (jdx + x)) == "#"
                        |> fromBool

                    )

                    |> sum
                else
                    0
            )
            |> sum
        )
        |> sum;
    part2 = input;
in
{
    inherit part1 part2;
}
