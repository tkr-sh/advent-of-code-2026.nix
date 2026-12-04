{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;

    patLen =
        line:
        line
        |> len
        |> times
        |> -find (
            step:
            step
            |> add 1
            |> times
            |> all (
                idx:
                line
                |> skip idx
                |> chars
                |> stepBy (step + 1)
                |> unique
                |> difference [ "?" ]
                |> len
                |> le 1
            )
        );

    part1 = lns |> map patLen |> sum;

    part2 = patLen (lns |> join "");
in
{
    inherit part1 part2;
}
