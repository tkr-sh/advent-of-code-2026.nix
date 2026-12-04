{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;

    patLen =
        line:
        range 1 (line |> len |> add 1)
        |> -find (
            step:
            range 0 step
            |> all (
                idx:
                line
                |> skip idx
                |> chars
                |> stepBy step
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
