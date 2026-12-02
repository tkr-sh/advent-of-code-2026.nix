{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    chs = input |> chars;

    pat = "roygbv" |> repeat 2;
    distance =
        ch1: ch2:
        pat
        |> skip (pat |> -position ch1 |> add 1)
        |> -position ch2
        |> add 1;

    part1 =
        chs
        |> windows 2
        |> map (el: distance (first el) (last el))
        |> sum
        |> add (distance "r" (first chs));

    part2 =
        (chs |> len) * 6
        - (
            "rvbgyo"
            |> chars
            |> filter (c: chs |> contains c)
            |> windows 2
            |> map (el: distance (last el) (first el))
            |> sum
            |> max 1
        );
in
{
    inherit part1 part2;
}
