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
        |> fold (distance "r" (first chs)) (acc: el: acc + (distance (first el) (last el)));

    part2 = (chs |> len) * 6 - (chs |> unique |> len);
in
{
    inherit part1 part2;
}
