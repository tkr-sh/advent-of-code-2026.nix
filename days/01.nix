{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    solve =
        sortFn:
        input
        |> lines
        |> counts
        |> iter
        |> sortByKey sortFn
        |> take 3
        |> map (first * -parseInt)
        |> fold 1 (acc: el: acc * el);

    part1 = solve (last * neg);
    part2 = solve (last);
in
{
    inherit part1 part2;
}
