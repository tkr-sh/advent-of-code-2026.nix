{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul;

    ids = input |> lines |> map (parseInt * unwrap);

    sortedCounts =
        sortFn:
        ids
        |> counts
        |> iter
        |> sortByKey sortFn;

    threeValues =
        values:
        values
        |> slice 0 3
        |> map (first * parseInt * unwrap)
        |> fold 1 (acc: el: acc * el);

    part1 = sortedCounts (last * (v: -v)) |> threeValues;
    part2 = sortedCounts (last) |> threeValues;
in
{
    inherit part1 part2;
}
