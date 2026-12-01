{ input, rstd }:
with rstd.prelude;
let
    ids = input |> lines |> map (e: e |> parseInt |> unwrap);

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
        |> map (
            e:
            e
            |> first
            |> parseInt
            |> unwrap
        )
        |> fold 1 (acc: el: acc * el);

    part1 = sortedCounts (v: v |> last |> (v: -v)) |> threeValues;
    part2 = sortedCounts (last) |> threeValues;
in
{
    inherit part1 part2;
}
