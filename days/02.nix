{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    chain = "roygbv" |> repeat 9999;

    part1 =
        input
        |> slice 0 ((input |> len) - 1)
        |> chars
        |> fold 0 (
            acc: el:
            acc
            + (
                chain
                |> chars
                |> slice (acc + 1) (chain |> len)
                |> -position (c: c == el)
            )
            + 1
        );

    part2 =
        ((input |> len) - 1) * 6
        - (
            input
            |> slice 0 ((input |> len) - 1)
            |> chars
            |> unique
            |> len
        );
in
{
    inherit part1 part2;
}
