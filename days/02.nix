{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    chainAfter =
        currentCh: startCh:
        "roygbv"
        |> repeat 2
        |> chars
        |> skip (("roygbv" |> -position startCh) + 1)
        |> -position (ch: ch == currentCh);

    part1 =
        input
        |> chars
        |>
            fold
                {
                    ch = "r";
                    pos = 0;
                }
                (
                    acc: el: {
                        ch = el;
                        pos = acc.pos + (chainAfter el acc.ch) + 1;
                    }
                );

    part2 =
        (input |> len) * 6
        - (
            input
            |> chars
            |> unique
            |> len
        );
in
{
    inherit part1 part2;
}
