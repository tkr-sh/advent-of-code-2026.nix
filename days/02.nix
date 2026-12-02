{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    pat = "roygbv";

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
                        pos =
                            acc.pos
                            + (
                                pat
                                |> repeat 2
                                |> skip ((pat |> -position acc.ch) + 1)
                                |> -position el
                            )
                            + 1;
                    }
                )
        |> (x: x.pos);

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
