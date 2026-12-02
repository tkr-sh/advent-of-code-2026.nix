{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    pat = "roygbv" |> repeat 2;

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
                                |> skip (pat |> -position acc.ch |> add 1)
                                |> -position el
                                |> add 1
                            );
                    }
                )
        |> (x: x.pos);

    /*nixfmt:disable*/
    part2 = (input |> len) * 6 - (input |> chars |> unique |> len);
in
{
    inherit part1 part2;
}
