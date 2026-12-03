{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;
    size = lns |> len;

    inBounds = i: j: i >= 0 && j >= 0 && i < size && j < size;
    isSharp = i: j: inBounds i j && (lns |> -get i |> -get j) == "#";

    sharps =
        lns
        |> enumerate
        |> flatMap (
            unpack (
                i: row:
                row
                |> chars
                |> enumerate
                |> filterMap (
                    unpack (
                        j: c:
                        if c == "#" then
                            Some {
                                y = i;
                                x = j;
                            }
                        else
                            None
                    )
                )
            )
        );

    part1 =
        sharps
        |> map (
            s:
            range 1 (size - max s.x s.y)
            |> filter (d: isSharp (s.y + d) s.x && isSharp s.y (s.x + d) && isSharp (s.y + d) (s.x + d))
            |> len
        )
        |> sum;

    part2 =
        sharps
        |> enumerate
        |> map (
            unpack (
                i: a:
                sharps
                |> skip (i + 1)
                |> map (
                    b:
                    let
                        r = {
                            x = b.y - a.y;
                            y = b.x - a.x;

                        };
                    in
                    fromBool (isSharp (a.y - r.y) (a.x + r.x) && isSharp (b.y - r.y) (b.x + r.x))
                    + fromBool (isSharp (a.y + r.y) (a.x - r.x) && isSharp (b.y + r.y) (b.x - r.x))
                )
                |> sum
            )
        )
        |> sum
        |> int.div 4;
in
{
    inherit part1 part2;
}
