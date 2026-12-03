{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;
    part1 =
        range 0 (lns |> len)
        |> map (
            idx:
            range 0 ((lns |> len))
            |> map (
                jdx:
                let
                    char = lns |> -get idx |> -get jdx;

                in
                if char == "#" then
                    range 1 ((lns |> len) - (idx |> max jdx))
                    |> map (
                        x:
                        (lns |> -get (idx + x) |> -get jdx) == "#"
                        && (lns |> -get idx |> -get (jdx + x)) == "#"
                        && (lns |> -get (idx + x) |> -get (jdx + x)) == "#"
                        |> fromBool

                    )

                    |> sum
                else
                    0
            )
            |> sum
        )
        |> sum;

    inLength =
        maxLen: y: x:
        x >= 0 && y >= 0 && y < maxLen && x < maxLen;

    part2 =
        range 0 (lns |> len)
        |> map (
            idx:
            range 0 ((lns |> len))
            |> map (
                jdx:
                # Rotation
                range 0 (
                    lns
                    |> len
                    |> sub 1
                    |> min (jdx + 1)
                )
                |> map (
                    rdx:
                    let
                        char = lns |> -get idx |> -get jdx;
                    in
                    if char == "#" then
                        range 1 ((lns |> len))
                        |> map (
                            x:
                            let
                                indexes = [
                                    [
                                        idx
                                        jdx
                                    ]
                                    [
                                        (idx + x - rdx)
                                        (jdx - rdx)
                                    ]
                                    [
                                        (idx + rdx)
                                        (jdx + x - rdx)
                                    ]
                                    [
                                        (idx + x)
                                        (jdx + x - rdx * 2)
                                    ]
                                ];
                            in
                            if indexes |> all (x: inLength (lns |> len) (first x) (last x)) then
                                if
                                    (lns |> -get (idx + x - rdx) |> -get (jdx - rdx)) == "#"
                                    && (lns |> -get (idx + rdx) |> -get (jdx + x - rdx)) == "#"
                                    && (lns |> -get (idx + x) |> -get (jdx + x - rdx * 2)) == "#"
                                then
                                    indexes |> sort
                                else
                                    [ ]
                            else
                                [ ]

                        )
                        |> filter (x: len x > 0)
                    else
                        [ ]
                )
                |> flatten
            )
            |> flatten
        )
        |> flatten
        |> sort
        |> unique
        |> len;
in
{
    inherit part1 part2;
}
