{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;

    resolvePatterns =
        line: pattern:
        pattern
        |> chars
        |> dbg
        |> enumerate
        |> map (
            unpack (
                idx: chr:
                line
                |> skip idx
                |> dbg
                |> chars
                |> stepBy (len pattern)
                |> fold (chr) (
                    acc: el:
                    (
                        if el == "?" then
                            acc
                        else if acc == "?" then
                            el
                        else if acc == el then
                            el
                        else
                            "X"
                    )
                    |> dbg
                )
            )
        )
        |> all (x: x != "X");

    patternFits =
        line: pattern:
        pattern
        |> repeat (len line) / (len pattern)
        |> zip line
        |> all (unpack (a: b: a == b || a == "?"));

    part1 =
        lns
        |> map (
            ln:
            ln
            |> chars
            |> fold "" (
                acc: chr:
                if acc |> startsWith "x" then
                    acc
                else
                    let
                        pat = "${acc}${chr}" |> dbg;
                    in
                    if resolvePatterns ln pat then "x${pat}" else pat
            )
        )
        |> map (p: p |> len |> sub 1)
        |> sum;
    part2 = input;
in
{
    inherit part1 part2;
}
