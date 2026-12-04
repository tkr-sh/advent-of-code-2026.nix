{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;

    resolvePatterns =
        line: pattern:
        pattern
        |> chars
        |> enumerate
        |> map (
            unpack (
                idx: chr:
                line
                |> skip idx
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
                        pat = "${acc}${chr}";
                    in
                    if resolvePatterns ln pat then "x${pat}" else pat
            )
        )
        |> map (p: p |> len |> sub 1)
        |> sum;

    part2 =
        let
            line = lns |> join "";
        in
        line
        |> chars
        |> fold "" (
            acc: chr:
            if acc |> startsWith "x" then
                acc
            else
                let
                    pat = "${acc}${chr}";
                in
                if resolvePatterns line pat then "x${pat}" else pat
        )
        |> len
        |> sub 1;

in
{
    inherit part1 part2;
}
