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

    solveLine =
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
        |> len
        |> sub 1;

    part1 = lns |> map solveLine |> sum;

    part2 = solveLine (lns |> join "");
in
{
    inherit part1 part2;
}
