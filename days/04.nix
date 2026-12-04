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
                |> tryFold (chr) (
                    acc: el:
                    (
                        if el == "?" then
                            Some acc
                        else if acc == "?" || acc == el then
                            Some el
                        else
                            None
                    )
                )
            )
        )
        |> all isSome;

    solveLine =
        ln:
        ln
        |> chars
        |> tryFold "" (
            acc: chr:
            let
                pat = "${acc}${chr}";
            in
            if resolvePatterns ln pat then Break pat else Continue pat
        )
        |> intoValue
        |> len;

    part1 = lns |> map solveLine |> sum;

    part2 = solveLine (lns |> join "");
in
{
    inherit part1 part2;
}
