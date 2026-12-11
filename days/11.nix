{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    instr = input |> lines;

    ifHandle =
        acc: line:
        if line |> contains "if" then
            let
                ifPart = line |> split "if";
            in
            if
                (
                    ifPart
                    |> last
                    |> replace "acc" (builtins.toString acc)
                    |> eval
                ) == true
            then
                evalLine acc (ifPart |> first)
            else
                acc
        else
            evalLine acc line;

    evalLine =
        acc: line:
        line
        |> split "="
        |> last
        |> dbg
        |> replace "acc" (builtins.toString acc)
        |> dbg
        |> eval;

    eval = expr: import (builtins.toFile "expr.nix" expr);

    part1 = instr |> fold 2026 ifHandle;

    part2 = input;
in
{
    inherit part1 part2;
}
