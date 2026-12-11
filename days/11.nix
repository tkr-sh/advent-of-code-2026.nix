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
        |> replace "acc" (builtins.toString acc)
        |> eval;

    eval = expr: import (builtins.toFile "expr.nix" expr);

    solve =
        eqs: lns:
        lns
        |> fold eqs (
            eqs: line:
            let
                isIfPart = line |> contains "if";
                newEqs =
                    if isIfPart then
                        let
                            ifSplit = line |> split "if";
                            ifPart = ifSplit |> last;
                            number =
                                ifPart
                                |> split " "
                                |> last
                                |> -parseInt;
                            op = buildOp (ifSplit |> first);
                        in
                        eqs |> flatMap (e: cond e number op (ifPart |> contains "<"))
                    else
                        eqs |> map (e: invertOpToRange e (buildOp line));
                merged = if isIfPart then mergeRanges newEqs else newEqs;
            in
            merged |> inspect (e: e.from + e.to)
        );

    buildOp = line: {
        mul = (if line |> contains "- acc" then -1 else 1);
        add = (
            line
            |> split "="
            |> last
            |> replace "acc" "0"
            |> eval
        );
    };

    invertOpToRange =
        e: op:
        if op.mul == -1 then
            {
                from = op.add - e.to;
                to = op.add - e.from;
            }
        else
            {
                from = e.from - op.add;
                to = e.to - op.add;
            };

    cond =
        e: number: op: isLess:
        let
            inverted = invertOpToRange e op;
            active = {
                from = if isLess then inverted.from else max inverted.from (number + 1);
                to = if isLess then min inverted.to (number - 1) else inverted.to;
            };
            inactive = {
                from = if isLess then max e.from number else e.from;
                to = if isLess then e.to else min e.to number;
            };
        in
        [
            active
            inactive
        ]
        |> filter (e: e.from <= e.to);

    mergeRanges =
        ranges:
        let
            sorted = ranges |> sortByKey (e: e.from);
        in
        if (sorted |> len |> le 1) then
            sorted
        else
            let
                states =
                    sorted
                    |> skip 1
                    |>
                        scan
                            {
                                current = first sorted;
                                finished = None;
                            }
                            (
                                acc: e:
                                if e.from <= acc.current.to + 1 then
                                    {
                                        current = {
                                            from = acc.current.from;
                                            to = max acc.current.to e.to;
                                        };
                                        finished = None;
                                    }
                                else
                                    {
                                        current = e;
                                        finished = Some acc.current;
                                    }
                            );
                finished = states |> filterMap (state: state.finished);
                current = (last states).current;
            in
            finished |> push current;

    part1 = instr |> fold 2026 ifHandle;

    part2 =
        solve [
            {
                from = 2026;
                to = 2026;
            }
        ] (instr |> rev)
        |> map (e: e.to - e.from + 1)
        |> sum;
in
{
    inherit part1 part2;
}
