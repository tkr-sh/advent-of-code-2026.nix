{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    grid = input |> lines |> map (chars);

    solvePass =
        grid:
        grid
        |> enumerate
        |> map (
            unpack (
                y: line:
                line
                |> enumerate
                |> map (
                    unpack (
                        x: c:
                        if c == "." then
                            let
                                av = availables (grid) (y) (x);
                                bl = blocked grid y x;
                                availableChar =
                                    if av |> len |> eq 2 then
                                        if
                                            av == [
                                                "left"
                                                "right"
                                            ]
                                        then
                                            Some "-"
                                        else if
                                            av == [
                                                "left"
                                                "top"
                                            ]
                                        then
                                            Some "J"
                                        else if
                                            av == [
                                                "left"
                                                "bottom"
                                            ]
                                        then
                                            Some "7"
                                        else if
                                            av == [
                                                "right"
                                                "top"
                                            ]
                                        then
                                            Some "L"
                                        else if
                                            av == [
                                                "right"
                                                "bottom"
                                            ]
                                        then
                                            Some "F"
                                        else if
                                            av == [
                                                "top"
                                                "bottom"
                                            ]
                                        then
                                            Some "|"
                                        else
                                            None
                                    else
                                        None;
                            in
                            if availableChar |> isSome then
                                availableChar |> unwrap
                            else if
                                bl == [
                                    "left"
                                    "right"
                                ]
                            then
                                "|"
                            else if
                                bl == [
                                    "left"
                                    "top"
                                ]
                            then
                                "F"
                            else if
                                bl == [
                                    "left"
                                    "bottom"
                                ]
                            then
                                "L"
                            else if
                                bl == [
                                    "right"
                                    "top"
                                ]
                            then
                                "7"
                            else if
                                bl == [
                                    "right"
                                    "bottom"
                                ]
                            then
                                "J"
                            else if
                                bl == [
                                    "bottom"
                                    "top"
                                ]
                            then
                                "-"
                            else
                                c
                        else
                            c
                    )
                )

            )
        );

    yx =
        grid: y: x:
        grid |> get y |> andThen (e: e |> get x);

    availables =
        grid: y: x:
        # left
        [ ]
        ++ (
            if yx grid y (x - 1) |> isSomeAnd (e: e == "-" || e == "L" || e == "F") then [ "left" ] else [ ]
        )
        ++ (
            if yx grid y (x + 1) |> isSomeAnd (e: e == "-" || e == "J" || e == "7") then [ "right" ] else [ ]
        )
        ++ (if yx grid (y - 1) x |> isSomeAnd (e: e == "|" || e == "7" || e == "F") then [ "top" ] else [ ])
        ++ (
            if yx grid (y + 1) x |> isSomeAnd (e: e == "|" || e == "J" || e == "L") then [ "bottom" ] else [ ]
        );

    blocked =
        grid: y: x:
        # left
        ([ ])
        ++ (
            if yx grid y (x - 1) |> isNoneOr (e: e == "#" || e == "J" || e == "7" || e == "|") then
                [ "left" ]
            else
                [ ]
        )
        ++ (
            if yx grid y (x + 1) |> isNoneOr (e: e == "#" || e == "L" || e == "F" || e == "|") then
                [ "right" ]
            else
                [ ]
        )
        ++ (
            if yx grid (y + 1) x |> isNoneOr (e: e == "#" || e == "7" || e == "F" || e == "-") then
                [ "bottom" ]
            else
                [ ]
        )
        ++ (
            if yx grid (y - 1) x |> isNoneOr (e: e == "#" || e == "J" || e == "L" || e == "-") then
                [ "top" ]
            else
                [ ]
        );
    # solve

    recSolve =
        grid:
        let
            newGrid = solvePass grid |> dbg;
        in
        if grid == newGrid then newGrid else recSolve newGrid;

    charToScore =
        ch:
        {
            "|" = 2;
            "-" = 3;
            "F" = 5;
            "7" = 7;
            "L" = 11;
            "J" = 13;
            "#" = 0;
            "." = 0;
        }
        .${ch};
    gridToScore =
        grid:
        grid
        |> enumerate
        |> map (
            unpack (
                y: line:
                line
                |> enumerate
                |> map (unpack (x: c: (charToScore c) * (1 + (x * 1000) + y)))
                |> sum
            )
        )
        |> sum;

    part1 = (recSolve grid) |> gridToScore;
    # part1 = (recSolve grid) |> map (e: e |> concat |> dbg);
    # part1 = availables (recSolve grid) 6 9;
    # |> dbg;
    part2 = input;
in
{
    inherit part1 part2;
}
