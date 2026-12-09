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

    possibleSolutions =
        grid: y: x:
        let
            bl = blocked grid y x;
        in
        [
            "left"
            "right"
            "top"
            "bottom"
        ]
        |> filter (e: bl |> contains e |> not);

    availableToChar =
        av:
        if
            av == [
                "left"
                "right"
            ]
        then
            "-"
        else if
            av == [
                "left"
                "top"
            ]
        then
            "J"
        else if
            av == [
                "left"
                "bottom"
            ]
        then
            "7"
        else if
            av == [
                "right"
                "top"
            ]
        then
            "L"
        else if
            av == [
                "right"
                "bottom"
            ]
        then
            "F"
        else if
            av == [
                "top"
                "bottom"
            ]
        then
            "|"
        else
            "X";

    setYx =
        grid: y: x: c:
        grid |> set y (grid |> -get y |> set x c);

    dbgGrid =
        grid:
        grid
        |> dbg
        |> map (dbg)
        |> take (grid |> len);

    recSolveGuess =
        grid:
        let
            maybePoint =
                grid
                |> dbgGrid
                |> enumerate
                |> findMap (
                    unpack (
                        y: line:
                        let
                            xch = line |> enumerate |> find (unpack (x: ch: ch == "."));
                        in
                        if xch |> isSome then
                            Some {
                                x = xch |> unwrap |> first;
                                y = y;
                            }
                        else
                            None

                    )
                );

        in
        if maybePoint |> isNone then
            Some grid
        else
            let
                point = maybePoint |> unwrap;
                tries = possibleSolutions grid (point.y) (point.x) |> dbg;
                mustBe = availables grid (point.y) (point.x);
            in
            if (tries |> len |> lt 2) && (mustBe |> len |> lt 3) then
                None
            else
                tries
                |> combinations 2
                |> filter (comb: comb |> isSuperset mustBe)
                |> map (lst: recSolveGuess (setYx grid point.y point.x (availableToChar lst)))
                |> find (e: e |> isSome)
                |> flatten;

    part2 =
        (recSolveGuess (recSolve grid))
        |> unwrap
        |> map (e: e |> dbg)
        |> gridToScore;
    # part2 = (recSolveGuess (recSolve grid)) |> unwrap |> map (e: e |> dbg);
in
{
    inherit part1 part2;
}
