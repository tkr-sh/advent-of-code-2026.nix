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
            newGrid = solvePass grid;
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

    dbgGrid = grid: grid |> map (dbg) |> take (grid |> len);

    connections =
        ch:
        if ch == "|" then
            [
                "top"
                "bottom"
            ]
        else if ch == "-" then
            [
                "left"
                "right"
            ]
        else if ch == "F" then
            [
                "right"
                "bottom"
            ]
        else if ch == "7" then
            [
                "left"
                "bottom"
            ]
        else if ch == "L" then
            [
                "right"
                "top"
            ]
        else if ch == "J" then
            [
                "left"
                "top"
            ]
        else
            [ ];

    move =
        dir: p:
        if dir == "left" then
            {
                inherit (p) y;
                x = p.x - 1;
            }
        else if dir == "right" then
            {
                inherit (p) y;
                x = p.x + 1;
            }
        else if dir == "top" then
            {
                inherit (p) x;
                y = p.y - 1;
            }
        else
            {
                inherit (p) x;
                y = p.y + 1;
            };

    reverseDirection =
        dir:
        {
            "right" = "left";
            "left" = "right";
            "top" = "bottom";
            "bottom" = "top";
        }
        .${dir};

    lenRailCells =
        (grid |> len) * (grid |> first |> len) - (grid |> map (e: e |> filter (c: c == "#") |> len) |> sum);

    isSingleLoop =
        grid: start:
        recIsSingleLoop grid start start (connections (yx grid start.y start.x |> unwrap) |> first) 0;

    recIsSingleLoop =
        grid: start: point: fromDir: steps:
        let
            c = yx grid point.y point.x;
        in
        if c |> isNone then
            # ttechnically not a full loop but makes us win time
            false
        else
            let
                someC = c |> unwrap;
                tileConnections = connections someC;
            in
            if someC == "." then
                true
            # ttechnically not a full loop but makes us win time
            else if someC == "#" then
                false
            else if tileConnections |> contains fromDir |> not then
                false
            else if point == start && steps > 0 then
                steps == lenRailCells
            else
                let
                    newDirection = tileConnections |> -find (ch: ch != fromDir);
                in
                recIsSingleLoop grid start (move newDirection point) (newDirection |> reverseDirection) (steps + 1);

    choiceAt =
        grid: y: x:
        let
            point = { inherit x y; };
            tries = possibleSolutions grid y x;
            mustBe = availables grid y x;
        in
        {
            inherit point;
            constrainedness = (4 - (tries |> len)) + (mustBe |> len);
            candidates =
                tries
                |> combinations 2
                |> filter (comb: comb |> isSuperset mustBe)
                |> map availableToChar;
        };

    betterChoice =
        choice: best:
        let
            choiceCount = choice.candidates |> len;
            bestCount = best.candidates |> len;
        in
        choiceCount < bestCount
        || (choiceCount == bestCount && choice.constrainedness > best.constrainedness);

    recSolveGuess =
        grid:
        let
            choices =
                grid
                |> enumerate
                |> flatMap (
                    unpack (
                        y: line:
                        line
                        |> enumerate
                        |> filter (unpack (x: ch: ch == "."))
                        |> map (unpack (x: ch: choiceAt grid y x))
                    )
                );
        in
        if choices == [ ] then
            Some grid
        else
            let
                best =
                    choices |> fold (choices |> first) (acc: choice: if betterChoice choice acc then choice else acc);
                point = best.point;
            in
            if best.candidates == [ ] then
                None
            else
                best.candidates
                |> map (ch: recSolve (setYx grid point.y point.x ch))
                |> filter (grid: isSingleLoop grid point)
                |> map (grid: recSolveGuess (grid |> dbgGrid))
                |> find (e: e |> isSome)
                |> flatten
                |> Option.andThen (grid: if isSingleLoop grid point then Some grid else None);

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
