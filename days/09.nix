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
                                        availableToChar av
                                    else
                                        None;
                                blockedChar = 
                                    if bl |> len |> eq 2 then
                                        blockedToChar bl
                                    else
                                        None;
                            in
                            (if availableChar |> isSome then
                                availableChar |> unwrap
                            else if blockedChar |> isSome then
                                blockedChar |> unwrap
                            else
                                c)
                        else
                            c
                    )
                )

            )
        );


    solvePassFromPoint =
        grid: point:
        [
            {
                x = point.x;
                y = point.y - 1;
            }
            {
                x = point.x;
                y = point.y + 1;
            }
            {
                x = point.x + 1;
                y = point.y;
            }
            {
                x = point.x - 1;
                y = point.y;
            }
        ]
        |> map (p:
            if yx grid p.y p.x |> isSomeAnd (e: e == ".") then
                let
                    av = availables grid p.y p.x;
                    bl = blocked grid p.y p.x;
                    availableChar = 
                        if av |> len |> eq 2 then
                            availableToChar av
                        else
                            None;
                    blockedChar = blockedToChar bl;
                in
                (if availableChar |> isSome then availableChar else blockedChar)
                |> Option.map (ch: { inherit ch; point = p; })
            else
                None
        );

    recSolvePoint = grid: point:
        let  
            changes = solvePassFromPoint grid point |> filterMap (x: x);
            newGrid = changes |> fold grid (acc: diff: setYx acc diff.point.y diff.point.x diff.ch);
        in 
            if changes == [ ] then
                grid
            else
                changes |> fold newGrid (acc: diff: recSolvePoint acc diff.point);

    traceEnd =
        grid: start: dir:
        successors
            (Some {
                point = move dir start;
                from = reverseDirection dir;
            })
            (
                s:
                let
                    conns = yx grid s.point.y s.point.x |> unwrapOr "#" |> connections;
                in
                if conns |> contains s.from then
                    let
                        out = conns |> -find (d: d != s.from);
                    in
                    Some {
                        point = move out s.point;
                        from = reverseDirection out;
                    }
                else
                    None
            )
        |> last
        |> (s: if yx grid s.point.y s.point.x |> isSomeAnd (e: e == ".") then Some s.point else None);

    loopBlocked =
        grid: y: x:
        let
            av = availables grid y x;
            point = { inherit x y; };
        in
        if av |> len |> eq 1 then
            let
                end = traceEnd grid point (av |> first);
            in
            ["left" "right" "bottom" "top"] |> filter (d: end |> isSomeAnd (x: x == move d point))
        else
            [ ];
    loopPass =
        grid:
        grid
        |> enumerate
        |> flatMap (
            unpack (
                y: line:
                line
                |> enumerate
                |> filter (unpack (x: ch: ch == "."))
                |> filterMap (
                    unpack (
                        x: _:
                        let
                            point = { inherit x y; };
                            extra = loopBlocked grid y x |> dbg;
                            bl = blocked grid y x ++ extra;
                        in
                        if extra |> isEmpty then
                            None
                        else
                            ["left" "right" "bottom" "top"]
                            |> filter (d: bl |> contains d)
                            |> blockedToChar
                            |> Option.map (ch: { inherit ch point; })
                    )
                )
            )
        );

    recSolveLoop =
        grid:
        let
            changes = loopPass grid;
            newGrid = changes |> fold grid (acc: diff: setYx acc diff.point.y diff.point.x diff.ch);
        in
        if changes |> isEmpty then
            grid
        else
            recSolveLoop (changes |> fold newGrid (acc: diff: recSolvePoint acc diff.point));

        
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

    availableToChar = list: availableToCharMap |> get (list |> join ",");
    availableToCharMap = {
        ${[ "left" "right" ] |> join ","} = "-";
        ${[ "left" "top" ]|> join ","} = "J";
        ${[ "left" "bottom" ]|> join ","} = "7";
        ${[ "right" "top" ]|> join ","} = "L";
        ${[ "right" "bottom" ]|> join ","} = "F";
        ${[ "top" "bottom" ]|> join ","} = "|";
    };

    blockedToChar = list: blockedToCharMap |> get (list |> join ",");
    blockedToCharMap = {
        ${[ "bottom" "top" ] |> join ","} = "-";
        ${[ "right" "bottom" ]|> join ","} = "J";
        ${[ "right" "top" ]|> join ","} = "7";
        ${[ "left" "bottom" ]|> join ","} = "L";
        ${[ "left" "top" ]|> join ","} = "F";
        ${[ "left" "right" ]|> join ","} = "|";
    };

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
        let
            classify =
                s:
                let
                    c = yx grid s.point.y s.point.x;
                in
                if c |> isNone then
                    Some false
                else
                    let
                        someC = c |> unwrap;
                        tileConnections = connections someC;
                    in
                    if someC == "." then
                        Some true
                    else if someC == "#" then
                        Some false
                    else if tileConnections |> contains s.fromDir |> not then
                        Some false
                    else if s.point == start && s.steps > 0 then
                        Some (s.steps == lenRailCells)
                    else
                        None;
            states =
                successors
                    (Some {
                        point = start;
                        fromDir = connections (yx grid start.y start.x |> unwrap) |> first;
                        steps = 0;
                    })
                    (
                        s:
                        if classify s |> isSome then
                            None
                        else
                            let
                                tileConnections = yx grid s.point.y s.point.x |> unwrap |> connections;
                                newDirection = tileConnections |> -find (ch: ch != s.fromDir);
                            in
                            Some {
                                point = move newDirection s.point;
                                fromDir = newDirection |> reverseDirection;
                                steps = s.steps + 1;
                            }
                    );
        in
        classify (last states) |> unwrap;

    # recIsSingleLoop =
    #     grid: start: point: fromDir: steps:
    #     let
    #         c = yx grid point.y point.x ;
    #     in
    #     if (steps |> gt (-1)) && (c |> isNone) then
    #         # ttechnically not a full loop but makes us win time
    #         false |> dbg
    #     else
    #         let
    #             someC = c |> unwrap;
    #             tileConnections = connections someC;
    #         in
    #         if someC == "." then
    #             true|> dbg
    #         # ttechnically not a full loop but makes us win time
    #         else if someC == "#" then
    #             false|> dbg
    #         else if tileConnections |> contains fromDir |> not then
    #             false |> dbg
    #         else if point == start && (steps) > 0 then
    #             steps == lenRailCells |> dbg
    #         else
    #             let
    #                 newDirection = tileConnections |> -find (ch: ch != fromDir);
    #             in
    #             recIsSingleLoop grid start (move newDirection point) (newDirection |> reverseDirection) (steps + 1);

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
                |> map (availableToChar * unwrap);
        };

    betterChoice =
        choice: best:
        let
            choiceCount = choice.candidates |> len;
            bestCount = best.candidates |> len;
        in
        choiceCount < bestCount
        || (choiceCount == bestCount && choice.constrainedness > best.constrainedness);

    remainingDots = grid: grid |> map (l: l |> fold 0 (acc: c:  acc + (c == "." |> fromBool))) |> sum;

    recSolveGuess =
        grid: depth:
        let
            choices =
                grid
                |> enumerate
                # |> (x: if depth |> rem 10 |> eq 0 then "At depth: ${toString depth}, remaining ${remainingDots grid |> toString }" |> dbg |> chars |> filter (x: false) |> extend x else x)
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
        if choices |> isEmpty then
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
                |> map (ch: recSolvePoint (setYx grid point.y point.x ch) point |> recSolveLoop)
                |>  dbg
                |> filter (grid: isSingleLoop grid point)
                |> map (grid: recSolveGuess (grid) (depth + 1))
                |> find (isSome)
                |> flatten
                |> Option.andThen (grid: if isSingleLoop grid point then Some grid else None);

    part2 =
        (recSolveGuess (recSolve grid) 0)
        |> unwrap
        |> map (e: e |> dbg)
        |> gridToScore;
    # part2 = (recSolveGuess (recSolve grid)) |> unwrap |> map (e: e |> dbg);

in
{
    inherit part1 part2;
}
