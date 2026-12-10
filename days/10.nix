{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines |> map chars;
    # puzzles = lns |> split isEmpty;

    robotCoords =
        lns:
        lns
        |> enumerate
        |> map (
            unpack (
                y: chs:
                chs |> enumerate |> filterMap (unpack (x: ch: if ch == "@" then Some { inherit y x; } else None))
            )
        )
        |> flatten;

    shelterCoords =
        lns:
        lns
        |> enumerate
        |> map (
            unpack (
                y: chs:
                chs |> enumerate |> filterMap (unpack (x: ch: if ch == "S" then Some { inherit y x; } else None))
            )
        )
        |> flatten;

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

    verifiedMove =
        grid: dir: p:
        let
            newPoint = (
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
                    }
            );
        in
        if yx grid newPoint.y newPoint.x |> isNoneOr (x: x == "#") then p else newPoint;

    yx =
        grid: y: x:
        grid |> get y |> andThen (e: e |> get x);

    setYx =
        grid: y: x: c:
        grid |> set y (grid |> -get y |> set x c);

    availables =
        grid: p:
        [
            "left"
            "right"
            "top"
            "bottom"
        ]
        |> map (dir: move dir p)
        |> filter (p: yx grid p.y p.x |> isSomeAnd (ch: ch != "#"));

    recSolve =
        acc: maybeRobotCoords: grid: depth: seen:
        let
            maybeFirstRobot = maybeRobotCoords |> firstOpt;
        in
        if maybeFirstRobot |> isNone then
            Some acc
        else
            let
                firstRobot = maybeFirstRobot |> unwrap;
            in
            if yx grid firstRobot.y firstRobot.x |> isSomeAnd (ch: ch == "S") then
                recSolve (acc + depth) (maybeRobotCoords |> skip 1) grid 0 [ ]
            else
                let
                    av = availables grid (firstRobot);
                in
                if (av |> filter (p: seen |> contains p |> not) |> isEmpty) then
                    None
                else
                    av
                    |> filter (p: seen |> contains p |> not)
                    |> findMap (
                        newPoint:
                        recSolve (acc) (maybeRobotCoords |> skip 1 |> insert 0 newPoint) (grid) (depth + 1) (
                            seen |> push firstRobot
                        )
                    );

    # solvePuzzle =
    #     let
    #         part =

    #part1 =
    #    lns
    #    |> split isEmpty
    #    |> map (grid: recSolve 0 (robotCoords grid) grid 0 [ ] |> unwrap)

    #    |> product;
    # part1 = lns |> split isEmpty |> map (grid: recSolve 0 (robotCoords grid) lns 0 [ ]);
    # |> product;

    pointKey = p: "${toString p.y},${toString p.x}";
    coordsKey = coords: coords |> map pointKey |> join ";";
    beamWidth = 5000;

    recSameSolve =
        grid:
        let
            shelterKeys = shelterCoords grid |> map pointKey |> sort;
            initialCoords = robotCoords grid |> sortByKey pointKey;
            isSolved = coords: (coords |> map pointKey |> sort) == shelterKeys;
            directions = [
                "left"
                "right"
                "top"
                "bottom"
            ];
            points =
                grid
                |> enumerate
                |> flatMap (
                    unpack (
                        y: row:
                        row |> enumerate |> filterMap (unpack (x: ch: if ch == "#" then None else Some { inherit x y; }))
                    )
                );
            pointDistances =
                points
                |> map (p: [
                    (pointKey p)
                    (recSolve 0 [ p ] grid 0 [ ] |> unwrapOr 1000000)
                ])
                |> fromPairs;
            moves =
                points
                |> map (p: [
                    (pointKey p)
                    (
                        directions
                        |> map (dir: [
                            dir
                            (verifiedMove grid dir p)
                        ])
                        |> fromPairs
                    )
                ])
                |> fromPairs;
            score =
                coords:
                let
                    distances = coords |> map (p: pointDistances.${pointKey p});
                in
                (distances |> sum) + (distances |> max |> unwrap);
            search =
                successors
                    (Some {
                        frontier = [ initialCoords ];
                        depth = 0;
                        seen = {
                            ${coordsKey initialCoords} = initialCoords;
                        };
                    })
                    (
                        state:
                        if (state.frontier |> isEmpty) || (state.frontier |> any isSolved) then
                            None
                        else
                            let
                                next =
                                    state.frontier
                                    |> flatMap (
                                        coords:
                                        directions
                                        |> map (
                                            dir:
                                            let
                                                newCoords = coords |> map (p: moves.${pointKey p}.${dir}) |> sortByKey pointKey;
                                            in
                                            [
                                                (coordsKey newCoords)
                                                newCoords
                                            ]
                                        )
                                    )
                                    |> filter (pair: state.seen |> containsKey (first pair) |> not)
                                    |> fromPairs;
                                nextDepth = state.depth + 1;
                            in
                            Some {
                                frontier =
                                    next
                                    |> values
                                    |> (
                                        frontier:
                                        if (nextDepth |> rem 10) == 0 then frontier |> sortByKey score |> take beamWidth else frontier
                                    );
                                depth = nextDepth |> dbg;
                                seen = state.seen // next;
                            }
                    );
            result = last search;
        in
        if result.frontier |> any isSolved then result.depth |> dbg else panic "beam no found";

    part2 =
        lns
        |> split isEmpty
        |> map recSameSolve
        |> product
        |> dbg;
    part1 = 0;
in
{
    inherit part1 part2;
}
