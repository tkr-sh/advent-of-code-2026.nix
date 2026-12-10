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
            maybeFirstRobot = maybeRobotCoords |> firstOpt |> dbg;
        in
        if maybeFirstRobot |> isNone then
            Some acc |> dbg
        else
            let
                firstRobot = maybeFirstRobot |> unwrap;
            in
            if yx grid firstRobot.y firstRobot.x |> isSomeAnd (ch: ch == "S") then
                recSolve (acc + depth |> dbg) (maybeRobotCoords |> skip 1 |> dbg) grid 0 [ ]
            else
                let
                    av = availables grid (firstRobot |> dbg) |> dbg;
                in
                if
                    (
                        (
                            move "right" firstRobot
                            |> dbg
                            |> dbg
                            |> dbg
                            |> dbg
                            |> (p: grid |> get p.y |> dbg)
                            |> dbg
                        ) == "blkkfdf"
                    )
                    || (av |> filter (p: seen |> contains p |> not) |> isEmpty)
                then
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

    part1 =
        lns
        |> split isEmpty
        |> map (grid: recSolve 0 (robotCoords grid) grid 0 [ ] |> unwrap)

        |> fold 1 (acc: x: acc * x);
    # part1 = lns |> split isEmpty |> map (grid: recSolve 0 (robotCoords grid) lns 0 [ ]);
    # |> fold 1 (acc: x: acc * x);
    part2 = input;
in
{
    inherit part1 part2;
}
