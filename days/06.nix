{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    ids =
        input
        |> lines
        |> fold { } (
            acc: x:
            let
                y = x |> split "-";
                key = y |> first;
                ids = y |> last |> split ",";
            in
            ids
            |> fold (acc |> andModifyOrInsert key (x: x |> extend ids |> unique) ids) (
                total: id: total |> andModifyOrInsert id (x: x |> push key |> unique) [ key ]
            )
        );

    bfs =
        frontier: distances:
        if frontier |> isEmpty then
            distances
        else
            let
                next =
                    frontier
                    |>
                        fold
                            {
                                frontier = [ ];
                                inherit distances;
                            }
                            (
                                acc: id:
                                let
                                    unseen = ids.${id} |> filter (near: !(acc.distances |> containsKey near));
                                    distance = acc.distances.${id} + 1;
                                in
                                {
                                    frontier = acc.frontier ++ unseen;
                                    distances =
                                        unseen |> fold acc.distances (allDistances: near: allDistances // { ${near} = distance; });
                                }
                            );
            in
            bfs next.frontier next.distances;

    corners = ids |> keys |> filter (id: ids.${id} |> len |> eq 2);

    distances = bfs corners (corners |> fold { } (acc: id: acc // { ${id} = 0; }));

    xy = x: y: { inherit x y; };

    # anchors = {
    #     "1" = xy 11 20;
    #     "2" = xy 10 22;
    #     "3" = xy 12 20;
    # };
    # target = "7";

    anchors = {
        "1" = xy 47 30;
        "2" = xy 29 59;
        "3" = xy 56 35;
    };
    target = "2026";

    part1 =
        ids
        |> keys
        |> fold (first corners) (center: id: if distances.${id} > distances.${center} then id else center);

    anchorDistances =
        anchors |> keys |> fold { } (acc: id: acc // { ${id} = bfs [ id ] { ${id} = 0; }; });

    manhattan = a: b: abs (a.x - b.x) + abs (a.y - b.y);

    nearby = point: [
        (xy (point.x + 1) point.y)
        (xy (point.x - 1) point.y)
        (xy point.x (point.y + 1))
        (xy point.x (point.y - 1))
    ];

    coordinateBfs =
        frontier: coordinates:
        if frontier |> isEmpty then
            coordinates
        else
            let
                next =
                    frontier
                    |>
                        fold
                            {
                                frontier = [ ];
                                inherit coordinates;
                            }
                            (
                                acc: parent:
                                ids.${parent}
                                |> filter (id: acc.coordinates |> containsKey id |> not)
                                |> fold acc (
                                    state: id:
                                    let
                                        knownNeighbors = ids.${id} |> filter (near: state.coordinates |> containsKey near);
                                        options =
                                            knownNeighbors
                                            |> flatMap (near: nearby state.coordinates.${near})
                                            |> unique
                                            |> filter (
                                                point:
                                                (knownNeighbors |> all (near: manhattan point state.coordinates.${near} == 1))
                                                && (
                                                    anchors
                                                    |> keys
                                                    |> all (anchor: manhattan point anchors.${anchor} == anchorDistances.${anchor}.${id})
                                                )
                                            );
                                    in
                                    if options |> len |> eq 1 then
                                        {
                                            frontier = state.frontier ++ [ id ];
                                            coordinates = state.coordinates // {
                                                ${id} = first options;
                                            };
                                        }
                                    else
                                        state
                                )
                            );
            in
            coordinateBfs next.frontier next.coordinates;

    point = coordinateBfs (anchors |> keys) anchors |> (coordinates: coordinates.${target});
    part2 = "${toString point.x},${toString point.y}";
in
{
    inherit part1 part2;
}
