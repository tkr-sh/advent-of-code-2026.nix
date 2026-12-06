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
                    |> fold { frontier = [ ]; inherit distances; } (
                        acc: id:
                        let
                            unseen = ids.${id} |> filter (near: !(acc.distances |> containsKey near));
                            distance = acc.distances.${id} + 1;
                        in
                        {
                            frontier = acc.frontier ++ unseen;
                            distances =
                                unseen
                                |> fold acc.distances (
                                    allDistances: near: allDistances // { ${near} = distance; }
                                );
                        }
                    );
            in
            bfs next.frontier next.distances;

    corners = ids |> keys |> filter (id: ids.${id} |> len |> eq 2);

    distances =
        bfs corners (
            corners
            |> fold { } (acc: id: acc // { ${id} = 0; })
        );

    part1 =
        ids
        |> keys
        |> fold (first corners) (
            center: id:
            if distances.${id} > distances.${center} then id else center
        );
    part2 = input;
in
{
    inherit part1 part2;
}
