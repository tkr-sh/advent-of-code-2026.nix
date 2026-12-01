{ input, rstd }:
with rstd.prelude;
let
    l = input |> lines |> map (e: e |> parseInt |> unwrap);
    s =
        l
        |> counts
        |> iter
        |> sortByKey (a: -(a |> last));
    z =
        l
        |> counts
        |> iter
        |> sortByKey (a: (a |> last));
    toInt =
        s:
        s
        |> unwrap
        |> first
        |> parseInt
        |> unwrap;
in
{
    first = (s |> get 0 |> toInt) * (s |> get 1 |> toInt) * (s |> get 2 |> toInt);

    second = (z |> get 0 |> toInt) * (z |> get 1 |> toInt) * (z |> get 2 |> toInt);
}
