{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    compute =
        total: e:
        let
            firstChar = e |> chars |> first;
        in
        if firstChar == "*" then
            total * (e |> skip 1 |> -parseInt)
        else if firstChar == "/" then
            total / (e |> skip 1 |> -parseInt)
        else if e |> contains "->" then
            let
                abc = e |> split "->";
            in
            total
            |> toString
            |> replace (abc |> first) (abc |> last)
            |> -parseInt
        else if e == "oct" then
            total |> toStrRadix 8 |> -parseInt
        else if e == "bksp" && total >= 10 then
            total / 10
        else if e == "bksp" then
            0
        else if total == 0 then
            e |> -parseInt
        else
            "${toString total}${toString e}" |> -parseInt;

    recFn =
        remainingDepth: todo: cache:
        if (remainingDepth |> isSomeAnd (eq 0)) then
            cache
        else if todo |> isEmpty then
            cache
        else
            let
                valids = todo |> flatMap (t: ins |> map (x: compute t x) |> filter (x: x < 10000)) |> unique;
                newTodo = valids |> filter (v: cache |> contains v |> not) |> unique;
            in
            recFn (remainingDepth |> Option.map (sub 1)) (newTodo) (cache |> extend valids |> unique);

    ins =
        input
        |> skip 1
        |> take (input |> len |> sub 2)
        |> split "] [";

    part1 = recFn (Some 3) [ 0 ] [ ] |> unique |> sum;
    part2 = recFn None [ 0 ] [ ] |> unique |> sum;
in
{
    inherit part1 part2;
}
