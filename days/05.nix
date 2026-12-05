{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    compute =
        total: op:
        let
            firstChar = op |> chars |> first;
        in
        if firstChar == "*" then
            total * (op |> skip 1 |> -parseInt)
        else if firstChar == "/" then
            total / (op |> skip 1 |> -parseInt)
        else if op |> contains "->" then
            let
                els = op |> split "->";
            in
            total
            |> toString
            |> replace (els |> first) (els |> last)
            |> -parseInt
        else if op == "oct" then
            total |> toStrRadix 8 |> -parseInt
        else if op == "bksp" then
            total / 10
        else
            (toString total) |> add (toString op) |> -parseInt;

    recFn =
        remainingDepth: todo: cache:
        if remainingDepth |> isSomeAnd (eq 0) then
            cache
        else if todo |> isEmpty then
            cache
        else
            let
                valids = todo |> flatMap (t: ins |> map (compute t) |> filter (lt 10000)) |> unique;
                newTodo = valids |> filter (v: cache |> contains v |> not) |> unique;
            in
            recFn (remainingDepth |> Option.map (sub 1)) (newTodo) (cache |> extend valids |> unique);

    ins =
        input
        |> take (input |> len |> sub 1)
        |> skip 1
        |> split "] [";

    part1 = recFn (Some 3) [ 0 ] [ ] |> unique |> sum;
    part2 = recFn None [ 0 ] [ ] |> unique |> sum;
in
{
    inherit part1 part2;
}
