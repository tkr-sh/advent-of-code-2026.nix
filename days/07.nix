{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    lns = input |> lines;

    instruction =
        line:
        if line |> contains "is at" then

            {
                type = "at";
                values = [
                    (line |> split " " |> first)
                ]
                ++ (
                    line
                    |> split " at "
                    |> last
                    |> split ","
                    |> dbg
                    |> map (-parseInt)
                );
            }
        else if line |> contains "between" then
            let
                abc = (line |> split " is between ");
                def = (abc |> last |> split " and ");
            in
            {
                type = "between";
                values = [
                    (abc |> first)
                    (def |> first)
                    (def |> last)
                ];
            }
        else

            {
                type = "from";
                values = [
                    (line |> split " " |> first)
                    (line |> split " " |> last)
                ]
                ++ (
                    line
                    |> split " is "
                    |> last
                    |> split " from "
                    |> first
                    |> split ","
                    |> map (-parseInt)
                );
            };

    canBeResolved =
        seen: instr:
        if instr.type == "at" then
            true
        else if instr.type == "between" then
            (seen |> containsKey (instr.values |> -get 1)) && (seen |> containsKey (instr.values |> -get 2))
        else
            ((seen |> dbg) |> containsKey (instr.values |> -get 1 |> dbg) |> dbg);

    resolve =
        seen: instr:
        if instr.type == "at" then
            seen // { ${instr.values |> first} = (instr.values |> skip 1); }
        else if instr.type == "between" then
            seen
            // {
                ${instr.values |> first} = [
                    (((seen.${instr.values |> -get 1} |> -get 0) + (seen.${instr.values |> -get 2} |> -get 0)) / 2)

                    (((seen.${instr.values |> -get 1} |> -get 1) + (seen.${instr.values |> -get 2} |> -get 1)) / 2)
                ];
            }
        else
            seen
            // {
                ${instr.values |> first} = [
                    (((seen.${instr.values |> -get 1} |> -get 0) + (instr.values |> -get 2)))

                    (((seen.${instr.values |> -get 1} |> -get 1) + (instr.values |> -get 3)))
                ];
            };

    recSolve =
        seen: todos: search:
        if seen |> containsKey search then
            seen.${search}
        else
            let
                el = todos |> first;
                newTodos = todos |> skip 1;
            in
            if canBeResolved (seen |> dbg) el then
                recSolve (resolve seen el) newTodos search
            else
                recSolve seen (newTodos ++ [ el ]) search;

    part1 = (recSolve { } (lns |> map instruction) "SHOVEL") |> map (toString) |> join ",";
    part2 = input;
in
{
    inherit part1 part2;
}
