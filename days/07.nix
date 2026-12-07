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
        seen: todos: instr:
        if instr.type == "at" then
            true
        else if instr.type == "between" then
            (
                (seen |> dbg |> containsKey (instr.values |> -get 1))
                && (seen |> containsKey (instr.values |> -get 2))
                || (seen |> containsKey (instr.values |> -get 2)) && (seen |> containsKey (instr.values |> -get 0))
                || (seen |> containsKey (instr.values |> -get 1)) && (seen |> containsKey (instr.values |> -get 0))
            )
            || (
                (
                    (seen |> containsKey (instr.values |> -get 2))
                    || (seen |> containsKey (instr.values |> -get 0))
                    || ((seen |> dbg) |> containsKey (instr.values |> -get 1))
                    |> dbg
                )
                && (
                    todos
                    |> dbg
                    |> any (
                        todo:
                        todo.type == "from"
                        && (
                            todo.values
                            |> take 2
                            |> intersection instr.values
                            |> len
                            |> eq 2
                        )
                    )
                    |> dbg
                )
            )

        else

            ((seen) |> containsKey (instr.values |> -get 1))
            || ((seen) |> containsKey (instr.values |> -get 0));

    resolve =
        seen: todos: instr:
        if instr.type == "at" then
            seen // { ${instr.values |> first} = (instr.values |> skip 1); }
        else if instr.type == "between" then
            let
                a = seen |> containsKey (instr.values |> -get 0);
                b = seen |> containsKey (instr.values |> -get 1);
                c = seen |> containsKey (instr.values |> -get 2);

            in

            if b && c then

                seen
                // {
                    ${instr.values |> first} = [
                        (((seen.${instr.values |> -get 1} |> -get 0) + (seen.${instr.values |> -get 2} |> -get 0)) / 2)

                        (((seen.${instr.values |> -get 1} |> -get 1) + (seen.${instr.values |> -get 2} |> -get 1)) / 2)
                    ];
                }
            else if a && c then
                seen
                // {
                    ${instr.values |> -get 1} = [
                        ((2 * (seen.${instr.values |> -get 0} |> -get 0)) - (seen.${instr.values |> -get 2} |> -get 0))

                        ((2 * (seen.${instr.values |> -get 0} |> -get 1)) - (seen.${instr.values |> -get 2} |> -get 1))
                    ];
                }
            else if b && a then
                seen
                // {
                    ${instr.values |> -get 2} = [
                        ((2 * (seen.${instr.values |> -get 0} |> -get 0)) - (seen.${instr.values |> -get 1} |> -get 0))

                        ((2 * (seen.${instr.values |> -get 0} |> -get 1)) - (seen.${instr.values |> -get 1} |> -get 1))
                    ];
                }
            else
                let
                    todo =
                        todos
                        |> -find (
                            todo:
                            todo.type == "from"
                            && (
                                todo.values
                                |> take 2
                                |> intersection instr.values
                                |> len
                                |> eq 2
                            )
                        );

                    names = instr.values;
                    source = todo.values |> -get 1;
                    delta = todo.values |> skip 2;

                    indexOf =
                        name:
                        if name == (names |> -get 0) then
                            0
                        else if name == (names |> -get 1) then
                            1
                        else
                            2;

                    destIndex = indexOf (todo.values |> -get 0);
                    sourceIndex = indexOf source;
                    knownIndex =
                        if a then
                            0
                        else if b then
                            1
                        else
                            2;

                    coeffAt =
                        index:
                        [
                            2
                            (-1)
                            (-1)
                        ]
                        |> -get index;
                    destCoeff = coeffAt destIndex;

                    coeffs = [
                        (
                            if destIndex == 0 then
                                0
                            else if sourceIndex == 0 then
                                (coeffAt 0) + (coeffAt destIndex)
                            else
                                coeffAt 0
                        )
                        (
                            if destIndex == 1 then
                                0
                            else if sourceIndex == 1 then
                                (coeffAt 1) + (coeffAt destIndex)
                            else
                                coeffAt 1
                        )
                        (
                            if destIndex == 2 then
                                0
                            else if sourceIndex == 2 then
                                (coeffAt 2) + (coeffAt destIndex)
                            else
                                coeffAt 2
                        )
                    ];

                    vectorGet = vector: index: vector |> -get index;
                    vectorAdd = x: y: [
                        ((vectorGet x 0) + (vectorGet y 0))
                        ((vectorGet x 1) + (vectorGet y 1))
                    ];
                    vectorScale = scalar: vector: [
                        (scalar * (vectorGet vector 0))
                        (scalar * (vectorGet vector 1))
                    ];

                    baseSeen =
                        if knownIndex == destIndex then
                            seen
                            // {
                                ${source} = [
                                    ((vectorGet seen.${names |> -get knownIndex} 0) - (delta |> -get 0))
                                    ((vectorGet seen.${names |> -get knownIndex} 1) - (delta |> -get 1))
                                ];
                            }
                        else
                            seen;

                    isKnown = name: baseSeen |> containsKey name;
                    unknownIndex =
                        if destIndex != 0 && !(isKnown (names |> -get 0)) then
                            0
                        else if destIndex != 1 && !(isKnown (names |> -get 1)) then
                            1
                        else
                            2;

                    unknownValue =
                        let
                            term =
                                index:
                                if (index == unknownIndex) || ((coeffs |> -get index) == 0) then
                                    [
                                        0
                                        0
                                    ]
                                else
                                    vectorScale (coeffs |> -get index) (baseSeen.${names |> -get index});
                            knownSum = vectorAdd (vectorAdd (term 0) (term 1)) (term 2);
                        in
                        [
                            (
                                (
                                    (
                                        [
                                            (-destCoeff * (delta |> -get 0))
                                            (-destCoeff * (delta |> -get 1))
                                        ]
                                        |> -get 0
                                    )
                                    - (vectorGet knownSum 0)
                                )
                                / (coeffs |> -get unknownIndex)
                            )
                            (
                                (
                                    (
                                        [
                                            (-destCoeff * (delta |> -get 0))
                                            (-destCoeff * (delta |> -get 1))
                                        ]
                                        |> -get 1
                                    )
                                    - (vectorGet knownSum 1)
                                )
                                / (coeffs |> -get unknownIndex)
                            )
                        ];

                    valueAt =
                        index:
                        if index == destIndex then
                            vectorAdd (if isKnown source then baseSeen.${source} else unknownValue) delta
                        else if index == sourceIndex then
                            (if isKnown source then baseSeen.${source} else unknownValue)
                        else if index == unknownIndex then
                            unknownValue
                        else
                            baseSeen.${names |> -get index};
                in
                seen
                // (
                    [
                        0
                        1
                        2
                    ]
                    |> map (index: [
                        (names |> -get index)
                        (valueAt index)
                    ])
                    |> collectAttrs
                )

        else if (seen |> containsKey (instr.values |> -get 1)) then
            seen
            // {
                ${instr.values |> first} = [
                    (((seen.${instr.values |> -get 1} |> -get 0) + (instr.values |> -get 2)))

                    (((seen.${instr.values |> -get 1} |> -get 1) + (instr.values |> -get 3)))
                ];
            }
        else
            seen
            // {
                ${instr.values |> -get 1} = [
                    (((seen.${instr.values |> -get 0} |> -get 0) - (instr.values |> -get 2)))

                    (((seen.${instr.values |> -get 0} |> -get 1) - (instr.values |> -get 3)))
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
            if canBeResolved (seen) todos el then
                recSolve (resolve seen todos el) newTodos search
            else
                recSolve seen (newTodos ++ [ el ]) search;

    part1 = (recSolve { } (lns |> map instruction) "SHOVEL") |> map (toString) |> join ",";
    part2 = (recSolve { } (lns |> map instruction) "HDRPNG") |> map (toString) |> join ",";
in
{
    inherit part1 part2;
}
