{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    instruction =
        line:
        if line |> contains "is at" then
            let
                xy =
                    line
                    |> split " at "
                    |> last
                    |> split ","
                    |> map (-parseInt);
            in
            {
                coef = {
                    ${(line |> split " " |> first)} = 1.;
                };
                eq = {
                    x = first xy;
                    y = last xy;
                };
            }
        else if line |> contains "between" then
            let
                abc = (line |> split " is between ");
                def = (abc |> last |> split " and ");
            in
            {
                coef = {
                    ${first abc} = 2.;
                    ${first def} = -1.;
                    ${last def} = -1.;
                };
                eq = {
                    x = 0;
                    y = 0;
                };
            }
        else
            let
                xy =
                    line
                    |> split " is "
                    |> last
                    |> split " from "
                    |> first
                    |> split ","
                    |> map (-parseInt);
            in
            {
                coef = {
                    ${(line |> split " " |> first)} = 1.;
                    ${(line |> split " " |> last)} = -1.;
                };
                eq = {
                    x = first xy;
                    y = last xy;
                };
            };

    # canBeResolved =
    #     seen: todos: instr:
    #     if instr.type == "at" then
    #         true
    #     else if instr.type == "between" then
    #         (
    #             (seen |> dbg |> containsKey (instr.values |> -get 1))
    #             && (seen |> containsKey (instr.values |> -get 2))
    #             || (seen |> containsKey (instr.values |> -get 2)) && (seen |> containsKey (instr.values |> -get 0))
    #             || (seen |> containsKey (instr.values |> -get 1)) && (seen |> containsKey (instr.values |> -get 0))
    #         )
    #         || (
    #             (
    #                 (seen |> containsKey (instr.values |> -get 2))
    #                 || (seen |> containsKey (instr.values |> -get 0))
    #                 || ((seen |> dbg) |> containsKey (instr.values |> -get 1))
    #                 |> dbg
    #             )
    #             && (
    #                 todos
    #                 |> dbg
    #                 |> any (
    #                     todo:
    #                     todo.type == "from"
    #                     && (
    #                         todo.values
    #                         |> take 2
    #                         |> intersection instr.values
    #                         |> len
    #                         |> eq 2
    #                     )
    #                 )
    #                 |> dbg
    #             )
    #         )

    #     else

    #         ((seen) |> containsKey (instr.values |> -get 1))
    #         || ((seen) |> containsKey (instr.values |> -get 0));

    # resolve =
    #     seen: todos: instr:
    #     if instr.type == "at" then
    #         seen // { ${instr.values |> first} = (instr.values |> skip 1); }
    #     else if instr.type == "between" then
    #         let
    #             a = seen |> containsKey (instr.values |> -get 0);
    #             b = seen |> containsKey (instr.values |> -get 1);
    #             c = seen |> containsKey (instr.values |> -get 2);

    #         in

    #         if b && c then

    #             seen
    #             // {
    #                 ${instr.values |> first} = [
    #                     (((seen.${instr.values |> -get 1} |> -get 0) + (seen.${instr.values |> -get 2} |> -get 0)) / 2)

    #                     (((seen.${instr.values |> -get 1} |> -get 1) + (seen.${instr.values |> -get 2} |> -get 1)) / 2)
    #                 ];
    #             }
    #         else if a && c then
    #             seen
    #             // {
    #                 ${instr.values |> -get 1} = [
    #                     ((2 * (seen.${instr.values |> -get 0} |> -get 0)) - (seen.${instr.values |> -get 2} |> -get 0))

    #                     ((2 * (seen.${instr.values |> -get 0} |> -get 1)) - (seen.${instr.values |> -get 2} |> -get 1))
    #                 ];
    #             }
    #         else if b && a then
    #             seen
    #             // {
    #                 ${instr.values |> -get 2} = [
    #                     ((2 * (seen.${instr.values |> -get 0} |> -get 0)) - (seen.${instr.values |> -get 1} |> -get 0))

    #                     ((2 * (seen.${instr.values |> -get 0} |> -get 1)) - (seen.${instr.values |> -get 1} |> -get 1))
    #                 ];
    #             }
    #         else
    #             let
    #                 todo =
    #                     todos
    #                     |> -find (
    #                         todo:
    #                         todo.type == "from"
    #                         && (
    #                             todo.values
    #                             |> take 2
    #                             |> intersection instr.values
    #                             |> len
    #                             |> eq 2
    #                         )
    #                     );

    #                 names = instr.values;
    #                 source = todo.values |> -get 1;
    #                 delta = todo.values |> skip 2;

    #                 indexOf =
    #                     name:
    #                     if name == (names |> -get 0) then
    #                         0
    #                     else if name == (names |> -get 1) then
    #                         1
    #                     else
    #                         2;

    #                 destIndex = indexOf (todo.values |> -get 0);
    #                 sourceIndex = indexOf source;
    #                 knownIndex =
    #                     if a then
    #                         0
    #                     else if b then
    #                         1
    #                     else
    #                         2;

    #                 coeffAt =
    #                     index:
    #                     [
    #                         2
    #                         (-1)
    #                         (-1)
    #                     ]
    #                     |> -get index;
    #                 destCoeff = coeffAt destIndex;

    #                 coeffs = [
    #                     (
    #                         if destIndex == 0 then
    #                             0
    #                         else if sourceIndex == 0 then
    #                             (coeffAt 0) + (coeffAt destIndex)
    #                         else
    #                             coeffAt 0
    #                     )
    #                     (
    #                         if destIndex == 1 then
    #                             0
    #                         else if sourceIndex == 1 then
    #                             (coeffAt 1) + (coeffAt destIndex)
    #                         else
    #                             coeffAt 1
    #                     )
    #                     (
    #                         if destIndex == 2 then
    #                             0
    #                         else if sourceIndex == 2 then
    #                             (coeffAt 2) + (coeffAt destIndex)
    #                         else
    #                             coeffAt 2
    #                     )
    #                 ];

    #                 vectorGet = vector: index: vector |> -get index;
    #                 vectorAdd = x: y: [
    #                     ((vectorGet x 0) + (vectorGet y 0))
    #                     ((vectorGet x 1) + (vectorGet y 1))
    #                 ];
    #                 vectorScale = scalar: vector: [
    #                     (scalar * (vectorGet vector 0))
    #                     (scalar * (vectorGet vector 1))
    #                 ];

    #                 baseSeen =
    #                     if knownIndex == destIndex then
    #                         seen
    #                         // {
    #                             ${source} = [
    #                                 ((vectorGet seen.${names |> -get knownIndex} 0) - (delta |> -get 0))
    #                                 ((vectorGet seen.${names |> -get knownIndex} 1) - (delta |> -get 1))
    #                             ];
    #                         }
    #                     else
    #                         seen;

    #                 isKnown = name: baseSeen |> containsKey name;
    #                 unknownIndex =
    #                     if destIndex != 0 && !(isKnown (names |> -get 0)) then
    #                         0
    #                     else if destIndex != 1 && !(isKnown (names |> -get 1)) then
    #                         1
    #                     else
    #                         2;

    #                 unknownValue =
    #                     let
    #                         term =
    #                             index:
    #                             if (index == unknownIndex) || ((coeffs |> -get index) == 0) then
    #                                 [
    #                                     0
    #                                     0
    #                                 ]
    #                             else
    #                                 vectorScale (coeffs |> -get index) (baseSeen.${names |> -get index});
    #                         knownSum = vectorAdd (vectorAdd (term 0) (term 1)) (term 2);
    #                     in
    #                     [
    #                         (
    #                             (
    #                                 (
    #                                     [
    #                                         (-destCoeff * (delta |> -get 0))
    #                                         (-destCoeff * (delta |> -get 1))
    #                                     ]
    #                                     |> -get 0
    #                                 )
    #                                 - (vectorGet knownSum 0)
    #                             )
    #                             / (coeffs |> -get unknownIndex)
    #                         )
    #                         (
    #                             (
    #                                 (
    #                                     [
    #                                         (-destCoeff * (delta |> -get 0))
    #                                         (-destCoeff * (delta |> -get 1))
    #                                     ]
    #                                     |> -get 1
    #                                 )
    #                                 - (vectorGet knownSum 1)
    #                             )
    #                             / (coeffs |> -get unknownIndex)
    #                         )
    #                     ];

    #                 valueAt =
    #                     index:
    #                     if index == destIndex then
    #                         vectorAdd (if isKnown source then baseSeen.${source} else unknownValue) delta
    #                     else if index == sourceIndex then
    #                         (if isKnown source then baseSeen.${source} else unknownValue)
    #                     else if index == unknownIndex then
    #                         unknownValue
    #                     else
    #                         baseSeen.${names |> -get index};
    #             in
    #             seen
    #             // (
    #                 [
    #                     0
    #                     1
    #                     2
    #                 ]
    #                 |> map (index: [
    #                     (names |> -get index)
    #                     (valueAt index)
    #                 ])
    #                 |> collectAttrs
    #             )

    #     else if (seen |> containsKey (instr.values |> -get 1)) then
    #         seen
    #         // {
    #             ${instr.values |> first} = [
    #                 (((seen.${instr.values |> -get 1} |> -get 0) + (instr.values |> -get 2)))

    #                 (((seen.${instr.values |> -get 1} |> -get 1) + (instr.values |> -get 3)))
    #             ];
    #         }
    #     else
    #         seen
    #         // {
    #             ${instr.values |> -get 1} = [
    #                 (((seen.${instr.values |> -get 0} |> -get 0) - (instr.values |> -get 2)))

    #                 (((seen.${instr.values |> -get 0} |> -get 1) - (instr.values |> -get 3)))
    #             ];
    #         };

    # recSolve =
    #     seen: todos: search:
    #     if seen |> containsKey search then
    #         seen.${search}
    #     else
    #         let
    #             el = todos |> first;
    #             newTodos = todos |> skip 1;
    #         in
    #         if canBeResolved (seen) todos el then
    #             recSolve (resolve seen todos el) newTodos search
    #         else
    #             recSolve seen (newTodos ++ [ el ]) search;

    eliminateVariable =
        name: normalized: equation:
        let
            factor = if equation.coef |> containsKey name then equation.coef.${name} else 0.0;
        in
        if factor == 0 then equation else mergeEquations equation (-factor) normalized;

    scaleEquation = factor: equation: {
        coef = equation.coef |> mapValues (value: value * factor);
        eq = {
            x = equation.eq.x * factor;
            y = equation.eq.y * factor;
        };
    };

    mergeEquations = left: factor: right: {
        coef = sumCoefficients left.coef (right.coef |> mapValues (value: value * factor));
        eq = {
            x = left.eq.x + factor * right.eq.x;
            y = left.eq.y + factor * right.eq.y;
        };
    };
    sumCoefficients =
        left: right:
        let
            names = unique ((left |> keys) ++ (right |> keys));
            entries =
                names
                |> flatMap (
                    name:
                    let
                        value =
                            (if left |> containsKey name then left.${name} else 0.0)
                            + (if right |> containsKey name then right.${name} else 0.0);
                    in
                    if value == 0 then
                        [ ]
                    else
                        [
                            [
                                name
                                value
                            ]
                        ]
                );
        in
        collectAttrs entries;

    smallestEquation =
        equations:
        equations
        |> skip 1
        |> fold (equations |> first) (
            best: current: if (current.coef |> keys |> len) < (best.coef |> keys |> len) then current else best
        );

    solve =
        equations:
        let
            reduce =
                work: basis:
                let
                    usable = work |> filter (equation: (equation.coef |> keys) != [ ]);
                in
                if usable == [ ] then
                    basis
                else
                    let
                        pivotEquation = smallestEquation usable;
                        pivot = pivotEquation.coef |> keys |> first;
                        normalized = scaleEquation (1.0 / pivotEquation.coef.${pivot}) pivotEquation;
                        nextRemaining =
                            usable
                            |> filter (equation: equation != pivotEquation)
                            |> map (eliminateVariable pivot normalized)
                            |> filter (equation: (equation.coef |> keys) != [ ]);
                    in
                    reduce nextRemaining ((basis |> map (eliminateVariable pivot normalized)) ++ [ normalized ]);
        in
        reduce equations [ ];

    solution =
        solve (input |> lines |> map instruction)
        |> flatMap (
            equation:
            let
                names = equation.coef |> keys;
            in
            if (names |> len) == 1 then
                let
                    name = names |> first;
                    coefficient = equation.coef.${name};
                in
                [
                    [
                        name
                        {
                            x = equation.eq.x / coefficient;
                            y = equation.eq.y / coefficient;
                        }
                    ]
                ]
            else
                [ ]
        )
        |> collectAttrs;

    resultFor =
        target:
        if solution |> containsKey target then
            let
                value = solution.${target};
            in
            "${
                value.x
                |> toString
                |> split "."
                |> first
            },${
                value.y
                |> toString
                |> split "."
                |> first
            }"
        else
            panic "Unable to solve ${target}";

    part1 = resultFor "SHOVEL";
    part2 = resultFor "X";

in
{
    inherit part1 part2;
}
