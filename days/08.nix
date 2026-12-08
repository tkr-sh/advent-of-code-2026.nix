{ input, rstd }:
with rstd.prelude;
let
    inherit (rstd.prelude) __mul __sub;

    part1 = input;
    part2 = input;
in
{
    inherit part1 part2;
}
