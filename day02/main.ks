use (import "../common.ks").*;
use std.collections.OrdMap;

let input = get_input() |> std.fs.read_file;
let part = get_part();

let lines = &input |> as_str |> String.lines |> ArrayList.from_iter;
let program = lines.[0];

let mut current_offset :: Int32 = 0;
let mut distance = 0;

let mut available_ixs = array.repeat(0 :: UInt32, .count = 6);
for next_color in program |> String.iter do (
    let next_offset :: Int32 = (
        if next_color == 'r' then 0
        else if next_color == 'o' then 1
        else if next_color == 'y' then 2
        else if next_color == 'g' then 3
        else if next_color == 'b' then 4
        else if next_color == 'v' then 5
        else panic("unexpected")
    );

    if part is :P1 then (
        distance += if current_offset < next_offset
            then (next_offset - current_offset)
            else (6 - current_offset + next_offset);

        current_offset = next_offset;
    ) else (
        (&mut available_ixs |> ArrayList.at_mut(next_offset))^ += 1;
    );
);

if part is :P1 then (
    dbg.print(distance);
    std.sys.exit(0)
);

let ixs_exhausted = () => with_return (
    for &i in &available_ixs |> ArrayList.iter do (
        if i > 0 then return false;
    );
    true
);
loop (
    if ixs_exhausted() then break;
    #dbg.print(available_ixs);
    for desired_offset in std.range.range(1 :: Int32, 7).rev()
        |> std.iter.map(n => (current_offset + n) % 6) do
    (
        if available_ixs.[desired_offset] > 0 then (
            distance += if current_offset < desired_offset
                then (desired_offset - current_offset)
                else (6 - current_offset + desired_offset);
            current_offset = desired_offset;
            (&mut available_ixs |> ArrayList.at_mut(desired_offset))^ -= 1;
            break;
        )
    );
);

dbg.print(distance);

# 4 -> 3 - 50123
