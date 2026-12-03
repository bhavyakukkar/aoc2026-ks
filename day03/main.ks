use (import "../common.ks").*;

let input = get_input() |> std.fs.read_file;
let part = get_part();

let mut map = ArrayList.new[ArrayList.t[Bool (# tree? #)]]();
for line in &input |> as_str |> String.lines do (
    if line |> String.trim == "" then continue;
    let mut row = ArrayList.new();

    for char in line |> String.iter do (
        &mut row |> ArrayList.push_back(
            if char == '#' then true
            else if char == '.' then false
            else panic("unexpected")
        );
    );

    &mut map |> ArrayList.push_back(row);
);

let at = (x :: Int32, y :: Int32) -> Bool => (
    (&mut map
        |> ArrayList.at_mut(y)
        |> ArrayList.at_mut(x))^
);
const min = (a :: Int32, b :: Int32) -> Int32 => (
    if a < b then a else b
);

let width = &map |> ArrayList.at(0) |> ArrayList.length;
let height = &map |> ArrayList.length;
let mut count = 0;
for y in std.range.range(0, height - 1) do (
    for x in std.range.range(0, width - 1) do (
        for sq in std.range.range(1, min(width - x, height - y)) do (
            for sq_seg in std.range.range(0, match part with (:P1 => 1 | :P2 => sq)) do (
                if not at(x + sq_seg, y) then continue; # top left
                if not at(x + sq, y + sq_seg) then continue; # top right
                if not at(x + sq - sq_seg, y + sq) then continue; # bottom right
                if not at(x, y + sq - sq_seg) then continue; # bottom left
                count += 1;
            )
        );
    );
);

dbg.print(count);
