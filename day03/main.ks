use (import "../common.ks").*;

let input = get_input() |> std.fs.read_file;
let part = get_part();

const Cell = newtype (:Tree | :Ground);

let mut map = ArrayList.new[ArrayList.t[Cell]]();
for line in &input |> as_str |> String.lines do (
    if line |> String.trim == "" then continue;
    let mut row = ArrayList.new();

    for char in line |> String.iter do (
        &mut row |> ArrayList.push_back(
            if char == '#' then :Tree
            else if char == '.' then :Ground
            else panic("unexpected")
        );
    );

    &mut map |> ArrayList.push_back(row);
);

let at = (x :: Int32, y :: Int32) -> &mut Cell => (
    &mut map
        |> ArrayList.at_mut(y)
        |> ArrayList.at_mut(x)
);

let width = &map |> ArrayList.at(0) |> ArrayList.length;
let height = &map |> ArrayList.length;
let mut count = 0;
for y in std.range.range(0, height - 1) do (
    for x in std.range.range(0, width - 1) do (
        if at(x, y)^ is :Ground then continue;

        for j in std.range.range(y + 1, height) do (
            for i in std.range.range(x + 1, width) do (
                if (i - x != j - y) then continue;

                match {at(x, j)^, at(i, y)^, at(i, j)^} with (
                    | {:Tree, :Tree, :Tree} => (
                        count += 1;
                    )
                    | _ => ()
                );
            );
        );
    );
);

dbg.print(count);
