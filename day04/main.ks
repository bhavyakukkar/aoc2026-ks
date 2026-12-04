use (import "../common.ks").*;

let input = get_input() |> std.fs.read_file;
let part = get_part();

const soln = (line :: &str) -> Int32 => with_return (
    let line_len = line |> String.length;
    if line_len == 1 then return 1;

    let for_ix_len = (ix_len :: Int32) -> Option.t[Int32] => with_return (
        let mut ix = array.repeat(:None :: Option.t[Char], .count = ix_len);
        for {i, c} in line |> String.iter |> std.iter.enumerate do (
            if c == '?' then continue;
            if ix.[i % ix_len] is :Some exp then (
                if exp != c then return :None;
            ) else (
                (&mut ix |> ArrayList.at_mut(i % ix_len))^ = :Some c;
            )
        );
        :Some ix_len
    );

    for ix_len in 1..line_len do (
        if for_ix_len(ix_len) is :Some soln then return soln;
    );
    line_len
);

let mut sum = 0;
for line in &input |> as_str |> String.lines do (
    if line |> String.trim == "" then continue;
    let ix_len = soln(line);
    #dbg.print(ix_len);
    sum += ix_len;
);
#println!("----------------------");
dbg.print(sum);
