use (import "../common.ks").*;
use std.collections.OrdMap;

let input = get_input() |> std.fs.read_file;
let part = get_part();

let mut occurrences = OrdMap.new();
let iter = &input
    |> as_str
    |> String.lines
    |> iter.filter_map(line => if line == "" then :None else :Some parse[UInt32](line));

for id in iter do (
    let new = &occurrences
        |> OrdMap.get(&id)
        |> Option.map(old => old^ + 1)
        |> Option.unwrap_or(1);
    &mut occurrences |> OrdMap.add(id, new);
);

#for &kv in &occurrences |> OrdMap.iter do (
#    dbg.print(kv);
#);

let mut rev_occurrences = OrdMap.new();
for &{.key = num, .value = occur} in &occurrences |> OrdMap.iter do (
    let new = &rev_occurrences
        |> OrdMap.get(&occur)
        |> Option.map(&{product, .count} => {product * num, .count = count + 1})
        |> Option.unwrap_or({num, .count = 1});
    &mut rev_occurrences |> OrdMap.add(occur, new);
);

let sorted_ids = match part with (
    | :P1 => (
        let mut list = rev_occurrences |> OrdMap.into_iter |> ArrayList.from_iter;
        std.range.range(0, &list |> ArrayList.length).rev()
            |> std.iter.map(@move idx => list.[idx])
    )
    | :P2 => rev_occurrences |> OrdMap.into_iter
);

const TO_READ = 3;

let mut read = 0;
let mut answer = 1;
for {.value = {product, .count}, ...} in sorted_ids do (
    if read == TO_READ then (
        break;
    ) else (
        answer *= product;
        read += count;
    )
);
dbg.print(answer);

