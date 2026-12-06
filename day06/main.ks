use (import "../common.ks").*;
use std.collections.OrdMap;
use std.collections.OrdSet;

let input = get_input() |> std.fs.read_file;
let part = get_part();

let mut lights = OrdMap.new[Int32, OrdSet.t[Int32]]();

for line in &input |> as_str |> String.lines |> iter.filter(s => s^ |> String.trim != "") do (
    let mut args = line |> String.split('-');

    let light_id = &mut args |> iter.next |> Option.unwrap |> parse[Int32];

    let connected_lights = &mut args |> iter.next |> Option.unwrap;
    for new_conn in connected_lights
        |> String.split(',')
        |> iter.filter(s => s^ |> String.trim != "")
        |> std.iter.map(parse[Int32])
        do
    (
        &mut lights |> OrdMap.get_or_init(light_id, OrdSet.new[Int32]) |> OrdSet.add(new_conn);
        &mut lights |> OrdMap.get_or_init(new_conn, OrdSet.new[Int32]) |> OrdSet.add(light_id);
    );
);

const sqrt = (n :: Int32) -> Int32 => (
    if n < 0 then 0
    else (
        @native "#include <math.h>";
        @native "(int)floor(sqrt(\(n)))"
    )
);

let sum = &lights |> OrdMap.length;
let size = sum |> sqrt;
if size % 2 == 0 then panic("unexpected");

# tl :: top left
let {mut tl, mut btm_of_tl, mut right_of_tl} = (
    &lights
        |> OrdMap.iter
        |> std.iter.find_map(&{.key, .value = ref conns} => if (conns |> OrdSet.length) != 2
            then :None else (
                let mut i = conns |> OrdSet.iter |> std.iter.map(n => n^);
                :Some {
                    key,
                    &mut i |> iter.next |> Option.unwrap,
                    &mut i |> iter.next |> Option.unwrap,
                }
            ))
        |> Option.unwrap
);

let mut i = 0;
loop (
    tl = (
        let btm_conns = OrdMap.get(&lights, &btm_of_tl) |> Option.unwrap;
        OrdMap.get(&lights, &right_of_tl)
            |> Option.unwrap
            |> OrdSet.iter
            |> std.iter.find_map(conn => if conn^ != tl and btm_conns |> OrdSet.contains(conn)
                then :Some conn^ else :None)
            |> Option.unwrap_or_else(() => panic("intersecting conn not found"))
    );

    if i == (size / 2) - 1 then break;

    let mut next_conns = &lights
        |> OrdMap.get(&tl) |> Option.unwrap |> OrdSet.iter
        |> iter.filter_map(conn => if conn^ != btm_of_tl and conn^ != right_of_tl
            then :Some conn^ else :None)
        |> ArrayList.from_iter;

    btm_of_tl = next_conns.[0];
    right_of_tl = next_conns.[1];

    i += 1;
);

println!("number of lights: \(&lights |> OrdMap.length)");

dbg.print(tl);


