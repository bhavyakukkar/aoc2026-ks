use (import "../common.ks").*;
use std.collections.OrdMap;
use std.collections.OrdSet;

let input = get_input() |> std.fs.read_file;
let part = get_part();

let mut lights = OrdMap.new[Int32, OrdSet.t[Int32]]();
let get = (id :: &Int32) => (
    &lights |> OrdMap.get(id) |> Option.unwrap
);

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

println!("number of lights: \(&lights |> OrdMap.length)");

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
let backup = {tl, btm_of_tl, right_of_tl};

let complete_square_opt = (.tl :: Int32, tr :: Int32, bl :: Int32) -> Option.t[Int32] => (
    let bl_conns = get(&bl);
    get(&tr)
        |> OrdSet.iter
        |> std.iter.find_map(conn => (
            if conn^ != tl and bl_conns |> OrdSet.contains(conn)
            then :Some conn^
            else :None
        ))
);
let complete_square = (.tl, tr, bl) => complete_square_opt(.tl, tr, bl)
    |> Option.unwrap_or_else(() => panic("intersecting conn between tr and bl not found"));

let mut i = 0;
# diagonally navigate to center
loop (
    tl = complete_square(.tl, right_of_tl, btm_of_tl);

    if i == (size / 2) - 1 then break;

    let mut next_conns = get(&tl)
        |> OrdSet.iter
        |> iter.filter_map(conn => if conn^ != btm_of_tl and conn^ != right_of_tl
            then :Some conn^ else :None)
        |> ArrayList.from_iter;

    btm_of_tl = next_conns.[0];
    right_of_tl = next_conns.[1];

    i += 1;
);

if part is :P1 then (
    println!("answer: \(tl)");
    std.sys.exit(0);
);

tl = backup.0;
let mut tr = backup.2;

# collect lights on the top side
println!("top side: ");
let {top_side, mut br} = (
    let mut top_side = OrdMap.new();

    let mut tr_conns = get(&tr);
    while tr_conns |> OrdSet.length == 3 do (
        print!("\(tr), ");
        let i = &top_side |> OrdMap.length;
        &mut top_side |> OrdMap.add(tr, i);

        let new_tr = tr_conns |> OrdSet.iter |> std.iter.find_map(conn => (
            if conn^ == tl then :None
            else if get(conn) |> OrdSet.length == 4 then :None
            else :Some conn^
        )) |> Option.unwrap;
        tl = tr;
        tr = new_tr;

        tr_conns = get(&tr);
    );
    let tr_to_bottom = tr_conns
        |> OrdSet.iter
        |> std.iter.find_map(conn => if conn^ != tl then :Some conn^ else :None)
        |> Option.unwrap;

    {top_side, tr_to_bottom}
);

println!("\nright side: ");
let {right_side, mut bl} = (
    let mut right_side = OrdMap.new();

    let mut br_conns = get(&br);
    while br_conns |> OrdSet.length == 3 do (
        print!("\(br), ");
        let i = &right_side |> OrdMap.length;
        &mut right_side |> OrdMap.add(br, i);

        let new_br = br_conns |> OrdSet.iter |> std.iter.find_map(conn => (
            if conn^ == tr then :None
            else if get(conn) |> OrdSet.length == 4 then :None
            else :Some conn^
        )) |> Option.unwrap;
        tr = br;
        br = new_br;

        br_conns = get(&br);
    );
    let br_to_left = br_conns
        |> OrdSet.iter
        |> std.iter.find_map(conn => if conn^ != tr then :Some conn^ else :None)
        |> Option.unwrap;

    {right_side, br_to_left}
);

println!("\nbottom side: ");
let {bottom_side, mut tl} = (
    let mut bottom_side = OrdMap.new();

    let mut bl_conns = get(&bl);
    while bl_conns |> OrdSet.length == 3 do (
        print!("\(bl), ");
        let i = &bottom_side |> OrdMap.length;
        &mut bottom_side |> OrdMap.add(bl, i);

        let new_bl = bl_conns |> OrdSet.iter |> std.iter.find_map(conn => (
            if conn^ == br then :None
            else if get(conn) |> OrdSet.length == 4 then :None
            else :Some conn^
        )) |> Option.unwrap;
        br = bl;
        bl = new_bl;

        bl_conns = get(&bl);
    );
    let bl_to_top = bl_conns
        |> OrdSet.iter
        |> std.iter.find_map(conn => if conn^ != br then :Some conn^ else :None)
        |> Option.unwrap;

    {bottom_side, bl_to_top}
);

println!("\nleft side: ");
let left_side = (
    let mut left_side = OrdMap.new();

    let mut tl_conns = get(&tl);
    while tl_conns |> OrdSet.length == 3 do (
        print!("\(tl), ");
        let i = &left_side |> OrdMap.length;
        &mut left_side |> OrdMap.add(tl, i);

        let new_tl = tl_conns |> OrdSet.iter |> std.iter.find_map(conn => (
            if conn^ == bl then :None
            else if get(conn) |> OrdSet.length == 4 then :None
            else :Some conn^
        )) |> Option.unwrap;
        bl = tl;
        tl = new_tl;

        tl_conns = get(&tl);
    );
    left_side
);
println!("");

const Point = newtype {.x :: Int32, .y :: Int32};

# relative to top-left (based on `x_side`s^)
let get_coords_of = (c :: Int32) -> Point => (
    let neighbors = get(&c);
    if neighbors |> OrdSet.length != 4 then panic("only interior light allowed");
    let {mut n, mut s, mut w, mut e} = (
        let neighbors = neighbors |> OrdSet.iter |> iter.copied |> ArrayList.from_iter;
        let n = neighbors.[0];
        let n1 = neighbors.[1];
        let n2 = neighbors.[2];
        let n3 = neighbors.[3];
        match {
            complete_square_opt(.tl = c, n, n1), 
            complete_square_opt(.tl = c, n, n2), 
            complete_square_opt(.tl = c, n, n3), 
        } with (
            | {:None, :Some _, :Some _} => {n, n1, n2, n3}
            | {:Some _, :None, :Some _} => {n, n2, n1, n3}
            | {:Some _, :Some _, :None} => {n, n3, n1, n2}
            | _ => panic("unreachable")
        )
    );
    let {nw, sw, se, ne} = {
        complete_square(.tl = c, n, w),
        complete_square(.tl = c, s, w),
        complete_square(.tl = c, s, e),
        complete_square(.tl = c, n, e),
    };

    let forward = (
        now :: Int32,
        .behind :: Int32,
        adjacents :: {Int32, Int32},
    ) -> Option.t[Int32] => with_return (
        let conns = get(&now);
        if conns |> OrdSet.length == 3 then return :None;

        :Some (
            conns
            |> OrdSet.iter
            |> std.iter.find_map(conn => (
                if conn^ == behind then :None
                else if conn^ == adjacents.0 then :None
                else if conn^ == adjacents.1 then :None
                else :Some conn^
            ))
            |> Option.unwrap
        )
    );

    let forward_till_edge = (
        now :: &mut Int32,
        .behind :: Int32,
        {mut l, mut r} :: {Int32, Int32}
    ) => (
        let mut behind = behind;
        loop (
            if forward(now^, .behind, {l, r}) is :Some new then (
                behind = now^;
                now^ = new;
                l = complete_square(.tl = behind, l, now^);
                r = complete_square(.tl = behind, r, now^);
            ) else (
                break;
            )
        );
    );

    forward_till_edge(&mut n, .behind = c, {nw, ne});
    forward_till_edge(&mut w, .behind = c, {nw, sw});

    const Dir = [T] type (:Top T | :Right T | :Bottom T | :Left T); 
    let north_side :: Dir[Int32] = :None
        |> Option.or_else(() => &top_side
            |> OrdMap.get(&n) |> Option.map(idx => :Top idx^))
        |> Option.or_else(() => &right_side
            |> OrdMap.get(&n) |> Option.map(idx => :Right idx^))
        |> Option.or_else(() => &bottom_side
            |> OrdMap.get(&n) |> Option.map(idx => :Bottom idx^))
        |> Option.or_else(() => &left_side
            |> OrdMap.get(&n) |> Option.map(idx => :Left idx^))
        |> Option.unwrap;
    let west_side :: Dir[Int32] = :None
        |> Option.or_else(() => &top_side
            |> OrdMap.get(&w) |> Option.map(idx => :Top idx^))
        |> Option.or_else(() => &right_side
            |> OrdMap.get(&w) |> Option.map(idx => :Right idx^))
        |> Option.or_else(() => &bottom_side
            |> OrdMap.get(&w) |> Option.map(idx => :Bottom idx^))
        |> Option.or_else(() => &left_side
            |> OrdMap.get(&w) |> Option.map(idx => :Left idx^))
        |> Option.unwrap;

    match north_side with (
        | :Top top_idx => {
            .x = top_idx + 1,
            .y = match west_side with (
                | :Left left_idx => left_idx + 1
                | :Right right_idx => (size - right_idx) - 2
                | _ => panic("unreachable, w not left/right when n top")
            ),
        }
        | :Right right_idx => {
            .x = match west_side with (
                | :Top top_idx => top_idx + 1
                | :Bottom bottom_idx => (size - bottom_idx) - 2
                | _ => panic("unreachable, w not top/btm when n right")
            ),
            .y = (size - right_idx) - 2,
        }
        | :Bottom bottom_idx => {
            .x = (size - bottom_idx) - 2,
            .y = match west_side with (
                | :Right right_idx => (size - right_idx) - 2
                | :Left left_idx => left_idx + 1
                | _ => panic("unreachable, w not right/left when n bottom")
            ),
        }
        | :Left left_idx => {
            .x = match west_side with (
                | :Bottom bottom_idx => (size - bottom_idx) - 2
                | :Top top_idx => top_idx + 1
                | _ => panic("unreachable, w not btm/top when n left")
            ),
            .y = left_idx + 1,
        }
    )
);

const REAL_P1 :: Point = {.x = 47, .y = 30};
let mut p1 = get_coords_of(1);
println!("coordinates of 1:    \(p1.x), \(p1.y)");

const REAL_P2 :: Point = {.x = 29, .y = 59};
let mut p2 = get_coords_of(2);
println!("coordinates of 2:    \(p2.x), \(p2.y)");

const REAL_P3 :: Point = {.x = 56, .y = 35};
let mut p3 = get_coords_of(3);
println!("coordinates of 3:    \(p3.x), \(p3.y)");

let mut p2026 = get_coords_of(2026);
println!("coordinates of 2026: \(p2026.x), \(p2026.y)");

let flip_vert = (p :: &mut Point) => (
    p^.y = (size - p^.y) - 1;
);
let flip_hor = (p :: &mut Point) => (
    p^.x = (size - p^.x) - 1;
);
if p2.x > p3.x and (@eval (REAL_P2.x < REAL_P3.x)) then (
    flip_hor(&mut p1);
    flip_hor(&mut p2);
    flip_hor(&mut p3);
    flip_hor(&mut p2026);
);
if p1.y > p2.y and (@eval (REAL_P1.y < REAL_P2.y)) then (
    flip_vert(&mut p1);
    flip_vert(&mut p2);
    flip_vert(&mut p3);
    flip_vert(&mut p2026);
);

# PS I didn't need to do any rotations, thanks to the RNG gods
# sorry if you're running this and it needs rotations for you :P
# it shouldn't be too difficult though

let scale = {
    .x = (@eval (REAL_P2.x - REAL_P1.x)) / (p2.x - p1.x),
    .y = (@eval (REAL_P2.y - REAL_P1.y)) / (p2.y - p1.y),
};

let real_p2026 = {
    .x = REAL_P1.x + scale.x * (p2026.x - p1.x),
    .y = REAL_P1.y + scale.y * (p2026.y - p1.y),
};
println!("real coordinates of 2026 are (answer): \(real_p2026.x), \(real_p2026.y)");
