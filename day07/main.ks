use (import "../common.ks").*;
use std.collections.OrdMap;
use std.collections.Queue;

let input = get_input() |> std.fs.read_file;
let part = get_part();

const Vec = newtype {.x :: Int32, .y :: Int32};
const Location = newtype (
    | :At Vec
    | :Move {Vec, .from :: &str}
    | :Between {&str, &str}
    | :Extend {&str, .middle :: &str}
);

const as_at = (self :: type (&ArrayList.t[Location])) -> Option.t[type (&Vec)] => (
    self
        |> ArrayList.iter
        |> std.iter.find_map(loc => if loc is &(:At ref p) then :Some p else :None)
);

let mut locs = OrdMap.new[&str, ArrayList.t[Location]]();
let get = name => (
    &locs |> OrdMap.get(name) |> Option.unwrap
);

for line in &input |> as_str |> String.lines |> iter.filter(s => s^ |> String.trim != "") do (
    let words = line |> String.split(' ') |> ArrayList.from_iter;

    if words.[1] != "is" then panic("unexpected: no `is`");

    if words.[2] == "at" then (
        let coords = words.[3] |> String.split(',') |> ArrayList.from_iter;
        # `at` always replaces since it is stronger than relative locations
        &mut locs |> OrdMap.add(words.[0], array.singleton(:At {
            .x = coords.[0] |> parse,
            .y = coords.[1] |> parse,
        }));
    ) else if words.[2] == "between" then (
        #let loc1 = if &locs |> OrdMap.get(&words.[3]) is :Some :At
        &mut locs
            |> OrdMap.get_or_init(words.[0], ArrayList.new[Location])
            |> ArrayList.push_back(:Between {words.[3], words.[5]});
        #&mut locs
        #    |> OrdMap.get_or_init(words.[3], ArrayList.new[Location])
        #    |> ArrayList.push_back(:Extend {words.[5], .middle = words.[0]});
        #&mut locs
        #    |> OrdMap.get_or_init(words.[5], ArrayList.new[Location])
        #    |> ArrayList.push_back(:Extend {words.[3], .middle = words.[0]});
    ) else (
        let coords = words.[2] |> String.split(',') |> ArrayList.from_iter;
        let negative = {coords.[0] |> String.at(0) == '-', coords.[1] |> String.at(0) == '-'};
        let mut coords = {
            coords.[0] |> String.substring_from(1) |> parse,
            coords.[1] |> String.substring_from(1) |> parse,
        };
        if negative.0 then ( coords.0 = -coords.0; );
        if negative.1 then ( coords.1 = -coords.1; );
        &mut locs
            |> OrdMap.get_or_init(words.[0], ArrayList.new[Location])
            |> ArrayList.push_back(:Move {
                { .x = coords.0, .y = coords.1 },
                .from = words.[4],
            });
        #&mut locs
        #    |> OrdMap.get_or_init(words.[4], ArrayList.new[Location])
        #    |> ArrayList.push_back(:Move {
        #        { .x = coords.0 * (-1), .y = coords.1 * (-1) },
        #        .from = words.[0],
        #    });
    )
);

let resolve = (name :: &str, point :: Vec) => (
    &mut locs
        |> OrdMap.get_or_init(name, ArrayList.new[Location])
        |> ArrayList.push_back(:At point);
);

let coord_of = (name :: &str) => with_return (
    let locs = &name |> get;
    if locs |> as_at is :Some p then return p^;

    let mut queue = Queue.new();
    for loc in locs |> ArrayList.iter do (
        &mut queue |> Queue.push({loc^, name});
    );

    while &queue |> Queue.length > 0 do (
        let loc = &mut queue |> Queue.pop;
        if get(&loc.1) |> as_at is :Some p then (
            resolve(loc.1, p^);
            continue;
        );

        match loc with (
            | {:At _, _} => panic("unreachable, `at`s are never pushed into queue")
            | {:Move {{.x = dx, .y = dy}, .from}, name} => (
                if get(&from) |> as_at is :Some p then (
                    println!("\(from) is at \(p^.x),\(p^.y)");
                    resolve(name, {.x = p^.x + dx, .y = p^.y + dy});
                ) else (
                    println!("still looking for \(from)");
                    for from_loc in &from |> get |> ArrayList.iter do (
                        &mut queue |> Queue.push({from_loc^, from});
                    );
                    &mut queue |> Queue.push({:Move {{.x = dx, .y = dy}, .from}, name});
                )
            )
            | {:Between {l1, l2}, name} => (
                match {get(&l1) |> as_at, get(&l2) |> as_at} with (
                    | {:Some p1, :Some p2} => (
                        println!("\(l1) is at \(p1^.x),\(p1^.y); \(l2) is at \(p2^.x),\(p2^.y)");
                        resolve(name, {
                            .x = (p1^.x + p2^.x) / 2,
                            .y = (p1^.y + p2^.y) / 2,
                        });
                    )
                    | {opt1, opt2} => (
                        if opt1 is :None then (
                            println!("still looking for \(l1), \(l2) was found");
                            for l1_loc in &l1 |> get |> ArrayList.iter do (
                                &mut queue |> Queue.push({l1_loc^, l1});
                            );
                        );
                        if opt2 is :None then (
                            println!("\(l1) was found, still looking for \(l2)");
                            for l2_loc in &l2 |> get |> ArrayList.iter do (
                                &mut queue |> Queue.push({l2_loc^, l2});
                            );
                        );
                        &mut queue |> Queue.push({:Between {l1, l2}, name});
                    )
                )
            )
            | {:Extend {l1, .middle = l2}, name} => (
                match {get(&l1) |> as_at, get(&l2) |> as_at} with (
                    | {:Some p1, :Some p2} => (
                        println!("\(l1) is at \(p1^.x),\(p1^.y); \(l2) is at \(p2^.x),\(p2^.y)");
                        resolve(name, {
                            .x = (2*p2^.x - p1^.x) / 2,
                            .y = (2*p2^.y - p1^.y) / 2,
                        });
                    )
                    | {opt1, opt2} => (
                        if opt1 is :None then (
                            println!("still looking for \(l1), \(l2) was found");
                            for l1_loc in &l1 |> get |> ArrayList.iter do (
                                &mut queue |> Queue.push({l1_loc^, l1});
                            );
                        );
                        if opt2 is :None then (
                            println!("\(l1) was found, still looking for \(l2)");
                            for l2_loc in &l2 |> get |> ArrayList.iter do (
                                &mut queue |> Queue.push({l2_loc^, l2});
                            );
                        );
                        &mut queue |> Queue.push({:Between {l1, l2}, name});
                    )
                )
            )
        );
        #std.io.input("continue? ");
    );
    
    let p = &name |> get |> as_at |> Option.unwrap;
    p^
);

let shovel = coord_of("SHOVEL");
println!("coord of SHOVEL is: \(shovel.x), \(shovel.y)");

