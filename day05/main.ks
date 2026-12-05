use (import "../common.ks").*;
use std.collections.OrdSet;

let input = get_input() |> std.fs.read_file;
let part = get_part();

@native "#include <math.h>";

const Button = newtype (
    | :Append Int32
    | :Mult Int32
    | :Div Int32
    | :Replace {Int32, Int32}
    | :Oct
    | :Bksp
);

let mut it = &input |> as_str |> String.lines;
let line = &mut it |> iter.next |> Option.unwrap;
let buttons = line
    |> String.split(' ')
    |> std.iter.map(s -> Button => (
        let s = s |> String.iter |> ArrayList.from_iter;
        if s.[1] == '*' then :Mult Char.to_digit(s.[2])
        else if s.[1] == '/' then :Div Char.to_digit(s.[2])
        else if s.[2] == '-' then :Replace {Char.to_digit(s.[1]), Char.to_digit(s.[4])}
        else if s.[1] == 'o' then :Oct
        else if s.[1] == 'b' then :Bksp
        else :Append Char.to_digit(s.[1])
    ))
    |> ArrayList.from_iter;

const oct = (mut d :: Int32) => (
    let mut fact = 0;
    let mut o = 0;
    while d > 0 do (
        o += (@native "(int)pow(10, \(fact))") * (d%8);
        d = d/8;
        fact += 1;
    );
    o
);

const invoke_button = (mut d :: Int32, button :: &Button) -> Int32 => (
    match button^ with (
        | :Append n => d * 10 + n
        | :Mult n => d * n
        | :Div n => d / n
        | :Replace {old, new} => with_return (
            if d < 10 then return (if d == old then new else d);

            let mut dnew = 0;
            let mut fact = 0;
            while d > 0 do (
                let digit = if d%10 == old then new else d%10;
                dnew += (@native "pow(10, \(fact))") * digit;
                d = d/10;
                fact += 1;
            );
            dnew
        )
        | :Oct => oct(d)
        | :Bksp => if d < 10 then 0 else d/10
    )
);

@comment_out (
const Seen = newtype {OrdSet.t[Int32]};
impl Seen as module = (
    module:
    const new = () -> Seen => {OrdSet.new()};
    const see = (self :: &mut Seen, i :: Int32) => (
        &mut self^.0 |> OrdSet.add(i);
    );
    const seen = (self :: &Seen, i :: &Int32) => OrdSet.contains(&self^.0, i);
    const length = (self :: &Seen) => OrdSet.length(&self^.0);
    const clone = (self :: &Seen) -> Seen => {OrdSet.clone(&self^.0)};
);
);
const Seen = newtype {ArrayList.t[Int32]};
impl Seen as module = (
    module:
    const new = () -> Seen => {ArrayList.new()};
    const see = (self :: &mut Seen, i :: Int32) => (
        &mut self^.0 |> ArrayList.push_back(i);
    );
    const seen = (self :: &Seen, i :: &Int32) -> Bool => (
        &self^.0
            |> ArrayList.iter
            |> std.iter.any(j => i^ == j^)
    );
    const length = (self :: &Seen) => ArrayList.length(&self^.0);
    const clone = (self :: &Seen) -> Seen => {ArrayList.clone(&self^.0)};
);

const Path = newtype {
    .seen :: Seen,
    .done :: Bool,
    .display :: Int32,
};

let mut paths = &buttons
    |> ArrayList.iter |> std.iter.enumerate
    |> std.iter.map({i, button} -> Path => (
        let mut seen = Seen.new();
        &mut seen |> Seen.see(i);
        {.seen, .done = false, .display = invoke_button(0, button)}
    ))
    |> ArrayList.from_iter;

const LIMIT :: Int32 = 3;

# used in the loop only when part 2
let mut displays = OrdSet.new();

loop (
    let mut new_paths = ArrayList.new();
    let init = match part with (
        | :P1 => false # if any path reaches depth `LIMIT`, we're done
        | :P2 => true # if all paths produced no new paths, we're done
    );
    let all_paths_done = {.iter = (0..ArrayList.length(&paths)).iter }
        |> iter.fold(.init, (.state, .item = i) => (
            match part with (
                | :P1 => with_return (
                    let touched_limit = state;

                    let path = &mut paths |> ArrayList.at_mut(i);
                    if path^.done then return touched_limit;
                    let num_seen = &path^.seen |> Seen.length;

                    let will_touch_limit = num_seen == LIMIT - 1;
                    for {button_id, button} in &buttons |> ArrayList.iter |> std.iter.enumerate do (
                        &mut new_paths |> ArrayList.push_back({
                            .seen = (
                                let mut seen = &path^.seen |> Seen.clone;
                                &mut seen |> Seen.see(button_id);
                                seen
                            ),
                            .done = false,
                            .display = path^.display |> invoke_button(button),
                        });
                    );
                    path^.done = true;

                    touched_limit or will_touch_limit
                )
                | :P2 => with_return (
                    let all_paths_done = state;

                    let path = &mut paths |> ArrayList.at_mut(i);
                    if path^.done or &displays |> OrdSet.contains(&path^.display) then
                        return all_paths_done;

                    &mut displays |> OrdSet.add(path^.display);

                    let mut paths_were_inserted = false;
                    for {button_id, button} in &buttons |> ArrayList.iter |> std.iter.enumerate do (
                        let new_display = path^.display |> invoke_button(button);
                        if new_display > 9999 then continue;

                        &mut new_paths |> ArrayList.push_back({
                            .seen = (
                                let mut seen = &path^.seen |> Seen.clone;
                                &mut seen |> Seen.see(button_id);
                                seen
                            ),
                            .done = false,
                            .display = new_display,
                        });
                        paths_were_inserted = true;
                    );
                    path^.done = true;
                    not paths_were_inserted
                )
            )
        ));
    &mut paths |> array.extend(new_paths |> ArrayList.into_iter);
    #std.io.input("continue? ");
    if all_paths_done then break;
);

let mut sum = 0;
match part with (
    | :P1 => (
        for path in paths |> ArrayList.into_iter do (
            if &displays |> OrdSet.contains(&path.display) then continue;
            print!("\(path.display): [");
            for id in path.seen.0 |> ArrayList.into_iter do (
                print!(" -> \(id)");
            );
            println!("]");
            sum += path.display;
            &mut displays |> OrdSet.add(path.display);
        )
    )
    | :P2 => (
        for display in displays |> OrdSet.into_iter do (
            sum += display;
        );
    )
);

dbg.print(sum);

