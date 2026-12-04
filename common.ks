module:

const get_input = () -> &str => (
    let raw = std.sys.get_env("INPUT");
    let raw :: String = match raw with (
        | :Some raw => raw
        | :None => panic("INPUT not set, expecting `main` or `sample`")
    );
    if &raw |> as_str == "main" then "./input.txt"
    else if &raw |> as_str == "sample" then "./sample.txt"
    else panic(&format!("unknown INPUT: `\(raw)`, expecting `main` or `sample`") |> as_str)
);

const get_part = () -> (:P1 | :P2) => (
    let raw = std.sys.get_env("PART");
    let raw :: String = match raw with (
        | :Some raw => raw
        | :None => panic("PART not set, expecting `1` or `2`")
    );
    if &raw |> as_str == "1" then :P1
    else if &raw |> as_str == "2" then :P2
    else panic(&format!("unknown PART: `\(raw)`, expecting `1` or `2`") |> as_str)
);

const iter = (
    module:

    use std.iter.Iterable;

    const filter = [T] (
        iter :: Iterable[T],
        f :: type (&T) -> Bool,
    ) -> Iterable[T] => {
        .iter = @move consumer => (
            iter.iter(t => if f(&t) then consumer(t));
        )
    };

    const filter_map = [T, U] (
        iter :: Iterable[T],
        f :: T -> Option.t[U],
    ) -> Iterable[U] => {
        .iter = @move consumer => (
            iter.iter(t => match f(t) with (
                | :Some u => consumer(u)
                | :None => ()
            ))
        )
    };

    const once = [T] (
        item :: T,
    ) -> Iterable[T] => {
        .iter = @move consumer => (
            consumer(item);
        ),
    };
);

const array = (
    module:

    const repeat = [T] (elem :: T, .count :: Int32) -> ArrayList.t[T] => (
        let mut a = ArrayList.new();
        for _ in std.range.range(0, count) do (
            &mut a |> ArrayList.push_back(elem);
        );
        a
    );
);
