//! That a long numeral is read in its length, by the collections its run begins: a number past an immediate is a fresh array at every step, so a reading that carries every digit in one number allocates as the square of its digits.

use {crate::test_support::*, curios_native::test_support::*};

const NUMERALS: &str = r#"
use /std/{Str, Nat, List, Option, Result, Io, Proc, Fmt, Flt, Json, Toml, Map}
use /std/Io/{Try}

let flt(text: Str) -> Str =>
    match Flt/try_of_str(text)
    | some(x) => Flt/to_str(x)
    | none() => "refused"
    end;

let json(text: Str) -> Str =>
    match Json/decode(text)
    | success(num(n)) => Flt/to_str(Json/Number/to_flt(n))
    | _ => "refused"
    end;

let toml(text: Str) -> Str =>
    match Toml/decode(text)
    | failure(_) => "refused"
    | success(root) =>
        match Map/try_get(root, "f")
        | some(flt(x)) => Flt/to_str(x)
        | _ => "refused"
        end
    end;

let read(long: Str) -> Str =>
    Str/join(
        [
            flt(Str/concat("0.", long)),
            flt(Str/concat("1e", long)),
            flt(Str/concat("0x0.", long)),
            json(Str/concat("0.", long)),
            toml(Str/concat("f = 0.", long)),
            toml(Str/concat("f = 1e", long))],
        " ");

let execute() -> Try(Str, {}) =>
    let arguments = Proc/args()!;
    let bytes = Option/to_result(List/first(arguments), "no input")!;
    let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => "invalid utf-8")!;
    let n = Option/to_result(Nat/try_of_str(Str/trim(s)), "bad input")!;
    let () = Fmt/print("%\n")(read(Str/repeat("7", n)))!;
    Try/pure(());

execute()
"#;

/// Twice the digits begin at most twice the collections and a few, whichever form holds them: a decimal, an exponent and a hexadecimal numeral of `/std/Flt`, a number of JSON, a float and an exponent of TOML.
#[test]
fn a_long_numeral_is_read_in_its_length() {
    let compiled = compiled_of(NUMERALS);
    let [(short, fewer), (long, more)] =
        [100_000, 200_000].map(|digits| collected(|| run_at(&compiled, digits)));

    assert!(!short.windows(7).any(|said| said == b"refused"));
    assert_eq!(
        short, long,
        "past the digits that decide it, a length changes no answer"
    );
    assert!(
        more.collections <= 2 * fewer.collections + 4,
        "{} collections at twice the digits, {} at once",
        more.collections,
        fewer.collections
    );
}
