//! Numeric literals: polymorphic numerals, signs and the non-finite values, radixes and padded widths, and a float that overflows.

use {
    crate::parse::test_support::*,
    crate::*,
    curios_common::Sign,
    curios_module::SYNTAX,
    curios_num::{Floating, test_support::*},
};

#[test]
fn integer_literals_are_polymorphic_num_lits() {
    // Integer literals are polymorphic `NumLit`s; the sign is optional and only records whether `Nat` is still a candidate. Decimals stay monomorphic `Flt`.
    assert_eq!("42".parse::<Term>().unwrap(), num_lit(42, Sign::Unmarked));
    assert_eq!("+42".parse::<Term>().unwrap(), num_lit(42, Sign::Positive));
    assert_eq!("-42".parse::<Term>().unwrap(), num_lit(42, Sign::Negative));
    // The integer zero is `+0`, which prints back as written; a float's negative zero is a decimal.
    let zero = "+0".parse::<Term>().unwrap();
    assert_eq!(zero, num_lit(0, Sign::Positive));
    assert_eq!(zero.printed(&SYNTAX).to_string(), "+0");
    assert!(matches!(
        "-0.0".parse::<Term>().unwrap().as_subterm(),
        Subterm::Literal(Literal::Flt(_))
    ));
    assert_eq!(
        "42.0".parse::<Term>().unwrap(),
        Term::from(Subterm::Literal(Literal::Flt(floating(42.0).into())))
    );
    assert_eq!(
        "+42.0".parse::<Term>().unwrap(),
        Term::from(Subterm::Literal(Literal::Flt(floating(42.0).into())))
    );
    assert_eq!(
        "-42.0".parse::<Term>().unwrap(),
        Term::from(Subterm::Literal(Literal::Flt(floating(-42.0).into())))
    );
}

/// `5.` is not a float literal, and the refusal says what one is rather than reporting the dot as the token the enclosing form did not expect.
#[test]
fn a_numeral_with_a_dangling_dot_is_refused_by_the_rule() {
    let report = "5.".parse::<Term>().unwrap_err().format();
    assert!(
        report.contains(
            "a floating-point literal has a decimal point followed by at least one digit"
        ),
        "reported {report}"
    );
    assert!(
        report.contains("│  1 │ 5.\n│    │  ^\n"),
        "reported {report}"
    );
    assert!("5.0".parse::<Term>().is_ok());
}

/// `.5` is not a float literal either, signed or not, and the refusal names the spelling that is, its caret under the whole literal.
#[test]
fn a_decimal_with_nothing_before_its_dot_is_refused_by_the_rule() {
    for written in [".5", "-.5", "+.5e3"] {
        let report = written.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains(
                "a floating-point literal has a digit before its decimal point, as `0.5` does"
            ),
            "reported {report}"
        );
        assert!(
            report.contains(&format!(
                "│  1 │ {written}\n│    │ {}\n",
                "^".repeat(written.len())
            )),
            "reported {report}"
        );
    }
    assert!("0.5".parse::<Term>().is_ok());
    assert!("-0.5".parse::<Term>().is_ok());
    // A name the exponent's letters spell is no literal's start: `e.0` projects.
    assert!("e.0".parse::<Term>().is_ok());
}

#[test]
fn rejects_a_float_literal_that_overflows_to_infinity() {
    // The model rounds an overflowing magnitude to the infinity of its sign, which is refused rather than taken — an infinity has literals of its own — and refused outright rather than backtracked into a different parse of the same digits.
    for source in ["1.0e999", "-1.0e999"] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(report.contains("this literal overflows `Flt`"), "{report}");
    }
    // The refusal is the literal's own, spanning it, whether the exponent or the digit count carries it past the range: neither is left for the numeral to reread as an integer and a `.0` projection.
    let exponent = "1.0e309".parse::<Term>().unwrap_err().format();
    assert!(
        exponent.contains("this literal overflows `Flt`"),
        "reported {exponent}"
    );
    assert!(
        exponent.contains("│  1 │ 1.0e309\n│    │ ^^^^^^^\n"),
        "reported {exponent}"
    );
    let digits = format!("1{}.0", "0".repeat(309));
    let report = digits.parse::<Term>().unwrap_err().format();
    assert!(
        report.contains("this literal overflows `Flt`"),
        "reported {report}"
    );
    assert!(format!("{digits}e-10").parse::<Term>().is_ok());
    // An exponent of any length is read as the number it spells: too large it overflows, far enough below it rounds to zero, and a zero stays one at any.
    let long = "1.0e99999999999999999999".parse::<Term>().unwrap_err();
    assert!(
        long.format().contains("this literal overflows `Flt`"),
        "reported {}",
        long.format()
    );
    for (spelled, value) in [
        ("1.0e-99999999999999999999", 0.0),
        ("-1.0e-99999999999999999999", -0.0),
        ("0.0e99999999999999999999", 0.0),
        ("0.0e+99999999999999999999", 0.0),
    ] {
        assert_eq!(
            spelled.parse::<Term>().unwrap(),
            Term::from(Subterm::Literal(Literal::Flt(floating(value).into()))),
            "{spelled}"
        );
    }
    // A name that begins as an exponent does is no exponent: its field is read.
    for read in ["e.0", "E.0", "e5.0"] {
        assert!(
            matches!(read.parse::<Term>().unwrap().as_subterm(), Subterm::Proj(_)),
            "{read}"
        );
    }
    // What spells no number is still no exponent.
    for malformed in ["1.0e", "1.0e-", "1.0e+-5", "1.0e5e5", "1.0e5.0"] {
        let report = malformed.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains("exponent is an optional sign and at least one digit"),
            "{malformed}: {report}"
        );
    }
    // The largest finite magnitudes still parse, and the pair below brackets the rounding threshold — `2^1024 − 2^970`, which sits *above* the largest finite value. A numeral under it narrows to that value; one over it is an overflow. Both were taken from the model's own oracle table against `str::parse::<f64>`, not from arithmetic done in prose.
    assert_eq!(
        "1.7e308".parse::<Term>().unwrap(),
        Term::from(Subterm::Literal(Literal::Flt(floating(1.7e308).into())))
    );
    assert_eq!(
        "1.7976931348623157e308".parse::<Term>().unwrap(),
        Term::from(Subterm::Literal(Literal::Flt(floating(f64::MAX).into())))
    );
    let report = "1.7976931348623159e308"
        .parse::<Term>()
        .unwrap_err()
        .format();
    assert!(report.contains("this literal overflows `Flt`"), "{report}");
    // A subnormal narrows on the `2^-1074` grid rather than flushing to zero, and one below half that grid step rounds away.
    assert_eq!(
        "5.0e-324".parse::<Term>().unwrap(),
        Term::from(Subterm::Literal(Literal::Flt(floating(5.0e-324).into())))
    );
    assert_eq!(
        "1.0e-324".parse::<Term>().unwrap(),
        Term::from(Subterm::Literal(Literal::Flt(floating(0.0).into())))
    );
}

/// The values no decimal spells have signed literals of their own: the infinities, and the default NaN with its sign clear and set. Unsigned, `inf.0` is a projection of a binder named `inf`, and nothing may be glued after the `.0`.
#[test]
fn the_non_finite_values_are_signed_literals() {
    let flt = |value: Floating| Term::from(Subterm::Literal(Literal::Flt(value.into())));
    let negative = |value: Floating| value.copysign(Floating::infinite(true));

    assert_eq!(
        "+inf.0".parse::<Term>().unwrap(),
        flt(Floating::infinite(false))
    );
    assert_eq!(
        "-inf.0".parse::<Term>().unwrap(),
        flt(Floating::infinite(true))
    );
    assert_eq!("+nan.0".parse::<Term>().unwrap(), flt(Floating::nan()));
    assert_eq!(
        "-nan.0".parse::<Term>().unwrap(),
        flt(negative(Floating::nan()))
    );

    assert!(!matches!(
        &*"inf.0".parse::<Term>().unwrap(),
        Subterm::Literal(Literal::Flt(_))
    ));
    for source in ["+inf.05", "+nan.0x", "-inf.0.1"] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains("an infinity is written `+inf.0` or `-inf.0`, and a NaN `+nan.0` or `-nan.0`\n│  nothing is glued after the `.0`"),
            "{report}"
        );
        let whole = "^".repeat(source.len());
        assert!(
            report.contains(&format!("│  1 │ {source}\n│    │ {whole}\n")),
            "{report}"
        );
    }
}

/// A sign is read once, by the number it leads, so one that touches no magnitude is told what a sign leads. Read by each magnitude for itself, it failed three alternatives at one offset and the report was the first one's word, `expected: `inf.0``. A `-` leads a numeral past zero, since an integer has no negative zero, so `-0` in any radix is no numeral and is told so where its digits begin.
#[test]
fn a_sign_that_touches_no_magnitude_is_told_what_a_sign_leads() {
    let minus = "expected a numeral past zero, `inf.0` or `nan.0` after the `-`";
    let plus = "expected a numeral, `inf.0` or `nan.0` after the `+`";
    for (source, leads) in [
        ("let x : Int = - ;\nx", minus),
        ("let x : Int = -y;\nx", minus),
        ("let x : Int = -0;\nx", minus),
        ("let x : Int = -0x00;\nx", minus),
        ("let x : Int = -0b0;\nx", minus),
        ("let x : Int = +;\nx", plus),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();
        assert!(report.contains(leads), "{source:?} reported {report}");
        assert_eq!(
            error.report().span().map(|span| span.start),
            source.find(['-', '+']).map(|sign| sign + 1),
            "{source:?} reported {report}"
        );
    }
    // A magnitude that begins and goes wrong is its own to report.
    let overflow = "1.0e999".parse::<Term>().unwrap_err().format();
    assert!(overflow.contains("overflows `Flt`"), "{overflow}");
    let signed = "-1.0e999".parse::<Term>().unwrap_err().format();
    assert!(signed.contains("overflows `Flt`"), "{signed}");
}

/// Where a literal is expected and a blank stands, the report says a blank: the end of the file is named at it alone, since a caret before a blank has text after it.
#[test]
fn a_literal_expected_at_a_blank_obtains_a_blank() {
    let blank = "let c = 'a ;\nc"
        .parse::<Entrypoint>()
        .unwrap_err()
        .format();
    assert!(
        blank.contains("obtained: a blank\n│  expected: `'`"),
        "{blank}"
    );

    let end = "let c = 'a".parse::<Entrypoint>().unwrap_err().format();
    assert!(
        end.contains("obtained: the end of the file\n│  expected: `'`"),
        "{end}"
    );
}

#[test]
fn hex_literal_is_num_lit() {
    assert_eq!(
        "0xC2".parse::<Term>().unwrap(),
        Subterm::NumLit(NumLit {
            value: Numeral::Natural(194usize.into()),
            radix: Radix::Hex(2),
        })
        .into()
    );
}

#[test]
fn bytes_literal_is_num_lit() {
    assert_eq!(
        "0b1010".parse::<Term>().unwrap(),
        Subterm::NumLit(NumLit {
            value: Numeral::Natural(10usize.into()),
            radix: Radix::Bin(4),
        })
        .into()
    );
}

#[test]
fn nat_radix_round_trips_through_the_printer() {
    for source in ["0xC2", "0xF4", "0b1010", "127"] {
        assert_eq!(
            source.parse::<Term>().unwrap().printed(&SYNTAX).to_string(),
            source
        );
    }
}

/// A numeral's written *width* round-trips with its base, so a padded literal prints back as written.
///
/// The width is kept: printed at its natural one, `0x00` would come back as `0x0`. What that would cost is a table — `0x[0x00, 0x48, 0x69]` is bytes in columns, and `curios format` would silently narrow it to `0x[0x0, 0x48, 0x69]`.
#[test]
fn a_padded_numeral_keeps_the_width_it_was_written_at() {
    for source in [
        "0x00",
        "0x0A",
        "0x00FF",
        "0b0001",
        "007",
        "0x[0x00, 0x48, 0x69, 0x0A]",
    ] {
        assert_eq!(
            source.parse::<Term>().unwrap().printed(&SYNTAX).to_string(),
            source
        );
    }
}
