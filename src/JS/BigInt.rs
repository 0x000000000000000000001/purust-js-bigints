// Native `JS.BigInt` operations. Semantics follow the JavaScript FFI:
// arbitrary-precision integers with two's-complement bitwise operators,
// sign-aware shifts, `BigInt.asIntN/asUintN` wrapping and the same fallible
// string/number conversions.
pub use num_bigint_dig::BigInt;
use num_traits::{Pow, Signed};

fn parse_decimal(text: &str) -> Option<BigInt> {
    BigInt::parse_bytes(text.as_bytes(), 10)
}

/// `BigInt(string)` accepts trimmed decimal literals with an optional sign,
/// and unsigned `0x`/`0o`/`0b` prefixed integers. Exponent notation, fraction
/// digits and prefixed signs throw in JavaScript, so they fail here too.
fn parse_js_bigint(text: &str) -> Option<BigInt> {
    let text = text.trim_matches(|c: char| {
        matches!(
            c,
            '\t'..='\r'
                | ' '
                | '\u{a0}'
                | '\u{1680}'
                | '\u{2000}'..='\u{200a}'
                | '\u{2028}'
                | '\u{2029}'
                | '\u{202f}'
                | '\u{205f}'
                | '\u{3000}'
                | '\u{feff}'
        )
    });
    if text.is_empty() {
        return Some(BigInt::from(0));
    }
    if let Some(digits) = text.strip_prefix("0x").or_else(|| text.strip_prefix("0X")) {
        return BigInt::parse_bytes(digits.as_bytes(), 16);
    }
    if let Some(digits) = text.strip_prefix("0o").or_else(|| text.strip_prefix("0O")) {
        return BigInt::parse_bytes(digits.as_bytes(), 8);
    }
    if let Some(digits) = text.strip_prefix("0b").or_else(|| text.strip_prefix("0B")) {
        return BigInt::parse_bytes(digits.as_bytes(), 2);
    }
    let (negative, digits) = match text.as_bytes()[0] {
        b'-' => (true, &text[1..]),
        b'+' => (false, &text[1..]),
        _ => (false, text),
    };
    if digits.is_empty() || !digits.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }
    let value = BigInt::parse_bytes(digits.as_bytes(), 10)?;
    Some(if negative { -value } else { value })
}

pub fn fromStringImpl<J, N>(_just: J, _nothing: N, text: &str) -> Option<BigInt> {
    parse_js_bigint(text)
}

pub fn fromStringAsImpl<J, N>(_just: J, _nothing: N, radix: i64, text: &str) -> Option<BigInt> {
    let text = text.trim();
    if !(2..=36).contains(&radix) || text.is_empty() {
        return None;
    }
    let (digits, negative) = match text.as_bytes()[0] {
        b'-' => (&text[1..], true),
        b'+' => (&text[1..], false),
        _ => (text, false),
    };
    if digits.is_empty() {
        return None;
    }
    let value = BigInt::parse_bytes(digits.as_bytes(), radix as u32)?;
    Some(if negative { -value } else { value })
}

pub fn fromNumberImpl<J, N>(_just: J, _nothing: N, number: f64) -> Option<BigInt> {
    if !number.is_finite() || number.fract() != 0.0 {
        return None;
    }
    format!("{number:.0}").parse::<BigInt>().ok()
}

pub fn fromInt(value: i64) -> BigInt {
    BigInt::from(value)
}

pub fn fromTypeLevelInt(text: &str) -> BigInt {
    parse_decimal(text.trim()).unwrap_or_else(|| panic!("JS.BigInt.fromTypeLevelInt: {text}"))
}

pub fn toNumber(value: &BigInt) -> f64 {
    value.to_string().parse::<f64>().unwrap_or(f64::NAN)
}

pub fn biZero() -> BigInt {
    BigInt::from(0)
}

pub fn biOne() -> BigInt {
    BigInt::from(1)
}

pub fn biAdd(left: &BigInt, right: &BigInt) -> BigInt {
    left + right
}

pub fn biSub(left: &BigInt, right: &BigInt) -> BigInt {
    left - right
}

pub fn biMul(left: &BigInt, right: &BigInt) -> BigInt {
    left * right
}

/// JavaScript `%` for BigInt: the result takes the sign of the divisor.
fn js_remainder(left: &BigInt, right: &BigInt) -> BigInt {
    if right == &BigInt::from(0) {
        return BigInt::from(0);
    }
    let divisor = right.abs();
    let remainder = left % &divisor;
    let remainder = if remainder < BigInt::from(0) {
        remainder + &divisor
    } else {
        remainder
    };
    remainder % &divisor
}

pub fn biMod(left: &BigInt, right: &BigInt) -> BigInt {
    js_remainder(left, right)
}

pub fn biDiv(left: &BigInt, right: &BigInt) -> BigInt {
    if right == &BigInt::from(0) {
        return BigInt::from(0);
    }
    let remainder = js_remainder(left, right);
    (left - &remainder) / right
}

/// `EuclideanRing.degree` for BigInt: the absolute value, saturated to 32-bit Int.
pub fn biDegree(value: &BigInt) -> i32 {
    value.abs().to_string().parse::<i32>().unwrap_or(i32::MAX)
}

pub fn pow(base: &BigInt, exponent: &BigInt) -> BigInt {
    if exponent < &BigInt::from(0) {
        return BigInt::from(0);
    }
    let exponent = exponent.to_string().parse::<u32>().unwrap_or(u32::MAX);
    base.pow(exponent)
}

pub fn not(value: &BigInt) -> BigInt {
    -value - BigInt::from(1)
}

pub fn or(left: &BigInt, right: &BigInt) -> BigInt {
    left | right
}

pub fn xor(left: &BigInt, right: &BigInt) -> BigInt {
    left ^ right
}

pub fn and(left: &BigInt, right: &BigInt) -> BigInt {
    left & right
}

/// BigInt shifts accept negative counts and then shift the other way.
fn shift_count(value: &BigInt) -> i64 {
    value.to_string().parse::<i64>().unwrap_or(0)
}

/// Negative counts are handled by the caller; huge counts cannot be allocated.
fn shift_amount(count: i64) -> usize {
    usize::try_from(count).expect("JS.BigInt: shift count out of range")
}

pub fn shl(value: &BigInt, count: &BigInt) -> BigInt {
    let count = shift_count(count);
    if count >= 0 {
        value << shift_amount(count)
    } else {
        value >> shift_amount(-count)
    }
}

pub fn shr(value: &BigInt, count: &BigInt) -> BigInt {
    let count = shift_count(count);
    if count >= 0 {
        value >> shift_amount(count)
    } else {
        value << shift_amount(-count)
    }
}

pub fn biEquals(left: &BigInt, right: &BigInt) -> bool {
    left == right
}

pub fn biCompare(left: &BigInt, right: &BigInt) -> i64 {
    match left.cmp(right) {
        std::cmp::Ordering::Less => -1,
        std::cmp::Ordering::Equal => 0,
        std::cmp::Ordering::Greater => 1,
    }
}

pub fn toString(value: &BigInt) -> String {
    value.to_string()
}

pub fn toStringAs(radix: i64, value: &BigInt) -> String {
    assert!((2..=36).contains(&radix), "JS.BigInt.toStringAs: radix {radix} is out of range");
    value.to_str_radix(radix as u32)
}

/// `BigInt.asUintN`: reduce to the unsigned lower `bits` bits.
fn as_uint_n(bits: i64, value: &BigInt) -> BigInt {
    if bits <= 0 {
        return BigInt::from(0);
    }
    let modulus = BigInt::from(1) << shift_amount(bits);
    ((value % &modulus) + &modulus) % &modulus
}

pub fn asIntN(bits: i64, value: &BigInt) -> BigInt {
    if bits <= 0 {
        return BigInt::from(0);
    }
    let modulus = BigInt::from(1) << shift_amount(bits);
    let unsigned = as_uint_n(bits, value);
    let half = BigInt::from(1) << shift_amount(bits - 1);
    if unsigned >= half {
        unsigned - modulus
    } else {
        unsigned
    }
}

pub fn asUintN(bits: i64, value: &BigInt) -> BigInt {
    as_uint_n(bits, value)
}
