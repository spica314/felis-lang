//! Arithmetic on canonical decimal naturals above the machine-word range.
use super::NaturalFunction;
use std::{cmp::Ordering, fmt::Write};

const DIGITS_PER_WORD: usize = 9;
const BASE: u64 = 1_000_000_000;
const MAX_DIGITS: usize = 2048;
const MAX_WORDS: usize = MAX_DIGITS.div_ceil(DIGITS_PER_WORD);

fn read(text: &str) -> Option<Vec<u32>> {
    if text.is_empty() || text.len() > MAX_DIGITS || !text.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    Some(
        text.as_bytes()
            .rchunks(DIGITS_PER_WORD)
            .map(|digits| {
                digits
                    .iter()
                    .fold(0, |word, digit| word * 10 + u32::from(digit - b'0'))
            })
            .collect(),
    )
}

fn trim(words: &mut Vec<u32>) {
    while words.len() > 1 && words.last() == Some(&0) {
        words.pop();
    }
}

fn render(words: &[u32]) -> String {
    let mut words = words.iter().rev().skip_while(|&&word| word == 0);
    let Some(first) = words.next() else {
        return "0".into();
    };
    let mut digits = first.to_string();
    for word in words {
        write!(digits, "{word:09}").expect("write to String");
    }
    digits
}

fn add(left: &[u32], right: &[u32]) -> Vec<u32> {
    let length = left.len().max(right.len());
    let mut sum = Vec::with_capacity(length + 1);
    let mut carry = 0;
    for i in 0..length {
        let word = u64::from(left.get(i).copied().unwrap_or(0))
            + u64::from(right.get(i).copied().unwrap_or(0))
            + carry;
        sum.push((word % BASE) as u32);
        carry = word / BASE;
    }
    if carry != 0 {
        sum.push(carry as u32);
    }
    sum
}

fn subtract(left: &[u32], right: &[u32]) -> Vec<u32> {
    let mut difference = Vec::with_capacity(left.len());
    let mut borrow = 0;
    for (i, &word) in left.iter().enumerate() {
        let word = i64::from(word) - i64::from(right.get(i).copied().unwrap_or(0)) - borrow;
        borrow = i64::from(word < 0);
        difference.push((word + borrow * BASE as i64) as u32);
    }
    difference
}

fn multiply(left: &[u32], right: &[u32]) -> Option<Vec<u32>> {
    if left == [0] || right == [0] {
        return Some(vec![0]);
    }
    let length = left.len() + right.len();
    if length > MAX_WORDS + 1 {
        return None;
    }
    let mut product = vec![0; length];
    for (i, &left) in left.iter().enumerate() {
        let mut carry = 0;
        for (j, &right) in right.iter().enumerate() {
            let word = u64::from(product[i + j]) + u64::from(left) * u64::from(right) + carry;
            product[i + j] = (word % BASE) as u32;
            carry = word / BASE;
        }
        product[i + right.len()] = carry as u32;
    }
    trim(&mut product);
    (product.len() <= MAX_WORDS).then_some(product)
}

fn power(mut base: Vec<u32>, mut exponent: u32) -> Option<Vec<u32>> {
    let mut result = vec![1];
    while exponent != 0 {
        if exponent & 1 != 0 {
            result = multiply(&result, &base)?;
        }
        exponent >>= 1;
        if exponent != 0 {
            base = multiply(&base, &base)?;
        }
    }
    Some(result)
}

fn compare(left: &[u32], right: &[u32]) -> Ordering {
    left.len()
        .cmp(&right.len())
        .then_with(|| left.iter().rev().cmp(right.iter().rev()))
}

fn multiply_word(words: &[u32], digit: u32, product: &mut Vec<u32>) {
    product.clear();
    let mut carry = 0;
    for &word in words {
        let value = u64::from(word) * u64::from(digit) + carry;
        product.push((value % BASE) as u32);
        carry = value / BASE;
    }
    if carry != 0 {
        product.push(carry as u32);
    }
}

fn divide_with_remainder(mut dividend: Vec<u32>, mut divisor: Vec<u32>) -> (Vec<u32>, Vec<u32>) {
    trim(&mut dividend);
    trim(&mut divisor);
    if divisor == [0] {
        return (vec![0], dividend);
    }

    let mut quotient = Vec::with_capacity(dividend.len());
    let mut remainder = vec![0];
    let mut product = Vec::with_capacity(divisor.len() + 1);
    for word in dividend.into_iter().rev() {
        // The previous remainder is smaller than the divisor. Appending a
        // base-BASE digit therefore introduces at most one quotient digit.
        if remainder == [0] {
            remainder[0] = word;
        } else {
            remainder.insert(0, word);
        }
        if compare(&remainder, &divisor).is_lt() {
            quotient.push(0);
            continue;
        }

        let mut lower = 1;
        let mut upper = BASE as u32;
        while lower < upper {
            let digit = (lower + upper) / 2;
            multiply_word(&divisor, digit, &mut product);
            if compare(&product, &remainder).is_gt() {
                upper = digit;
            } else {
                lower = digit + 1;
            }
        }
        let digit = lower - 1;
        quotient.push(digit);
        multiply_word(&divisor, digit, &mut product);
        remainder = subtract(&remainder, &product);
        trim(&mut remainder);
    }
    quotient.reverse();
    trim(&mut quotient);
    (quotient, remainder)
}

pub(super) fn compute(function: NaturalFunction, left: &str, right: &str) -> Option<String> {
    let value = match function {
        NaturalFunction::Add => add(&read(left)?, &read(right)?),
        NaturalFunction::Subtract => {
            if (left.len(), left) <= (right.len(), right) {
                return Some("0".into());
            }
            subtract(&read(left)?, &read(right)?)
        }
        NaturalFunction::Multiply => multiply(&read(left)?, &read(right)?)?,
        NaturalFunction::Divide => divide_with_remainder(read(left)?, read(right)?).0,
        NaturalFunction::Remainder => divide_with_remainder(read(left)?, read(right)?).1,
        NaturalFunction::Power => {
            if right == "0" {
                return Some("1".into());
            }
            if matches!(left, "0" | "1") {
                return Some(left.into());
            }
            power(read(left)?, right.parse().ok()?)?
        }
        _ => return None,
    };
    let digits = render(&value);
    (digits.len() <= MAX_DIGITS).then_some(digits)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn large_division_matches_word_arithmetic_and_preserves_zero_conventions() {
        let mut state = 1u128;
        let mut next = || {
            state = state
                .wrapping_mul(0xEAA5_03E5_8206_3898_3D47_DA82_3F8F_AB4D)
                .wrapping_add(1);
            state
        };
        for _ in 0..512 {
            let left = next();
            let right = next() >> (next() % 125);
            let left_text = left.to_string();
            let right_text = right.to_string();
            assert_eq!(
                compute(NaturalFunction::Divide, &left_text, &right_text),
                Some(left.checked_div(right).unwrap_or(0).to_string()),
            );
            assert_eq!(
                compute(NaturalFunction::Remainder, &left_text, &right_text),
                Some(left.checked_rem(right).unwrap_or(left).to_string()),
            );
        }

        let left = "4999999749999989999999899999999750000000";
        let right = "299999991999999779999999200000003";
        assert_eq!(
            compute(NaturalFunction::Divide, left, right).as_deref(),
            Some("16666666"),
        );
        assert_eq!(
            compute(NaturalFunction::Remainder, left, right).as_deref(),
            Some("83333321666666433333332500000002"),
        );
        assert_eq!(compute(NaturalFunction::Divide, left, "0").as_deref(), Some("0"));
        assert_eq!(compute(NaturalFunction::Remainder, left, "0").as_deref(), Some(left));
    }

    #[test]
    fn large_words_carry_borrow_and_power_exactly() {
        use NaturalFunction::*;
        assert_eq!(
            compute(Add, "999999999999999999", "1").as_deref(),
            Some("1000000000000000000")
        );
        assert_eq!(
            compute(Subtract, "1000000000000000000", "1").as_deref(),
            Some("999999999999999999")
        );
        assert_eq!(
            compute(Subtract, "1", "1000000000000000000").as_deref(),
            Some("0")
        );
        assert_eq!(
            compute(Multiply, "999999999", "999999999").as_deref(),
            Some("999999998000000001")
        );
        assert_eq!(
            compute(Power, "2", "128").as_deref(),
            Some("340282366920938463463374607431768211456")
        );
        assert_eq!(compute(Power, "0", "0").as_deref(), Some("1"));
        assert_eq!(compute(Power, "2", "100001"), None);
    }
}
