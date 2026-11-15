//! `.a` to `.z` in doubles: R's `NA_real_` (a NaN whose low word is
//! 1954) with the letter's ASCII code in bits 32 to 39, the bits haven's
//! tagged NAs and the `dta` profile use. A file keeps them as DOUBLE
//! values, so a read passes their bits through unchanged.

/// R's `NA_real_`.
pub const NA_BITS: u64 = 0x7ff0_0000_0000_07a2;

pub fn na() -> f64 {
    f64::from_bits(NA_BITS)
}

/// `.a` to `.z` for the letter `b'a'` to `b'z'`.
pub fn tagged(letter: u8) -> f64 {
    f64::from_bits(NA_BITS | (u64::from(letter) << 32))
}

/// The letter of a double whose bits are exactly a tagged NA.
#[cfg(test)]
pub fn letter(x: f64) -> Option<u8> {
    let bits = x.to_bits();
    let tag = ((bits >> 32) & 0xff) as u8;
    (bits & !(0xff << 32) == NA_BITS && tag.is_ascii_lowercase()).then_some(tag)
}

/// Whether R calls `x` NA (`NA`, or `.a` to `.z`): a NaN whose low word
/// is 1954, quieted or not. Any other NaN is NaN.
pub fn is_r_na(x: f64) -> bool {
    x.is_nan() && x.to_bits() as u32 == 1954
}
