//! Single-precision mathematics that `core` does not offer. Only +, -, * and conversions, each of which IEEE 754
//! defines to the last bit, so the chip and a PC must agree exactly.

const POWERS: [f32; 11] = [1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10];

/// The number `whole.fraction * 10^exponent`. Correctly rounded for up to seven digits and small exponents, because
/// then only one operation rounds. Otherwise the last digit may be off.
pub fn from_decimal(whole: &str, fraction: &str, mut exponent: i32) -> f32 {
    let mut digits = 0u32;
    for (i, c) in whole.bytes().chain(fraction.bytes()).enumerate() {
        let in_fraction = i >= whole.len();
        if digits < 100_000_000 {
            digits = digits * 10 + (c - b'0') as u32;
            exponent -= in_fraction as i32;
        } else {
            exponent += !in_fraction as i32; // no room for more digits: only count them
        }
    }
    while digits != 0 && digits % 10 == 0 && exponent < 0 {
        digits /= 10;
        exponent += 1;
    }
    let mut value = digits as f32;
    while exponent > 0 && value != 0.0 && value.is_finite() {
        let step = exponent.min(10);
        value *= POWERS[step as usize];
        exponent -= step;
    }
    while exponent < 0 && value != 0.0 {
        let step = (-exponent).min(10);
        value /= POWERS[step as usize];
        exponent += step;
    }
    value
}

pub fn floor(x: f32) -> f32 {
    if !(x > -8388608.0 && x < 8388608.0) {
        return x; // so large that it has no fraction, or not a number
    }
    let cut = x as i32 as f32;
    if cut > x { cut - 1.0 } else { cut }
}

/// Sine for quadrant 0, cosine for quadrant 1, and so on.
fn sine_from_quadrant(x: f32, quadrant: i32) -> f32 {
    if !(x > -100_000.0 && x < 100_000.0) {
        return f32::NAN; // the reduction below would leave no correct digits
    }
    // Take away multiples of pi/2, in three parts, so that little is lost to rounding.
    let n = floor(x * core::f32::consts::FRAC_2_PI + 0.5);
    let r = ((x - n * 1.570_312_5) - n * 4.837_513e-4) - n * 7.549_79e-8;
    let r2 = r * r;
    let n = (n as i32).wrapping_add(quadrant);
    let y = if n & 1 == 0 {
        r + r * r2 * (-1.666_665_5e-1 + r2 * (8.332_161e-3 + r2 * -1.951_529_6e-4))
    } else {
        1.0 - 0.5 * r2 + r2 * r2 * (4.166_664_6e-2 + r2 * (-1.388_731_6e-3 + r2 * 2.443_315_7e-5))
    };
    if n & 2 == 0 { y } else { -y }
}

pub fn sin(x: f32) -> f32 {
    sine_from_quadrant(x, 0)
}

pub fn cos(x: f32) -> f32 {
    sine_from_quadrant(x, 1)
}
