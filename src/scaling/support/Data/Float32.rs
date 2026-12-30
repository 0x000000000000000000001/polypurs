#[inline(always)]
pub fn Data_Float32_fromNumber(x: f64) -> f32 { x as f32 }

#[inline(always)]
pub fn Data_Float32_toNumber(x: f32) -> f64 { x as f64 }

#[inline(always)]
pub fn Data_Float32_fromInt(n: i64) -> f32 { (n as i32) as f32 }

#[inline(always)]
pub fn Data_Float32_add(a: f32, b: f32) -> f32 { a + b }

#[inline(always)]
pub fn Data_Float32_sub(a: f32, b: f32) -> f32 { a - b }

#[inline(always)]
pub fn Data_Float32_mul(a: f32, b: f32) -> f32 { a * b }

#[inline(always)]
pub fn Data_Float32_div(a: f32, b: f32) -> f32 { a / b }

#[inline(always)]
pub fn Data_Float32_negate(x: f32) -> f32 { -x }

#[inline(always)]
pub fn Data_Float32_eq(a: f32, b: f32) -> bool { a == b }

#[inline(always)]
pub fn Data_Float32_notEq(a: f32, b: f32) -> bool { a != b }

#[inline(always)]
pub fn Data_Float32_lt(a: f32, b: f32) -> bool { a < b }

#[inline(always)]
pub fn Data_Float32_lte(a: f32, b: f32) -> bool { a <= b }

#[inline(always)]
pub fn Data_Float32_gt(a: f32, b: f32) -> bool { a > b }

#[inline(always)]
pub fn Data_Float32_gte(a: f32, b: f32) -> bool { a >= b }

#[inline(always)]
pub fn Data_Float32_sqrt(x: f32) -> f32 { x.sqrt() }

#[inline(always)]
pub fn Data_Float32_abs(x: f32) -> f32 { x.abs() }

#[inline(always)]
pub fn Data_Float32_min(a: f32, b: f32) -> f32 { a.min(b) }

#[inline(always)]
pub fn Data_Float32_max(a: f32, b: f32) -> f32 { a.max(b) }

#[inline(always)]
pub fn Data_Float32_clamp(x: f32, lo: f32, hi: f32) -> f32 { x.max(lo).min(hi) }

#[inline(always)]
pub fn Data_Float32_floor(x: f32) -> f32 { x.floor() }

#[inline(always)]
pub fn Data_Float32_ceil(x: f32) -> f32 { x.ceil() }

#[inline(always)]
pub fn Data_Float32_round(x: f32) -> f32 { x.round() }

#[inline(always)]
pub fn Data_Float32_sin(x: f32) -> f32 { x.sin() }

#[inline(always)]
pub fn Data_Float32_cos(x: f32) -> f32 { x.cos() }

#[inline(always)]
pub fn Data_Float32_floorToInt(x: f32) -> i64 { (x.floor() as i32) as i64 }
