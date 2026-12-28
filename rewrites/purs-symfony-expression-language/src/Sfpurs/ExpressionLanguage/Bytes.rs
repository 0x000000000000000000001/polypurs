use std::borrow::Cow;

#[inline]
pub fn byteLength(s: &str) -> i64 {
    s.len() as i64
}

#[inline]
pub fn byteAt(i: i64, s: &str) -> i64 {
    let bytes = s.as_bytes();
    if i < 0 || (i as usize) >= bytes.len() {
        return -1;
    }
    bytes[i as usize] as i64
}

#[inline]
pub fn byteSlice(start: i64, end: i64, s: &str) -> Cow<'_, str> {
    let n = s.len() as i64;
    let a = start.max(0) as usize;
    let b = end.min(n) as usize;
    if b <= a {
        return Cow::Borrowed("");
    }
    if let Some(sub) = s.get(a..b) {
        return Cow::Borrowed(sub);
    }
    String::from_utf8_lossy(&s.as_bytes()[a..b])
}

#[inline]
pub fn indexOfFrom(needle: &str, from: i64, s: &str) -> i64 {
    let n = s.len() as i64;
    if from < 0 || from > n {
        return -1;
    }
    let start = from as usize;
    if let Some(hay) = s.get(start..) {
        return match hay.find(needle) {
            Some(idx) => from + (idx as i64),
            None => -1,
        };
    }
    let hay = &s.as_bytes()[start..];
    let pat = needle.as_bytes();
    if pat.is_empty() {
        return from;
    }
    match hay.windows(pat.len()).position(|w| w == pat) {
        Some(idx) => from + (idx as i64),
        None => -1,
    }
}

#[inline]
pub fn normalizeWs(s: &str) -> Cow<'_, str> {
    let bytes = s.as_bytes();
    let mut needs_copy = false;
    for &b in bytes {
        if matches!(b, b'\r' | b'\n' | b'\t' | 0x0b | 0x0c) {
            needs_copy = true;
            break;
        }
    }
    if !needs_copy {
        return Cow::Borrowed(s);
    }
    let mut buf = bytes.to_vec();
    for b in &mut buf {
        if matches!(*b, b'\r' | b'\n' | b'\t' | 0x0b | 0x0c) {
            *b = b' ';
        }
    }
    // Replacing ASCII whitespace bytes with ASCII space preserves UTF-8 validity.
    Cow::Owned(unsafe { String::from_utf8_unchecked(buf) })
}

#[inline]
pub fn joinStrings(parts: Vec<String>) -> String {
    let total: usize = parts.iter().map(String::len).sum();
    let mut out = String::with_capacity(total);
    for p in parts {
        out.push_str(&p);
    }
    out
}

#[inline]
pub fn parseFloatRaw(s: &str) -> f64 {
    s.trim().parse::<f64>().unwrap_or(0.0)
}

#[inline]
pub fn formatPhpFloat(n: f64) -> String {
    if n.is_nan() {
        return "NAN".to_owned();
    }
    if n.is_infinite() {
        return if n.is_sign_positive() {
            "INF".to_owned()
        } else {
            "-INF".to_owned()
        };
    }
    let abs = n.abs();
    if abs != 0.0 && (!(1e-4..1e14).contains(&abs)) {
        let s = format!("{:E}", n);
        let (mant, exp_part) = s.split_once('E').unwrap();
        let (sign, digits_raw) = if let Some(d) = exp_part.strip_prefix('-') {
            ("-", d)
        } else if let Some(d) = exp_part.strip_prefix('+') {
            ("+", d)
        } else {
            ("+", exp_part)
        };
        let digits = digits_raw.trim_start_matches('0');
        let digits = if digits.is_empty() { "0" } else { digits };
        return if mant.contains('.') {
            format!("{mant}E{sign}{digits}")
        } else {
            format!("{mant}.0E{sign}{digits}")
        };
    }
    let s = n.to_string();
    if s.contains('.') {
        s
    } else {
        format!("{s}.0")
    }
}

#[inline]
pub fn parseInt64(s: &str) -> i64 {
    s.trim().parse::<i64>().unwrap_or(0)
}

#[inline]
pub fn isInt64String(s: &str) -> bool {
    s.parse::<i64>().is_ok()
}

#[inline]
pub fn byteToCharStr(b: i64) -> String {
    char::from((b & 0xFF) as u8).to_string()
}
