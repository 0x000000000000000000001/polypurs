#[inline]
pub fn rtrimDots(s: &str) -> &str {
    s.trim_end_matches('.')
}

#[inline]
pub fn arrSnoc(s: String, mut a: Vec<String>) -> Vec<String> {
    a.push(s);
    a
}
