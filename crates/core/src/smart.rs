//! Raycast-style smart search evaluator: dates, time zones, Unix timestamps,
//! unit & CSS conversions, color formats, text metrics, and arithmetic.
//!
//! Structured as an ordered pipeline that fails gracefully (`None`) so normal
//! app/file/web search stays clean and free of false positives.
use crate::calc;
use crate::color::Color;
use crate::date::{clock, Date, DAY};

#[derive(Clone, Debug, PartialEq)]
pub enum Kind {
    Math,
    Unit,
    Date,
    TimeZone,
    Timestamp,
    Color(Color),
    Css,
    Text,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Answer {
    /// Formatted answer shown on the card.
    pub value: String,
    /// Clean text copied to clipboard on Enter.
    pub copy: String,
    /// Explanation / normalized query / subtitle.
    pub detail: String,
    pub kind: Kind,
    /// Secondary copyable variants: `(static label, value)`.
    pub more: Vec<(&'static str, String)>,
}

/// Evaluate `query` through the ordered smart-search pipeline.
/// - `today`: user's current civil date
/// - `now_local`: current local Unix seconds (matching `date::Date::of`)
/// - `now_utc`: current UTC Unix seconds
/// - `tz_offset_min`: user's local offset from UTC in minutes (e.g. +330 for IST, -300 for EST)
pub fn eval(query: &str, today: Date, _now_local: i64, now_utc: i64, tz_offset_min: i64) -> Option<Answer> {
    let q = sanitize(query);
    if q.is_empty() {
        return None;
    }
    let low = q.to_lowercase();

    // High-confidence fast paths first.
    if let Some(a) = eval_base64(&q, &low) {
        return Some(a);
    }
    if let Some(a) = eval_color(&q, &low) {
        return Some(a);
    }
    if let Some(a) = eval_timestamp(&low, now_utc, tz_offset_min) {
        return Some(a);
    }
    if let Some(a) = eval_text_stats(&q, &low) {
        return Some(a);
    }
    if let Some(a) = eval_base(&low) {
        return Some(a);
    }
    if let Some(a) = eval_css(&low) {
        return Some(a);
    }

    // Domain evaluators.
    if let Some(a) = eval_timezone(&low, now_utc, tz_offset_min) {
        return Some(a);
    }
    if let Some(a) = eval_date(&low, today) {
        return Some(a);
    }
    if let Some(a) = eval_percent_nl(&low) {
        return Some(a);
    }
    if let Some(a) = eval_units(&low) {
        return Some(a);
    }
    // Fall through to pure math engine (with degree trig preprocessing; rejects bare numbers).
    let math_q = preprocess_trig_deg(&low);
    let x = calc::eval(&math_q, false)?;
    let s = calc::show(x);
    Some(Answer { value: s.clone(), copy: s.replace(' ', ""), detail: q, kind: Kind::Math, more: vec![] })
}

// ---------------------------------------------------------------------------
// Base64 Encode / Decode (pure RFC 4648, zero dependencies)
// ---------------------------------------------------------------------------

fn b64_encode(bytes: &[u8]) -> String {
    const T: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let b0 = chunk[0] as u32;
        let b1 = chunk.get(1).copied().unwrap_or(0) as u32;
        let b2 = chunk.get(2).copied().unwrap_or(0) as u32;
        let n = (b0 << 16) | (b1 << 8) | b2;
        out.push(T[((n >> 18) & 63) as usize] as char);
        out.push(T[((n >> 12) & 63) as usize] as char);
        out.push(if chunk.len() > 1 { T[((n >> 6) & 63) as usize] as char } else { '=' });
        out.push(if chunk.len() > 2 { T[(n & 63) as usize] as char } else { '=' });
    }
    out
}

fn b64_decode(s: &str) -> Option<String> {
    let val = |c: u8| -> Option<u32> {
        Some(match c {
            b'A'..=b'Z' => (c - b'A') as u32,
            b'a'..=b'z' => (c - b'a' + 26) as u32,
            b'0'..=b'9' => (c - b'0' + 52) as u32,
            b'+' => 62,
            b'/' => 63,
            _ => return None,
        })
    };
    let raw: Vec<u8> = s.bytes().filter(|b| !b.is_ascii_whitespace()).collect();
    if raw.is_empty() || raw.len() % 4 != 0 {
        return None;
    }
    let mut out = Vec::with_capacity(raw.len() / 4 * 3);
    for chunk in raw.chunks(4) {
        let a = val(chunk[0])?;
        let b = val(chunk[1])?;
        out.push(((a << 2) | (b >> 4)) as u8);
        if chunk[2] != b'=' {
            let c = val(chunk[2])?;
            out.push((((b & 15) << 4) | (c >> 2)) as u8);
            if chunk[3] != b'=' {
                let d = val(chunk[3])?;
                out.push((((c & 3) << 6) | d) as u8);
            }
        } else if chunk[3] != b'=' {
            return None;
        }
    }
    String::from_utf8(out).ok()
}

fn eval_base64(orig: &str, low: &str) -> Option<Answer> {
    for p in ["base64 encode ", "b64 encode ", "encode base64 "] {
        if low.starts_with(p) {
            let payload = orig[p.len()..].trim();
            if payload.is_empty() {
                return None;
            }
            let enc = b64_encode(payload.as_bytes());
            return Some(Answer { value: enc.clone(), copy: enc, detail: format!("Base64 encode · {} chars", payload.chars().count()), kind: Kind::Text, more: vec![] });
        }
    }
    for p in ["base64 decode ", "b64 decode ", "decode base64 "] {
        if low.starts_with(p) {
            let payload = orig[p.len()..].trim();
            let dec = b64_decode(payload)?;
            return Some(Answer { value: dec.clone(), copy: dec, detail: "Base64 decode".into(), kind: Kind::Text, more: vec![] });
        }
    }
    None
}

// ---------------------------------------------------------------------------
// Number Base Conversions (binary, octal, decimal, hex)
// ---------------------------------------------------------------------------

fn parse_based_int(s: &str) -> Option<i128> {
    let s = s.trim().replace('_', "");
    if let Some(h) = s.strip_prefix("0x") {
        i128::from_str_radix(h, 16).ok()
    } else if let Some(b) = s.strip_prefix("0b") {
        i128::from_str_radix(b, 2).ok()
    } else if let Some(o) = s.strip_prefix("0o") {
        i128::from_str_radix(o, 8).ok()
    } else {
        s.parse::<i128>().ok()
    }
}

fn eval_base(low: &str) -> Option<Answer> {
    let (lhs, rhs) = split_conv(low)?;
    let n = parse_based_int(lhs)?;
    let target = rhs.trim();
    let val = match target {
        "hex" | "hexadecimal" | "base16" => {
            if n < 0 {
                format!("-0x{:x}", n.unsigned_abs())
            } else {
                format!("0x{n:x}")
            }
        }
        "bin" | "binary" | "base2" => {
            if n < 0 {
                format!("-0b{:b}", n.unsigned_abs())
            } else {
                format!("0b{n:b}")
            }
        }
        "oct" | "octal" | "base8" => {
            if n < 0 {
                format!("-0o{:o}", n.unsigned_abs())
            } else {
                format!("0o{n:o}")
            }
        }
        "dec" | "decimal" | "base10" => n.to_string(),
        _ => return None,
    };
    let mut more = vec![];
    if n >= 0 {
        let dec = n.to_string();
        let hex = format!("0x{n:x}");
        let bin = format!("0b{n:b}");
        for (label, v) in [("Copy decimal", dec), ("Copy hex", hex), ("Copy binary", bin)] {
            if v != val {
                more.push((label, v));
            }
        }
    }
    Some(Answer { value: val.clone(), copy: val, detail: format!("{lhs} → {target}"), kind: Kind::Math, more })
}

// ---------------------------------------------------------------------------
// Natural-language percentages & degree trig preprocessing
// ---------------------------------------------------------------------------

fn eval_percent_nl(low: &str) -> Option<Answer> {
    // "50 is what percent of 200" / "50 is what % of 200"
    for sep in [" is what percent of ", " is what % of "] {
        if let Some((a, b)) = low.split_once(sep) {
            let x = a.trim().parse::<f64>().ok()?;
            let y = b.trim().trim_end_matches('?').trim().parse::<f64>().ok()?;
            if y == 0.0 {
                return None;
            }
            let pct = x / y * 100.0;
            let s = format!("{}%", fmt_num(pct, 4));
            return Some(Answer { value: s.clone(), copy: s, detail: format!("{a} / {b} × 100"), kind: Kind::Math, more: vec![] });
        }
    }
    // "what percent of 200 is 50"
    for p in ["what percent of ", "what % of "] {
        if let Some(rest) = low.strip_prefix(p) {
            if let Some((b, a)) = rest.split_once(" is ") {
                let y = b.trim().parse::<f64>().ok()?;
                let x = a.trim().trim_end_matches('?').trim().parse::<f64>().ok()?;
                if y == 0.0 {
                    return None;
                }
                let pct = x / y * 100.0;
                let s = format!("{}%", fmt_num(pct, 4));
                return Some(Answer { value: s.clone(), copy: s, detail: format!("{a} / {b} × 100"), kind: Kind::Math, more: vec![] });
            }
        }
    }
    // "200 + 18%" / "200 - 25%" (Raycast percentage markup/discount behavior)
    let compact: String = low.chars().filter(|c| !c.is_whitespace()).collect();
    if let Some(pct_body) = compact.strip_suffix('%') {
        if let Some(pos) = pct_body.rfind(['+', '-']).filter(|&i| i > 0) {
            let base = pct_body[..pos].parse::<f64>().ok()?;
            let pct = pct_body[pos + 1..].parse::<f64>().ok()?;
            let op = pct_body.as_bytes()[pos];
            let res = if op == b'+' { base * (1.0 + pct / 100.0) } else { base * (1.0 - pct / 100.0) };
            let s = calc::show(res);
            let sign = if op == b'+' { '+' } else { '-' };
            return Some(Answer { value: s.clone(), copy: s, detail: format!("{base} {sign} {pct}% ({})", calc::show(base * pct / 100.0)), kind: Kind::Math, more: vec![] });
        }
    }
    None
}

/// Rewrite `sin(45 deg)` / `cos(60°)` / `tan(45 degrees)` into radians before passing to `calc::eval`.
fn preprocess_trig_deg(low: &str) -> String {
    let mut out = low.to_string();
    for func in ["sin(", "cos(", "tan("] {
        let mut rebuilt = String::with_capacity(out.len());
        let mut rest = out.as_str();
        while let Some(idx) = rest.find(func) {
            rebuilt.push_str(&rest[..idx + func.len()]);
            rest = &rest[idx + func.len()..];
            if let Some(end) = rest.find(')') {
                let inside = rest[..end].trim();
                let deg = inside.strip_suffix("degrees").or_else(|| inside.strip_suffix("degree")).or_else(|| inside.strip_suffix("deg")).or_else(|| inside.strip_suffix('°'));
                if let Some(num) = deg {
                    rebuilt.push_str(&format!("({})*pi/180", num.trim()));
                } else {
                    rebuilt.push_str(inside);
                }
                rebuilt.push(')');
                rest = &rest[end + 1..];
            } else {
                break;
            }
        }
        rebuilt.push_str(rest);
        out = rebuilt;
    }
    out
}

// ---------------------------------------------------------------------------
// Stage 1: Sanitizer
// ---------------------------------------------------------------------------

fn sanitize(s: &str) -> String {
    let trimmed = s.trim();
    let low = trimmed.to_lowercase();
    let stripped =
        if low.starts_with("base64 ") || low.starts_with("b64 ") || low.starts_with("decode base64 ") || low.starts_with("encode base64 ") { trimmed } else { trimmed.trim_end_matches('=') };
    let replaced = stripped.replace('×', "*").replace('÷', "/").replace('−', "-").replace(['’', '‘'], "'").replace(['”', '“'], "\"");
    replaced.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn fmt_num(v: f64, max_dec: usize) -> String {
    if !v.is_finite() {
        return String::new();
    }
    if (v - v.round()).abs() < 1e-9 && v.abs() < 1e15 {
        return format!("{}", v.round() as i64);
    }
    if v.abs() >= 1e9 || (v != 0.0 && v.abs() < 1e-6) {
        return format!("{v:.6e}");
    }
    let s = format!("{v:.max_dec$}");
    s.trim_end_matches('0').trim_end_matches('.').to_string()
}

fn fmt_date_long(d: Date) -> String {
    const DAYS: [&str; 7] = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"];
    const MONTHS: [&str; 12] = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"];
    let wd = DAYS[d.weekday()];
    let mo = MONTHS[(d.m.saturating_sub(1) as usize).min(11)];
    format!("{wd}, {} {mo} {}", d.d, d.y)
}

fn fmt_datetime(secs: i64) -> String {
    let d = Date::of(secs);
    let m = secs.rem_euclid(DAY) / 60;
    format!("{} · {}", fmt_date_long(d), clock(m, false))
}

fn fmt_offset(mins: i64) -> String {
    let sign = if mins < 0 { '-' } else { '+' };
    let a = mins.abs();
    let (h, m) = (a / 60, a % 60);
    if m == 0 {
        format!("UTC{sign}{h}")
    } else {
        format!("UTC{sign}{h}:{m:02}")
    }
}

fn plural_word(n: i64, one: &str, many: &str) -> &'static str {
    // Leak-free static match via return of caller slices.
    if n.abs() == 1 {
        match one {
            "day" => "day",
            "week" => "week",
            "month" => "month",
            "year" => "year",
            "hour" => "hour",
            "char" => "character",
            "word" => "word",
            _ => "",
        }
    } else {
        match many {
            "days" => "days",
            "weeks" => "weeks",
            "months" => "months",
            "years" => "years",
            "hours" => "hours",
            "chars" => "characters",
            "words" => "words",
            _ => "",
        }
    }
}

/// Split `"<lhs> <to|in|as|into|->|=>|==> <rhs>"` on the last conversion connector.
fn split_conv(s: &str) -> Option<(&str, &str)> {
    for sep in [" => ", " -> ", " into ", " to ", " in ", " as "] {
        if let Some((a, b)) = s.rsplit_once(sep) {
            let (a, b) = (a.trim(), b.trim());
            if !a.is_empty() && !b.is_empty() {
                return Some((a, b));
            }
        }
    }
    None
}

// ---------------------------------------------------------------------------
// Stage 2a: Colors
// ---------------------------------------------------------------------------

fn parse_color_expr(low: &str) -> Option<Color> {
    let s = low.trim();
    if let Some(hex) = s.strip_prefix('#') {
        if hex.len() == 6 {
            return Color::parse(s);
        }
        if hex.len() == 3 && hex.chars().all(|c| c.is_ascii_hexdigit()) {
            let mut full = String::with_capacity(6);
            for ch in hex.chars() {
                full.push(ch);
                full.push(ch);
            }
            return Color::parse(&full);
        }
        return None;
    }
    if let Some(inner) = s.strip_prefix("rgb(").and_then(|r| r.strip_suffix(')')) {
        let parts: Vec<f32> = inner.split([',', ' ']).filter(|p| !p.is_empty()).filter_map(|p| p.parse().ok()).collect();
        if parts.len() == 3 && parts.iter().all(|v| (0.0..=255.0).contains(v)) {
            return Some(Color { r: parts[0] / 255.0, g: parts[1] / 255.0, b: parts[2] / 255.0, a: 1.0 });
        }
        return None;
    }
    if let Some(inner) = s.strip_prefix("hsl(").and_then(|r| r.strip_suffix(')')) {
        let parts: Vec<f32> = inner.split([',', ' ']).filter(|p| !p.is_empty()).filter_map(|p| p.trim_end_matches('%').trim_end_matches("deg").parse().ok()).collect();
        if parts.len() == 3 && (0.0..=100.0).contains(&parts[1]) && (0.0..=100.0).contains(&parts[2]) {
            return Some(Color::from_hsl(parts[0], parts[1] / 100.0, parts[2] / 100.0));
        }
    }
    None
}

fn fmt_rgb(c: Color) -> String {
    let q = |v: f32| (v.clamp(0.0, 1.0) * 255.0).round() as u8;
    format!("rgb({}, {}, {})", q(c.r), q(c.g), q(c.b))
}

fn fmt_hsl(c: Color) -> String {
    let (h, s, l) = c.hsl();
    format!("hsl({}, {}%, {}%)", h.round() as i32, (s * 100.0).round() as i32, (l * 100.0).round() as i32)
}

fn eval_color(orig: &str, low: &str) -> Option<Answer> {
    let (c, target) = if let Some((lhs, rhs)) = split_conv(low) { (parse_color_expr(lhs)?, Some(rhs)) } else { (parse_color_expr(low)?, None) };
    let hex = c.hex();
    let rgb = fmt_rgb(c);
    let hsl = fmt_hsl(c);
    let value = match target {
        Some("rgb") => rgb.clone(),
        Some("hsl") => hsl.clone(),
        Some("hex") => hex.clone(),
        Some(_) => return None,
        None if low.starts_with('#') => rgb.clone(),
        None => hex.clone(),
    };
    let mut more = vec![];
    for (label, v) in [("Copy HEX", &hex), ("Copy RGB", &rgb), ("Copy HSL", &hsl)] {
        if *v != value {
            more.push((label, v.clone()));
        }
    }
    Some(Answer { value: value.clone(), copy: value, detail: orig.to_string(), kind: Kind::Color(c), more })
}

// ---------------------------------------------------------------------------
// Stage 2b: Unix Timestamps
// ---------------------------------------------------------------------------

fn eval_timestamp(low: &str, now_utc: i64, tz_offset_min: i64) -> Option<Answer> {
    let now_queries = ["now in unix", "now unix", "unix now", "today timestamp", "now timestamp", "current timestamp", "current unix", "epoch now", "unix timestamp"];
    if now_queries.contains(&low) {
        let s = now_utc.to_string();
        let ms = (now_utc * 1000).to_string();
        return Some(Answer {
            value: s.clone(),
            copy: s,
            detail: format!("{} ({})", fmt_datetime(now_utc + tz_offset_min * 60), fmt_offset(tz_offset_min)),
            kind: Kind::Timestamp,
            more: vec![("Copy milliseconds", ms)],
        });
    }
    // Strictly 10-digit seconds or 13-digit milliseconds (years ~2001–2100) to avoid false positives.
    if low.chars().all(|c| c.is_ascii_digit()) {
        if low.len() == 10 {
            let secs = low.parse::<i64>().ok()?;
            if (1_000_000_000..=4_102_444_800).contains(&secs) {
                let local = fmt_datetime(secs + tz_offset_min * 60);
                let utc = format!("{} UTC", fmt_datetime(secs));
                return Some(Answer {
                    value: local.clone(),
                    copy: local,
                    detail: format!("Unix epoch · {}", fmt_offset(tz_offset_min)),
                    kind: Kind::Timestamp,
                    more: vec![("Copy UTC", utc), ("Copy ISO", iso_utc(secs))],
                });
            }
        } else if low.len() == 13 {
            let ms = low.parse::<i64>().ok()?;
            let secs = ms / 1000;
            if (1_000_000_000..=4_102_444_800).contains(&secs) {
                let local = fmt_datetime(secs + tz_offset_min * 60);
                let utc = format!("{} UTC", fmt_datetime(secs));
                return Some(Answer {
                    value: local.clone(),
                    copy: local,
                    detail: format!("Unix ms · {}", fmt_offset(tz_offset_min)),
                    kind: Kind::Timestamp,
                    more: vec![("Copy UTC", utc), ("Copy ISO", iso_utc(secs))],
                });
            }
        }
    }
    None
}

fn iso_utc(secs: i64) -> String {
    let d = Date::of(secs);
    let rem = secs.rem_euclid(DAY);
    format!("{}T{:02}:{:02}:{:02}Z", d.key(), rem / 3600, rem / 60 % 60, rem % 60)
}

// ---------------------------------------------------------------------------
// Stage 2c: Text Statistics (explicit prefix so normal searches stay clean)
// ---------------------------------------------------------------------------

fn eval_text_stats(orig: &str, low: &str) -> Option<Answer> {
    let rest = ["len ", "length ", "chars ", "words ", "count "].iter().find_map(|p| low.strip_prefix(p).map(|_| orig[p.len()..].trim()))?;
    if rest.is_empty() {
        return None;
    }
    let chars = rest.chars().count() as i64;
    let words = rest.split_whitespace().count() as i64;
    let bytes = rest.len() as i64;
    let val = if low.starts_with("words ") { format!("{words} {}", plural_word(words, "word", "words")) } else { format!("{chars} {}", plural_word(chars, "char", "chars")) };
    Some(Answer {
        value: val.clone(),
        copy: if low.starts_with("words ") { words.to_string() } else { chars.to_string() },
        detail: format!("{words} {} · {bytes} bytes", plural_word(words, "word", "words")),
        kind: Kind::Text,
        more: vec![("Copy words", words.to_string()), ("Copy bytes", bytes.to_string())],
    })
}

// ---------------------------------------------------------------------------
// Stage 2d: CSS Units (root font size = 16px)
// ---------------------------------------------------------------------------

fn eval_css(low: &str) -> Option<Answer> {
    let (lhs, rhs) = split_conv(low)?;
    let (num, from) = split_num_unit(lhs)?;
    let to = rhs.trim();
    let px = match from {
        "px" => num,
        "rem" | "em" => num * 16.0,
        "pt" => num * (96.0 / 72.0),
        _ => return None,
    };
    let (out, unit) = match to {
        "rem" => (px / 16.0, "rem"),
        "em" => (px / 16.0, "em"),
        "px" => (px, "px"),
        "pt" => (px * (72.0 / 96.0), "pt"),
        _ => return None,
    };
    // Only claim CSS when at least one side is rem/em/pt/px with a CSS target.
    if from == to || !["rem", "em", "pt"].contains(&from) && !["rem", "em", "pt"].contains(&to) {
        return None;
    }
    let val = format!("{}{unit}", fmt_num(out, 4));
    Some(Answer { value: val.clone(), copy: val, detail: format!("{}{from} = {}{unit} (root 16px)", fmt_num(num, 4), fmt_num(out, 4)), kind: Kind::Css, more: vec![] })
}

// ---------------------------------------------------------------------------
// Stage 3a: Time Zones
// ---------------------------------------------------------------------------

/// Fixed standard/common UTC offsets in minutes for global cities and abbreviations.
fn zone_offset(name: &str) -> Option<(&'static str, i64)> {
    let z = name.trim();
    let (label, off_min) = match z {
        "utc" | "gmt" | "z" => ("UTC", 0),
        "ist" | "india" | "mumbai" | "delhi" | "new delhi" | "bangalore" | "bengaluru" | "kolkata" | "chennai" | "hyderabad" => ("IST", 330),
        "est" => ("EST", -300),
        "edt" => ("EDT", -240),
        "new york" | "nyc" | "boston" | "miami" | "atlanta" | "toronto" | "et" => ("New York", -300),
        "cst" => ("CST", -360),
        "cdt" => ("CDT", -300),
        "chicago" | "dallas" | "houston" | "mexico city" => ("Chicago", -360),
        "mst" => ("MST", -420),
        "mdt" => ("MDT", -360),
        "denver" | "phoenix" => ("Denver", -420),
        "pst" => ("PST", -480),
        "pdt" => ("PDT", -420),
        "los angeles" | "la" | "san francisco" | "sf" | "seattle" | "vancouver" | "pt" => ("Pacific", -480),
        "akst" | "anchorage" | "alaska" => ("Alaska", -540),
        "hst" | "honolulu" | "hawaii" => ("Hawaii", -600),
        "wet" => ("WET", 0),
        "west" => ("WEST", 60),
        "london" | "uk" | "dublin" | "lisbon" => ("London", 0),
        "bst" => ("BST", 60),
        "cet" | "paris" | "berlin" | "madrid" | "rome" | "amsterdam" | "warsaw" | "zurich" | "vienna" | "prague" | "stockholm" | "oslo" | "brussels" | "copenhagen" => ("CET", 60),
        "cest" => ("CEST", 120),
        "eet" | "athens" | "helsinki" | "cairo" | "johannesburg" | "sast" => ("EET", 120),
        "eest" | "istanbul" | "msk" | "moscow" | "riyadh" | "doha" | "nairobi" | "trt" => ("UTC+3", 180),
        "tel aviv" | "israel" => ("Israel", 120),
        "gst" | "dubai" | "abu dhabi" => ("Dubai", 240),
        "pkt" | "karachi" | "lahore" => ("PKT", 300),
        "ict" | "bangkok" | "hanoi" | "jakarta" | "wib" => ("ICT", 420),
        "sgt" | "singapore" | "hkt" | "hong kong" | "beijing" | "shanghai" | "china" | "taipei" | "manila" | "pht" | "awst" | "perth" | "kuala lumpur" => ("UTC+8", 480),
        "jst" | "tokyo" | "osaka" | "japan" | "kst" | "seoul" | "korea" => ("Tokyo/Seoul", 540),
        "acst" | "adelaide" => ("ACST", 570),
        "aest" | "sydney" | "melbourne" | "brisbane" => ("AEST", 600),
        "aedt" => ("AEDT", 660),
        "nzst" | "auckland" | "new zealand" => ("NZST", 720),
        "nzdt" => ("NZDT", 780),
        "brt" | "sao paulo" | "rio" | "buenos aires" | "art" => ("BRT", -180),
        _ => return None,
    };
    Some((label, off_min))
}

fn parse_time_of_day(s: &str) -> Option<i64> {
    let s = s.trim();
    let (body, pm) = if let Some(b) = s.strip_suffix("am") {
        (b.trim(), Some(false))
    } else if let Some(b) = s.strip_suffix("pm") {
        (b.trim(), Some(true))
    } else {
        (s, None)
    };
    let (h, m) = if let Some((hs, ms)) = body.split_once(':') {
        let h = hs.trim().parse::<i64>().ok()?;
        let m = ms.trim().parse::<i64>().ok()?;
        if !(0..=59).contains(&m) {
            return None;
        }
        (h, m)
    } else if pm.is_some() {
        (body.parse::<i64>().ok()?, 0)
    } else {
        return None;
    };
    let hour = match pm {
        Some(false) => {
            if !(1..=12).contains(&h) {
                return None;
            }
            if h == 12 {
                0
            } else {
                h
            }
        }
        Some(true) => {
            if !(1..=12).contains(&h) {
                return None;
            }
            if h == 12 {
                12
            } else {
                h + 12
            }
        }
        None => {
            if !(0..=23).contains(&h) {
                return None;
            }
            h
        }
    };
    Some(hour * 60 + m)
}

fn eval_timezone(low: &str, now_utc: i64, local_off_min: i64) -> Option<Answer> {
    // 1. "time in tokyo" / "current time in london" / "now in nyc"
    for p in ["current time in ", "time in ", "time at ", "now in "] {
        if let Some(city) = low.strip_prefix(p) {
            let (label, off) = zone_offset(city)?;
            let target_secs = now_utc + off * 60;
            let t = clock(target_secs.rem_euclid(DAY) / 60, false);
            let d = fmt_date_long(Date::of(target_secs));
            return Some(Answer {
                value: t.clone(),
                copy: t,
                detail: format!("{label} ({}) · {d}", fmt_offset(off)),
                kind: Kind::TimeZone,
                more: vec![("Copy date & time", format!("{d} {}", clock(target_secs.rem_euclid(DAY) / 60, false)))],
            });
        }
    }
    // 2. "9:30am EST to IST" or "5pm in london"
    let (lhs, rhs) = split_conv(low)?;
    let (to_label, to_off) = zone_offset(rhs)?;
    // Try explicit source zone on LHS: "<time> <src_zone>"
    let (mins, from_label, from_off) = if let Some(t) = parse_time_of_day(lhs) {
        (t, "Local", local_off_min)
    } else if let Some((time_part, zone_part)) = lhs.rsplit_once(' ') {
        let t = parse_time_of_day(time_part)?;
        let (fl, fo) = zone_offset(zone_part)?;
        (t, fl, fo)
    } else {
        return None;
    };
    let shifted = mins + (to_off - from_off);
    let day_diff = shifted.div_euclid(1440);
    let out_min = shifted.rem_euclid(1440);
    let out_time = clock(out_min, false);
    let day_note = match day_diff {
        0 => "",
        1 => " (next day)",
        -1 => " (previous day)",
        _ => "",
    };
    let val = format!("{out_time}{day_note}");
    let out_24 = clock(out_min, true);
    Some(Answer {
        value: val.clone(),
        copy: out_time,
        detail: format!("{} {from_label} → {to_label} ({})", clock(mins, false), fmt_offset(to_off)),
        kind: Kind::TimeZone,
        more: vec![("Copy 24h", out_24)],
    })
}

// ---------------------------------------------------------------------------
// Stage 3b: Dates & Natural Language
// ---------------------------------------------------------------------------

fn parse_month(s: &str) -> Option<u8> {
    Some(match s {
        "jan" | "january" => 1,
        "feb" | "february" => 2,
        "mar" | "march" => 3,
        "apr" | "april" => 4,
        "may" => 5,
        "jun" | "june" => 6,
        "jul" | "july" => 7,
        "aug" | "august" => 8,
        "sep" | "sept" | "september" => 9,
        "oct" | "october" => 10,
        "nov" | "november" => 11,
        "dec" | "december" => 12,
        _ => return None,
    })
}

fn parse_weekday(s: &str) -> Option<usize> {
    Some(match s {
        "mon" | "monday" => 0,
        "tue" | "tues" | "tuesday" => 1,
        "wed" | "wednesday" => 2,
        "thu" | "thur" | "thurs" | "thursday" => 3,
        "fri" | "friday" => 4,
        "sat" | "saturday" => 5,
        "sun" | "sunday" => 6,
        _ => return None,
    })
}

fn parse_holiday(s: &str, today: Date) -> Option<(u8, u8)> {
    let s = s.trim();
    Some(match s {
        "new year" | "new years" | "new year's" | "new year's day" | "new years day" | "nyd" => return Some((1, 1)),
        "new year's eve" | "new years eve" | "nye" => (12, 31),
        "christmas" | "christmas day" | "xmas" | "xmas day" => (12, 25),
        "christmas eve" | "xmas eve" => (12, 24),
        "halloween" => (10, 31),
        "valentine" | "valentines" | "valentine's" | "valentine's day" | "valentines day" => (2, 14),
        "st patrick" | "st patrick's" | "st patrick's day" | "st patricks day" => (3, 17),
        "april fools" | "april fool's" | "april fool's day" | "april fools day" => (4, 1),
        "independence day" | "4th of july" | "july 4th" => (7, 4),
        _ => {
            let _ = today;
            return None;
        }
    })
}

fn parse_date_expr(s: &str, today: Date) -> Option<Date> {
    let s = s.trim();
    match s {
        "today" | "now" => return Some(today),
        "tomorrow" => return Some(today.add(1)),
        "yesterday" => return Some(today.add(-1)),
        _ => {}
    }
    if let Some((m, d)) = parse_holiday(s, today) {
        let mut target = Date::new(today.y, m, d);
        if target < today {
            target = Date::new(today.y + 1, m, d);
        }
        return Some(target);
    }
    if let Some(d) = Date::parse(s) {
        return Some(d);
    }
    // "next friday" / "last monday" / "this wednesday"
    let parts: Vec<&str> = s.split_whitespace().collect();
    if parts.len() == 2 {
        if let Some(wd) = parse_weekday(parts[1]) {
            let cur = today.weekday() as i64;
            let want = wd as i64;
            return match parts[0] {
                "next" => {
                    let mut diff = (want - cur).rem_euclid(7);
                    if diff == 0 {
                        diff = 7;
                    }
                    Some(today.add(diff))
                }
                "last" => {
                    let mut diff = (cur - want).rem_euclid(7);
                    if diff == 0 {
                        diff = 7;
                    }
                    Some(today.add(-diff))
                }
                "this" => Some(today.add((want - cur).rem_euclid(7))),
                _ => None,
            };
        }
    }
    // "15 aug", "aug 15", "15 aug 2026", "aug 15 2026"
    let clean_day = |t: &str| t.trim_end_matches("st").trim_end_matches("nd").trim_end_matches("rd").trim_end_matches("th").trim_end_matches(',').parse::<u8>().ok();
    let (d, m, y) = match parts.as_slice() {
        [a, b] => {
            if let (Some(m), Some(d)) = (parse_month(a), clean_day(b)) {
                (d, m, today.y)
            } else if let (Some(d), Some(m)) = (clean_day(a), parse_month(b)) {
                (d, m, today.y)
            } else {
                return None;
            }
        }
        [a, b, c] => {
            let y = c.trim_matches(',').parse::<i32>().ok()?;
            if let (Some(m), Some(d)) = (parse_month(a), clean_day(b)) {
                (d, m, y)
            } else if let (Some(d), Some(m)) = (clean_day(a), parse_month(b)) {
                (d, m, y)
            } else {
                return None;
            }
        }
        _ => return None,
    };
    let candidate = Date::new(y, m, d);
    ((1..=12).contains(&m) && d >= 1 && d <= candidate.month_len()).then_some(candidate)
}

fn add_span(base: Date, n: i64, unit: &str) -> Option<Date> {
    match unit {
        "d" | "day" | "days" => Some(base.add(n)),
        "w" | "wk" | "wks" | "week" | "weeks" => Some(base.add(n.checked_mul(7)?)),
        "mo" | "month" | "months" => Some(base.add_months(i32::try_from(n).ok()?)),
        "y" | "yr" | "yrs" | "year" | "years" => Some(base.add_months(i32::try_from(n.checked_mul(12)?).ok()?.clamp(-200_000, 200_000))),
        _ => None,
    }
}

fn date_answer(d: Date, detail: String) -> Answer {
    let val = fmt_date_long(d);
    let iso = d.key();
    Answer { value: val.clone(), copy: val, detail, kind: Kind::Date, more: vec![("Copy ISO", iso)] }
}

fn eval_date(low: &str, today: Date) -> Option<Answer> {
    // 1. Named relative days & holidays: "tomorrow", "christmas", "new year", "next friday", etc.
    if matches!(low, "tomorrow" | "yesterday") || parse_holiday(low, today).is_some() || low.starts_with("next ") || low.starts_with("last ") || low.starts_with("this ") {
        if let Some(d) = parse_date_expr(low, today) {
            let diff = d.days() - today.days();
            let detail = match diff {
                0 => "Today".into(),
                1 => "1 day from today".into(),
                -1 => "1 day ago".into(),
                n if n > 0 => format!("{n} days from today"),
                n => format!("{} days ago", -n),
            };
            return Some(date_answer(d, detail));
        }
    }
    // 2. "<N> <unit> from now" / "<N> <unit> ago" / "in <N> <unit>"
    if let Some(rest) = low.strip_suffix(" from now") {
        let mut p = rest.split_whitespace();
        let n = p.next()?.parse::<i64>().ok()?;
        let u = p.next()?;
        if p.next().is_none() {
            let d = add_span(today, n, u)?;
            if n == 0 {
                return Some(Answer { value: "Today".into(), copy: "Today".into(), detail: fmt_date_long(d), kind: Kind::Date, more: vec![("Copy ISO", d.key())] });
            }
            return Some(date_answer(d, format!("{n} {u} from today")));
        }
    }
    if let Some(rest) = low.strip_suffix(" ago") {
        let mut p = rest.split_whitespace();
        let n = p.next()?.parse::<i64>().ok()?;
        let u = p.next()?;
        if p.next().is_none() {
            let d = add_span(today, -n, u)?;
            if n == 0 {
                return Some(Answer { value: "Today".into(), copy: "Today".into(), detail: fmt_date_long(d), kind: Kind::Date, more: vec![("Copy ISO", d.key())] });
            }
            return Some(date_answer(d, format!("{n} {u} ago")));
        }
    }
    if let Some(rest) = low.strip_prefix("in ") {
        let mut p = rest.split_whitespace();
        let n = p.next()?.parse::<i64>().ok()?;
        let u = p.next()?;
        if p.next().is_none() {
            let d = add_span(today, n, u)?;
            if n == 0 {
                return Some(Answer { value: "Today".into(), copy: "Today".into(), detail: fmt_date_long(d), kind: Kind::Date, more: vec![("Copy ISO", d.key())] });
            }
            return Some(date_answer(d, format!("{n} {u} from today")));
        }
    }
    // 3. Date differences: "days between 15 aug and 25 dec", "weeks between ...", "hours between ..."
    for (prefix, mode) in
        [("days between ", "days"), ("weeks between ", "weeks"), ("hours between ", "hours"), ("months between ", "months"), ("years between ", "years"), ("difference between ", "days")]
    {
        if let Some(rest) = low.strip_prefix(prefix) {
            let (a, b) = rest.split_once(" and ")?;
            let da = parse_date_expr(a, today)?;
            let db = parse_date_expr(b, today)?;
            return Some(diff_answer(da, db, mode));
        }
    }
    for (prefix, mode, from_today) in
        [("days until ", "days", true), ("weeks until ", "weeks", true), ("hours until ", "hours", true), ("days to ", "days", true), ("days since ", "days", false), ("weeks since ", "weeks", false)]
    {
        if let Some(rest) = low.strip_prefix(prefix) {
            let mut d = parse_date_expr(rest, today)?;
            let has_year = rest.split_whitespace().any(|t| t.len() == 4 && t.chars().all(|c| c.is_ascii_digit())) || rest.contains('-');
            if from_today && !has_year && d < today {
                d = Date::new(d.y + 1, d.m, d.d);
            }
            return Some(if from_today { diff_answer(today, d, mode) } else { diff_answer(d, today, mode) });
        }
    }
    // 4. Date arithmetic: "aug 15 - 10 days", "15 aug + 2 weeks", "today + 45 days"
    for op in [" + ", " - "] {
        if let Some((lhs, rhs)) = low.split_once(op) {
            let sign = if op.trim() == "+" { 1 } else { -1 };
            let base = parse_date_expr(lhs, today)?;
            let mut p = rhs.split_whitespace();
            let n = p.next()?.parse::<i64>().ok()?;
            let u = p.next()?;
            if p.next().is_none() {
                let d = add_span(base, sign * n, u)?;
                return Some(date_answer(d, format!("{} {} {n} {u}", fmt_date_long(base), op.trim())));
            }
        }
    }
    None
}

fn diff_answer(a: Date, b: Date, mode: &str) -> Answer {
    let days = (b.days() - a.days()).abs();
    let weeks = days as f64 / 7.0;
    let hours = days * 24;
    let val = if days == 0 && mode == "days" {
        "Today".into()
    } else {
        match mode {
            "weeks" => format!("{} weeks", fmt_num(weeks, 2)),
            "hours" => format!("{hours} {}", plural_word(hours, "hour", "hours")),
            "months" => format!("{} months", fmt_num(days as f64 / 30.4375, 2)),
            "years" => format!("{} years", fmt_num(days as f64 / 365.2425, 2)),
            _ => format!("{days} {}", plural_word(days, "day", "days")),
        }
    };
    let mut more = vec![];
    if mode != "days" {
        more.push(("Copy days", days.to_string()));
    }
    if mode != "weeks" {
        more.push(("Copy weeks", fmt_num(weeks, 2)));
    }
    if mode != "hours" {
        more.push(("Copy hours", hours.to_string()));
    }
    Answer { value: val.clone(), copy: val, detail: format!("{} → {}", fmt_date_long(a), fmt_date_long(b)), kind: Kind::Date, more }
}

// ---------------------------------------------------------------------------
// Stage 3c: Unit & Measurement Conversions
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, PartialEq, Eq)]
enum Dim {
    Length,
    Mass,
    Temp,
    Data,
    Speed,
    Volume,
    Time,
    Area,
}

fn parse_unit(u: &str) -> Option<(Dim, f64, &'static str)> {
    use Dim::*;
    let u = u.trim().trim_start_matches('°');
    Some(match u {
        // Length (base: meter)
        "mm" | "millimeter" | "millimeters" | "millimetre" | "millimetres" => (Length, 0.001, "mm"),
        "cm" | "centimeter" | "centimeters" | "centimetre" | "centimetres" => (Length, 0.01, "cm"),
        "m" | "meter" | "meters" | "metre" | "metres" => (Length, 1.0, "m"),
        "km" | "kilometer" | "kilometers" | "kilometre" | "kilometres" => (Length, 1000.0, "km"),
        "in" | "inch" | "inches" | "\"" => (Length, 0.0254, "in"),
        "ft" | "foot" | "feet" | "'" => (Length, 0.3048, "ft"),
        "yd" | "yard" | "yards" => (Length, 0.9144, "yd"),
        "mi" | "mile" | "miles" => (Length, 1609.344, "mi"),
        "nmi" => (Length, 1852.0, "nmi"),
        // Mass (base: gram)
        "mg" | "milligram" | "milligrams" => (Mass, 0.001, "mg"),
        "g" | "gram" | "grams" => (Mass, 1.0, "g"),
        "kg" | "kilogram" | "kilograms" => (Mass, 1000.0, "kg"),
        "t" | "tonne" | "tonnes" | "metric ton" => (Mass, 1_000_000.0, "t"),
        "oz" | "ounce" | "ounces" => (Mass, 28.349_523_125, "oz"),
        "lb" | "lbs" | "pound" | "pounds" => (Mass, 453.592_37, "lbs"),
        "st" | "stone" | "stones" => (Mass, 6350.293_18, "st"),
        // Temperature (handled specially)
        "c" | "celsius" => (Temp, 0.0, "°C"),
        "f" | "fahrenheit" => (Temp, 1.0, "°F"),
        "k" | "kelvin" => (Temp, 2.0, "K"),
        // Data (base: byte; SI decimal + IEC binary)
        "b" | "byte" | "bytes" => (Data, 1.0, "B"),
        "kb" | "kilobyte" | "kilobytes" => (Data, 1e3, "KB"),
        "mb" | "megabyte" | "megabytes" => (Data, 1e6, "MB"),
        "gb" | "gigabyte" | "gigabytes" => (Data, 1e9, "GB"),
        "tb" | "terabyte" | "terabytes" => (Data, 1e12, "TB"),
        "pb" | "petabyte" | "petabytes" => (Data, 1e15, "PB"),
        "kib" | "kibibyte" | "kibibytes" => (Data, 1024.0, "KiB"),
        "mib" | "mebibyte" | "mebibytes" => (Data, 1_048_576.0, "MiB"),
        "gib" | "gibibyte" | "gibibytes" => (Data, 1_073_741_824.0, "GiB"),
        "tib" | "tebibyte" | "tebibytes" => (Data, 1_099_511_627_776.0, "TiB"),
        "pib" | "pebibyte" | "pebibytes" => (Data, 1_125_899_906_842_624.0, "PiB"),
        "bit" | "bits" => (Data, 0.125, "bit"),
        "kbit" | "kb/s" => (Data, 125.0, "kbit"),
        "mbit" => (Data, 125_000.0, "Mbit"),
        "gbit" => (Data, 125_000_000.0, "Gbit"),
        // Speed (base: m/s)
        "m/s" | "mps" => (Speed, 1.0, "m/s"),
        "km/h" | "kmh" | "kph" | "kmph" => (Speed, 1.0 / 3.6, "km/h"),
        "mph" | "mi/h" => (Speed, 0.447_04, "mph"),
        "kn" | "kt" | "knot" | "knots" => (Speed, 0.514_444_444, "kn"),
        "ft/s" | "fps" => (Speed, 0.3048, "ft/s"),
        // Volume (base: liter)
        "ml" | "milliliter" | "milliliters" | "millilitre" | "millilitres" => (Volume, 0.001, "ml"),
        "cl" => (Volume, 0.01, "cl"),
        "dl" => (Volume, 0.1, "dl"),
        "l" | "liter" | "liters" | "litre" | "litres" => (Volume, 1.0, "L"),
        "m3" => (Volume, 1000.0, "m³"),
        "gal" | "gallon" | "gallons" => (Volume, 3.785_411_784, "gal"),
        "qt" | "quart" | "quarts" => (Volume, 0.946_352_946, "qt"),
        "pt" | "pint" | "pints" => (Volume, 0.473_176_473, "pt"),
        "cup" | "cups" => (Volume, 0.236_588_236_5, "cups"),
        "floz" | "fl oz" | "fluid ounce" | "fluid ounces" => (Volume, 0.029_573_529_6, "fl oz"),
        "tbsp" | "tablespoon" | "tablespoons" => (Volume, 0.014_786_764_8, "tbsp"),
        "tsp" | "teaspoon" | "teaspoons" => (Volume, 0.004_928_921_6, "tsp"),
        // Time duration (base: second)
        "ms" | "millisecond" | "milliseconds" => (Time, 0.001, "ms"),
        "s" | "sec" | "secs" | "second" | "seconds" => (Time, 1.0, "s"),
        "min" | "mins" | "minute" | "minutes" => (Time, 60.0, "min"),
        "h" | "hr" | "hrs" | "hour" | "hours" => (Time, 3600.0, "h"),
        "d" | "day" | "days" => (Time, 86_400.0, "d"),
        "wk" | "wks" | "week" | "weeks" => (Time, 604_800.0, "wk"),
        "yr" | "yrs" | "year" | "years" => (Time, 31_557_600.0, "yr"),
        // Area (base: m^2)
        "mm2" | "sqmm" => (Area, 1e-6, "mm²"),
        "cm2" | "sqcm" => (Area, 1e-4, "cm²"),
        "m2" | "sqm" => (Area, 1.0, "m²"),
        "km2" | "sqkm" => (Area, 1e6, "km²"),
        "in2" | "sqin" => (Area, 0.000_645_16, "in²"),
        "ft2" | "sqft" => (Area, 0.092_903_04, "ft²"),
        "yd2" | "sqyd" => (Area, 0.836_127_36, "yd²"),
        "mi2" | "sqmi" => (Area, 2_589_988.110_336, "mi²"),
        "acre" | "acres" => (Area, 4046.856_422_4, "acres"),
        "ha" | "hectare" | "hectares" => (Area, 10_000.0, "ha"),
        _ => return None,
    })
}

fn split_num_unit(s: &str) -> Option<(f64, &str)> {
    let s = s.trim();
    let end = s.char_indices().take_while(|(i, c)| c.is_ascii_digit() || *c == '.' || *c == ',' || (*i == 0 && (*c == '-' || *c == '+'))).last().map(|(i, c)| i + c.len_utf8())?;
    let num = s[..end].replace(',', "").parse::<f64>().ok()?;
    let unit = s[end..].trim();
    (!unit.is_empty()).then_some((num, unit))
}

/// Parse compound feet + inches like `6'2"`, `5' 11"`, `5ft 10in`, `6'2`.
fn parse_feet_inches(s: &str) -> Option<f64> {
    let (ft_s, rest) = if let Some((a, b)) = s.split_once('\'') {
        (a.trim(), b.trim())
    } else if let Some((a, b)) = s.split_once("ft") {
        let b = b.trim();
        if !b.contains("in") && !b.contains('"') {
            return None;
        }
        (a.trim(), b)
    } else {
        return None;
    };
    let ft = ft_s.parse::<f64>().ok()?;
    let rest = rest.trim_end_matches('"').trim_end_matches("inches").trim_end_matches("inch").trim_end_matches("in").trim();
    let inches = if rest.is_empty() { 0.0 } else { rest.parse::<f64>().ok()? };
    Some((ft * 12.0 + inches) * 0.0254)
}

fn convert_temp(v: f64, from: f64, to: f64) -> f64 {
    let c = match from as i32 {
        0 => v,
        1 => (v - 32.0) * 5.0 / 9.0,
        _ => v - 273.15,
    };
    match to as i32 {
        0 => c,
        1 => c * 9.0 / 5.0 + 32.0,
        _ => c + 273.15,
    }
}

fn eval_units(low: &str) -> Option<Answer> {
    let (lhs, rhs) = split_conv(low)?;
    let (to_dim, to_factor, to_label) = parse_unit(rhs)?;

    // Compound feet & inches: "6'2\" in cm"
    if to_dim == Dim::Length {
        if let Some(meters) = parse_feet_inches(lhs) {
            let out = meters / to_factor;
            let val = format!("{} {to_label}", fmt_num(out, 2));
            return Some(Answer { value: val.clone(), copy: val, detail: format!("{lhs} → {to_label}"), kind: Kind::Unit, more: vec![] });
        }
    }

    let (num, from_u) = split_num_unit(lhs)?;
    let (from_dim, from_factor, from_label) = parse_unit(from_u)?;
    if from_dim != to_dim {
        return None;
    }
    let out = if from_dim == Dim::Temp { convert_temp(num, from_factor, to_factor) } else { num * from_factor / to_factor };
    let val = if to_label.starts_with('°') { format!("{}{to_label}", fmt_num(out, 2)) } else { format!("{} {to_label}", fmt_num(out, 4)) };
    let num_s = fmt_num(num, 4);
    let from_s = if from_label.starts_with('°') { format!("{num_s}{from_label}") } else { format!("{num_s} {from_label}") };
    Some(Answer { value: val.clone(), copy: val, detail: format!("{from_s} = {}", fmt_num(out, 4)), kind: Kind::Unit, more: vec![] })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn today() -> Date {
        Date::new(2026, 12, 25) // Friday
    }

    #[test]
    fn dates_and_relative() {
        let d = today();
        let now_l = d.at(12 * 60);
        let e = |q| eval(q, d, now_l, now_l - 330 * 60, 330);
        assert_eq!(e("12 days from now").unwrap().value, "Wed, 6 Jan 2027");
        assert_eq!(e("12 days ago").unwrap().value, "Sun, 13 Dec 2026");
        assert_eq!(e("13 years from now").unwrap().value, "Sun, 25 Dec 2039");
        assert_eq!(e("next friday").unwrap().value, "Fri, 1 Jan 2027");
        assert_eq!(e("last monday").unwrap().value, "Mon, 21 Dec 2026");
        assert_eq!(e("aug 15 - 10 days").unwrap().value, "Wed, 5 Aug 2026");
        assert_eq!(e("days between 15 aug and 25 dec").unwrap().value, "132 days");
        assert_eq!(e("weeks between aug 15 and aug 29").unwrap().value, "2 weeks");
        assert_eq!(e("days until new year").unwrap().value, "7 days");
        assert_eq!(e("days until christmas").unwrap().value, "Today");
        assert_eq!(e("days until new year's eve").unwrap().value, "6 days");
        assert_eq!(e("christmas").unwrap().value, "Fri, 25 Dec 2026");
        assert_eq!(e("new year").unwrap().value, "Fri, 1 Jan 2027");
        assert_eq!(e("days until jan 1").unwrap().value, "7 days");
    }

    #[test]
    fn timezones_and_timestamps() {
        let d = today();
        let utc = d.at(12 * 60); // 12:00 UTC = 17:30 IST
        let e = |q| eval(q, d, utc + 330 * 60, utc, 330);
        assert_eq!(e("time in tokyo").unwrap().value, "9:00 PM");
        assert_eq!(e("5pm in london").unwrap().value, "11:30 AM");
        assert_eq!(e("9:30am EST to IST").unwrap().value, "8:00 PM");
        assert_eq!(e("now in unix").unwrap().value, utc.to_string());
        assert!(e("1735148940").unwrap().value.contains("2024"));
        assert_eq!(e("2026"), None, "bare year must not trigger calculator");
    }

    #[test]
    fn units_css_colors_and_text() {
        let d = today();
        let e = |q| eval(q, d, 0, 0, 0);
        assert_eq!(e("25 inches to cm").unwrap().value, "63.5 cm");
        assert_eq!(e("6'2\" in cm").unwrap().value, "187.96 cm");
        assert_eq!(e("180 lbs to kg").unwrap().value, "81.6466 kg");
        assert_eq!(e("72f to c").unwrap().value, "22.22°C");
        assert_eq!(e("100 c in kelvin").unwrap().value, "373.15 K");
        assert_eq!(e("512 mb in gb").unwrap().value, "0.512 GB");
        assert_eq!(e("1 tb to gib").unwrap().value, "931.3226 GiB");
        assert_eq!(e("60 mph to kmh").unwrap().value, "96.5606 km/h");
        assert_eq!(e("2 gallons in liters").unwrap().value, "7.5708 L");
        assert_eq!(e("16px to rem").unwrap().value, "1rem");
        assert_eq!(e("1.5rem in px").unwrap().value, "24px");
        assert_eq!(e("#ff5733 to rgb").unwrap().value, "rgb(255, 87, 51)");
        assert_eq!(e("rgb(255, 87, 51) to hsl").unwrap().value, "hsl(11, 100%, 60%)");
        assert_eq!(e("len hello world").unwrap().value, "11 characters");
        assert_eq!(e("2+3*4").unwrap().value, "14");
    }

    #[test]
    fn full_raycast_suite() {
        let d = today(); // Fri, 25 Dec 2026
        let utc = d.at(12 * 60); // 12:00 UTC = 17:30 IST
        let e = |q: &str| eval(q, d, utc + 330 * 60, utc, 330);

        // 1. Date and Time Calculations
        assert_eq!(e("12 days from now").unwrap().value, "Wed, 6 Jan 2027");
        assert_eq!(e("12 days ago").unwrap().value, "Sun, 13 Dec 2026");
        assert_eq!(e("3 weeks ago").unwrap().value, "Fri, 4 Dec 2026");
        assert_eq!(e("13 years from now").unwrap().value, "Sun, 25 Dec 2039");
        assert_eq!(e("in 45 days").unwrap().value, "Mon, 8 Feb 2027");
        assert_eq!(e("next friday").unwrap().value, "Fri, 1 Jan 2027");
        assert_eq!(e("last monday").unwrap().value, "Mon, 21 Dec 2026");
        assert_eq!(e("days until new year").unwrap().value, "7 days");
        assert_eq!(e("days between 15 aug and 25 dec").unwrap().value, "132 days");
        assert_eq!(e("aug 15 - 10 days").unwrap().value, "Wed, 5 Aug 2026");
        assert_eq!(e("5pm in london").unwrap().value, "11:30 AM");
        assert_eq!(e("9:30am EST to IST").unwrap().value, "8:00 PM");
        assert_eq!(e("time in tokyo").unwrap().value, "9:00 PM");
        assert!(e("1735148940").unwrap().value.contains("2024"));
        assert_eq!(e("now in unix").unwrap().value, utc.to_string());
        assert_eq!(e("today timestamp").unwrap().value, utc.to_string());

        // 2. Unit and Measurement Conversions
        assert_eq!(e("25 inches to cm").unwrap().value, "63.5 cm");
        assert_eq!(e("5km in miles").unwrap().value, "3.1069 mi");
        assert_eq!(e("6'2\" in cm").unwrap().value, "187.96 cm");
        assert_eq!(e("180 lbs to kg").unwrap().value, "81.6466 kg");
        assert_eq!(e("500g in oz").unwrap().value, "17.637 oz");
        assert_eq!(e("72f to c").unwrap().value, "22.22°C");
        assert_eq!(e("100 c in kelvin").unwrap().value, "373.15 K");
        assert_eq!(e("512 mb in gb").unwrap().value, "0.512 GB");
        assert_eq!(e("1 tb to gib").unwrap().value, "931.3226 GiB");
        assert_eq!(e("60 mph to kmh").unwrap().value, "96.5606 km/h");
        assert_eq!(e("2 gallons in liters").unwrap().value, "7.5708 L");

        // 3. Natural Language Math and Percentages
        assert_eq!(e("15% of 240").unwrap().value, "36");
        assert_eq!(e("200 + 18%").unwrap().value, "236");
        assert_eq!(e("200 - 25%").unwrap().value, "150");
        assert_eq!(e("50 is what percent of 200").unwrap().value, "25%");
        assert_eq!(e("sqrt(144) + 2^5").unwrap().value, "44");
        let sin45 = e("sin(45 deg)").unwrap().value.parse::<f64>().unwrap();
        assert!((sin45 - std::f64::consts::FRAC_1_SQRT_2).abs() < 1e-6);
        assert_eq!(e("log(100)").unwrap().value, "2");
        assert_eq!(e("(45 + 15) * 3 / 2").unwrap().value, "90");
        assert_eq!(e("255 in hex").unwrap().value, "0xff");
        assert_eq!(e("0xff to decimal").unwrap().value, "255");
        assert_eq!(e("42 in binary").unwrap().value, "0b101010");

        // 4. Developer and Utility Conversions
        assert_eq!(e("#ff5733 to rgb").unwrap().value, "rgb(255, 87, 51)");
        assert_eq!(e("rgb(255, 87, 51) to hsl").unwrap().value, "hsl(11, 100%, 60%)");
        assert_eq!(e("16px to rem").unwrap().value, "1rem");
        assert_eq!(e("2rem in px").unwrap().value, "32px");
        assert_eq!(e("base64 encode hello world").unwrap().value, "aGVsbG8gd29ybGQ=");
        assert_eq!(e("base64 decode aGVsbG8gd29ybGQ=").unwrap().value, "hello world");

        // 5. Edge Cases and False-Positive Tests
        assert_eq!(e("2026"), None);
        assert_eq!(e("  25   INCHES   TO   CM  ").unwrap().value, "63.5 cm");
        assert_eq!(e("100c in f").unwrap().value, "212°F");
        assert_eq!(e("0 days from now").unwrap().value, "Today");
        assert_eq!(e("100 / 0"), None);
        assert_eq!(e("settings"), None);
    }

    #[test]
    fn rejects_regular_searches() {
        let d = today();
        for q in ["notepad", "2026", "42", "steam", "youtube lofi", "rust-lang.org", "in"] {
            assert_eq!(eval(q, d, 0, 0, 0), None, "{q}");
        }
    }
}
