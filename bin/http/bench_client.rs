use std::io::{Read, Write};
use std::net::TcpStream;
use std::sync::atomic::{AtomicU64, AtomicU8, Ordering};
use std::sync::Arc;
use std::thread;
use std::time::{Duration, Instant};

const PHASE_WARMUP: u8 = 0;
const PHASE_MEASURE: u8 = 1;
const PHASE_STOP: u8 = 2;

const MAX_BUCKET_US: usize = 50_000; // 0..50ms at 1us resolution

fn parse_content_length(head: &[u8]) -> usize {
    let mut i = 0;
    while i < head.len() {
        let line_end = head[i..]
            .windows(2)
            .position(|w| w == b"\r\n")
            .map(|p| i + p)
            .unwrap_or(head.len());
        let line = &head[i..line_end];
        if line.len() > 15 && line[..15].eq_ignore_ascii_case(b"content-length:") {
            if let Ok(s) = std::str::from_utf8(&line[15..]) {
                if let Ok(n) = s.trim().parse::<usize>() {
                    return n;
                }
            }
        }
        i = line_end + 2;
    }
    0
}

fn find_crlfcrlf(buf: &[u8]) -> Option<usize> {
    if buf.len() < 4 {
        return None;
    }
    let mut i = 0;
    let limit = buf.len() - 3;
    while i < limit {
        if buf[i] == b'\r' && buf[i + 1] == b'\n' && buf[i + 2] == b'\r' && buf[i + 3] == b'\n' {
            return Some(i);
        }
        i += 1;
    }
    None
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    if args.len() < 7 {
        eprintln!(
            "Usage: {} <host:port> <path> <connections> <warmup_ms> <measure_ms> <expected_body> [pipeline]",
            args[0]
        );
        std::process::exit(2);
    }
    let addr = args[1].clone();
    let path = args[2].clone();
    let conns: usize = args[3].parse().expect("connections");
    let warmup_ms: u64 = args[4].parse().expect("warmup_ms");
    let measure_ms: u64 = args[5].parse().expect("measure_ms");
    let expected_body = args[6].as_bytes().to_vec();
    let pipeline: usize = args.get(7).and_then(|s| s.parse().ok()).unwrap_or(1).max(1);

    let single_req =
        format!("GET {path} HTTP/1.1\r\nHost: {addr}\r\nConnection: keep-alive\r\n\r\n");
    let mut batch = Vec::with_capacity(single_req.len() * pipeline);
    for _ in 0..pipeline {
        batch.extend_from_slice(single_req.as_bytes());
    }
    let req_bytes = Arc::new(batch);
    let expected = Arc::new(expected_body);
    let phase = Arc::new(AtomicU8::new(PHASE_WARMUP));
    let total_reqs = Arc::new(AtomicU64::new(0));
    let total_errs = Arc::new(AtomicU64::new(0));

    let mut handles = Vec::with_capacity(conns);
    for _ in 0..conns {
        let addr = addr.clone();
        let req_bytes = req_bytes.clone();
        let expected = expected.clone();
        let phase = phase.clone();
        let total_reqs = total_reqs.clone();
        let total_errs = total_errs.clone();

        handles.push(thread::spawn(move || {
            let mut hist = vec![0u64; MAX_BUCKET_US + 1];
            let mut overflow = 0u64;
            let mut local_reqs = 0u64;
            let mut local_errs = 0u64;

            let mut stream = match TcpStream::connect(&addr) {
                Ok(s) => s,
                Err(_) => {
                    total_errs.fetch_add(1, Ordering::Relaxed);
                    return (hist, overflow);
                }
            };
            let _ = stream.set_nodelay(true);
            let _ = stream.set_read_timeout(Some(Duration::from_secs(5)));
            let _ = stream.set_write_timeout(Some(Duration::from_secs(5)));

            let mut buf = Vec::with_capacity(16384);
            let mut tmp = [0u8; 16384];

            loop {
                let p = phase.load(Ordering::Relaxed);
                if p == PHASE_STOP {
                    break;
                }
                let t0 = Instant::now();
                if stream.write_all(&req_bytes).is_err() {
                    if p == PHASE_MEASURE {
                        local_errs += pipeline as u64;
                    }
                    match TcpStream::connect(&addr) {
                        Ok(s) => {
                            let _ = s.set_nodelay(true);
                            let _ = s.set_read_timeout(Some(Duration::from_secs(5)));
                            stream = s;
                            buf.clear();
                            continue;
                        }
                        Err(_) => break,
                    }
                }

                buf.clear();
                let mut parsed = 0usize;
                let mut offset = 0usize;
                let mut ok = true;

                while parsed < pipeline {
                    // Try to parse all complete responses currently in buf[offset..]
                    while parsed < pipeline {
                        let Some(rel_end) = find_crlfcrlf(&buf[offset..]) else {
                            break;
                        };
                        let head_end = offset + rel_end + 4;
                        let body_len = parse_content_length(&buf[offset..offset + rel_end]);
                        let need_total = head_end + body_len;
                        if buf.len() < need_total {
                            break;
                        }
                        let status_ok = buf[offset..].starts_with(b"HTTP/1.1 200 ");
                        let body_ok = &buf[head_end..need_total] == expected.as_slice();
                        if !status_ok || !body_ok {
                            ok = false;
                            break;
                        }
                        offset = need_total;
                        parsed += 1;
                    }
                    if !ok || parsed == pipeline {
                        break;
                    }
                    match stream.read(&mut tmp) {
                        Ok(0) => {
                            ok = false;
                            break;
                        }
                        Ok(n) => buf.extend_from_slice(&tmp[..n]),
                        Err(_) => {
                            ok = false;
                            break;
                        }
                    }
                }

                let elapsed_us = t0.elapsed().as_micros() as usize;
                let p_after = phase.load(Ordering::Relaxed);
                if p == PHASE_MEASURE && p_after == PHASE_MEASURE {
                    if ok {
                        local_reqs += pipeline as u64;
                        if elapsed_us <= MAX_BUCKET_US {
                            hist[elapsed_us] += 1;
                        } else {
                            overflow += 1;
                        }
                    } else {
                        local_errs += pipeline as u64;
                    }
                }
                if !ok {
                    match TcpStream::connect(&addr) {
                        Ok(s) => {
                            let _ = s.set_nodelay(true);
                            let _ = s.set_read_timeout(Some(Duration::from_secs(5)));
                            stream = s;
                            buf.clear();
                        }
                        Err(_) => break,
                    }
                }
            }

            total_reqs.fetch_add(local_reqs, Ordering::Relaxed);
            total_errs.fetch_add(local_errs, Ordering::Relaxed);
            (hist, overflow)
        }));
    }

    thread::sleep(Duration::from_millis(warmup_ms));
    let t_start = Instant::now();
    phase.store(PHASE_MEASURE, Ordering::SeqCst);
    thread::sleep(Duration::from_millis(measure_ms));
    phase.store(PHASE_STOP, Ordering::SeqCst);
    let elapsed_s = t_start.elapsed().as_secs_f64();

    let mut combined = vec![0u64; MAX_BUCKET_US + 1];
    let mut overflow_total = 0u64;
    for h in handles {
        if let Ok((hist, ov)) = h.join() {
            for (dst, src) in combined.iter_mut().zip(hist.iter()) {
                *dst += *src;
            }
            overflow_total += ov;
        }
    }

    let reqs = total_reqs.load(Ordering::Relaxed);
    let errs = total_errs.load(Ordering::Relaxed);
    let rps = (reqs as f64) / elapsed_s;

    let total_samples: u64 = combined.iter().sum::<u64>() + overflow_total;
    let percentile = |pct: f64| -> usize {
        if total_samples == 0 {
            return 0;
        }
        let target = ((total_samples as f64) * pct).ceil() as u64;
        let mut acc = 0u64;
        for (us, &c) in combined.iter().enumerate() {
            acc += c;
            if acc >= target {
                return us;
            }
        }
        MAX_BUCKET_US
    };

    let p50 = percentile(0.50);
    let p95 = percentile(0.95);
    let p99 = percentile(0.99);

    println!(
        "{{\"reqs\":{},\"errs\":{},\"elapsed_s\":{:.4},\"rps\":{:.1},\"p50_us\":{},\"p95_us\":{},\"p99_us\":{}}}",
        reqs, errs, elapsed_s, rps, p50, p95, p99
    );
}
