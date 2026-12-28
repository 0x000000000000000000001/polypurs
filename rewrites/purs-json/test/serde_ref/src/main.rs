use serde_json::Value;
use std::env;
use std::fs;
use std::io::{self, Read};
use std::path::Path;
use std::process;

fn main() {
    let args: Vec<String> = env::args().collect();
    if args.len() < 2 {
        eprintln!("usage: serde_ref <parse|parse-stdin|suite|bench> [args...]");
        process::exit(2);
    }
    match args[1].as_str() {
        "parse" => {
            let path = args.get(2).expect("missing path");
            let data = fs::read(path).expect("read failed");
            match serde_json::from_slice::<Value>(&data) {
                Ok(v) => {
                    let s = serde_json::to_string(&v).unwrap();
                    println!("{}", s);
                }
                Err(e) => {
                    eprintln!("ERR: {}", e);
                    process::exit(1);
                }
            }
        }
        "parse-stdin" => {
            let mut buf = Vec::new();
            io::stdin().read_to_end(&mut buf).expect("stdin read failed");
            match serde_json::from_slice::<Value>(&buf) {
                Ok(v) => {
                    let s = serde_json::to_string(&v).unwrap();
                    println!("{}", s);
                }
                Err(e) => {
                    eprintln!("ERR: {}", e);
                    process::exit(1);
                }
            }
        }
        "batch-stdin" => {
            // Read newline-delimited JSON payloads from stdin and output OK:<canon> or ERR per line
            let mut input = String::new();
            io::stdin().read_to_string(&mut input).expect("stdin read failed");
            for line in input.lines() {
                match serde_json::from_str::<Value>(line) {
                    Ok(v) => println!("OK:{}", serde_json::to_string(&v).unwrap()),
                    Err(_) => println!("ERR"),
                }
            }
        }
        "suite" => {
            let dir = args.get(2).map(String::as_str).unwrap_or("fixtures/JSONTestSuite/test_parsing");
            let mut entries: Vec<String> = fs::read_dir(dir)
                .expect("readdir failed")
                .filter_map(|e| e.ok())
                .map(|e| e.file_name().to_string_lossy().to_string())
                .filter(|n| n.ends_with(".json"))
                .collect();
            entries.sort();
            let (mut yp, mut yf, mut np, mut nf, mut ia, mut ir) = (0, 0, 0, 0, 0, 0);
            for name in &entries {
                let raw = fs::read(Path::new(dir).join(name)).expect("read failed");
                let ok = serde_json::from_slice::<Value>(&raw).is_ok();
                if name.starts_with("y_") {
                    if ok { yp += 1; } else { yf += 1; }
                } else if name.starts_with("n_") {
                    if !ok { np += 1; } else { nf += 1; }
                } else if ok {
                    ia += 1;
                } else {
                    ir += 1;
                }
            }
            println!(
                "serde_json total={} y_pass={}/{} n_pass={}/{} i_accept={} i_reject={}",
                entries.len(),
                yp,
                yp + yf,
                np,
                np + nf,
                ia,
                ir
            );
        }
        "bench" => {
            let path = args.get(2).expect("missing path");
            let iters: usize = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(5);
            let data = fs::read(path).expect("read failed");
            let mut acc: usize = 0;
            for _ in 0..iters {
                let v: Value = serde_json::from_slice(&data).expect("parse failed");
                let s = serde_json::to_string(&v).expect("stringify failed");
                acc = (acc + s.len()) % 65521;
            }
            println!("SERDE_BENCH_OK iters={} checksum={}", iters, acc);
        }
        other => {
            eprintln!("unknown subcommand: {}", other);
            process::exit(2);
        }
    }
}
