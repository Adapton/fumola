//! Report 87's reference sort (Matthew, 2026-12-09: "Wasm slowdown for ordinary Rust sort is another interesting
//! datapoint"): an ordinary Rust sort of n plain u64 values, the bench's sizes and value range (0 to 137n, as
//! fumola/collections/randomInput.fumola draws them; here from a xorshift, so the values differ but not their kind).
//! Built native and for wasm32-wasip1 (run by wasmtime), so it is timed both ways in one job.
//!   rust-sort-probe [reps] [n...]   (prints one line a size: median microseconds of slice::sort and sort_unstable)
use std::time::Instant;

fn input(n: usize) -> Vec<u64> {
    let mut x: u64 = 0x9E3779B97F4A7C15 ^ n as u64;
    (0..n)
        .map(|_| {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            x % (n as u64 * 137)
        })
        .collect()
}

fn med(mut xs: Vec<f64>) -> f64 {
    xs.sort_by(|a, b| a.partial_cmp(b).unwrap());
    xs[xs.len() / 2]
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let reps: usize = args.first().and_then(|s| s.parse().ok()).unwrap_or(201);
    let sizes: Vec<usize> = if args.len() > 1 { args[1..].iter().filter_map(|s| s.parse().ok()).collect() } else { vec![500, 1000, 10000] };
    let target = if cfg!(target_arch = "wasm32") { "wasm" } else { "native" };
    for n in sizes {
        let base = input(n);
        let (mut st, mut un) = (vec![], vec![]);
        let mut check = 0u64;
        for _ in 0..reps {
            let mut v = base.clone();
            let t = Instant::now();
            v.sort();
            st.push(t.elapsed().as_secs_f64() * 1e6);
            check ^= v[n / 2];
            let mut v = base.clone();
            let t = Instant::now();
            v.sort_unstable();
            un.push(t.elapsed().as_secs_f64() * 1e6);
            check ^= v[n / 3];
        }
        println!("rust_sort target={} n={} reps={} sort_us={:.2} sort_unstable_us={:.2} check={}", target, n, reps, med(st), med(un), check);
    }
}
