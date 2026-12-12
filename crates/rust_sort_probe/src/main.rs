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

/// (^ticket(1008), ^report(88)) the comparators of mergeSort.fumola's chunkedSortWith, in Rust, on elements made from
/// the same kind of values: RUST_SORT_KIND=nat|record|point|seq16|seq128 sorts by sort_by with that comparator
fn by_kind(kind: &str, base: &[u64]) -> f64 {
    fn dist2(p: (u64, u64)) -> u64 {
        let dx = if p.0 > 500 { p.0 - 500 } else { 500 - p.0 };
        let dy = if p.1 > 500 { p.1 - 500 } else { 500 - p.1 };
        dx * dx + dy * dy
    }
    fn seq(v: u64, prefix: usize) -> Vec<u64> {
        let mut s = vec![7; prefix];
        s.extend([v / 1_000_000_000, (v / 1_000_000) % 1000, (v / 1000) % 1000, v % 1000]);
        s
    }
    let t;
    match kind {
        "record" => {
            let mut v: Vec<(u64, u64, u64)> = base.iter().map(|&x| (x % 7, x % 101, x)).collect();
            t = Instant::now();
            v.sort_by(|a, b| a.cmp(b));
        }
        "point" => {
            let mut v: Vec<(u64, u64)> = base.iter().map(|&x| (x % 1000, (x / 1000) % 1000)).collect();
            t = Instant::now();
            v.sort_by(|a, b| dist2(*a).cmp(&dist2(*b)));
        }
        "seq16" | "seq128" => {
            let prefix = if kind == "seq16" { 12 } else { 124 };
            let mut v: Vec<Vec<u64>> = base.iter().map(|&x| seq(x, prefix)).collect();
            t = Instant::now();
            v.sort_by(|a, b| a.cmp(b));
        }
        _ => {
            let mut v = base.to_vec();
            t = Instant::now();
            v.sort_by(|a, b| a.cmp(b));
        }
    }
    t.elapsed().as_secs_f64() * 1e6
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if let Ok(kind) = std::env::var("RUST_SORT_KIND") {
        let reps: usize = args.first().and_then(|s| s.parse().ok()).unwrap_or(5);
        let target = if cfg!(target_arch = "wasm32") { "wasm" } else { "native" };
        for n in args[1..].iter().filter_map(|s| s.parse::<usize>().ok()) {
            let base = input(n);
            let us: Vec<f64> = (0..reps).map(|_| by_kind(&kind, &base)).collect();
            println!("rust_sort_by target={} kind={} n={} reps={} sort_us={:.2}", target, kind, n, reps, med(us));
        }
        return;
    }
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
