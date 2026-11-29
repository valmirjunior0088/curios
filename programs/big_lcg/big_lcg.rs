// big_lcg: iterate `x = (75 * x) mod 1099511627689` N times: lcg's loop, its modulus the largest prime below 2^40. Nearly every value is past Curios's i31 runtime integers, and every product fits a u64, so Curios and Rust compute identical values (see README). Input N from argv. One source, compiled twice: native (rustc -O) and wasm (wasm32-wasip2).
fn main() {
    let n: u64 = std::env::args().nth(1).unwrap().parse().unwrap();
    let mut x: u64 = 1;
    for _ in 0..n {
        x = (75 * x) % 1099511627689;
    }
    println!("{}", x);
}
