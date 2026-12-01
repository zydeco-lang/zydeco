use std::hint::black_box;

#[inline(never)]
fn step(i: i64, state: i64) -> Result<(i64, i64), i64> {
    if i % 7 == 0 {
        return Err(i);
    }
    let next_s = (state * 31 + i) % 1_000_000_007;
    Ok((next_s % 997, next_s))
}

fn main() {
    let n: i64 = std::env::args().nth(1).expect("missing N").parse().expect("invalid N");
    let mut state = 1_i64;
    let mut acc = 0_i64;
    for i in 1..=black_box(n) {
        match step(i, state) {
            | Err(e) => {
                state = (state + e) % 1_000_000_007;
                acc += e;
            }
            | Ok((contrib, next_s)) => {
                state = next_s;
                acc += contrib;
            }
        }
    }
    println!("{}", acc + state);
}
