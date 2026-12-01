use std::hint::black_box;

#[inline(never)]
fn step(mut x: i64) -> i64 {
    let mut acc = 0_i64;
    while x != 1 {
        if x % 2 == 0 {
            x /= 2;
        } else {
            x = x * 3 + 1;
        }
        acc += 1;
    }
    acc
}

fn main() {
    let n: i64 = std::env::args().nth(1).expect("missing N").parse().expect("invalid N");
    let mut total = 0_i64;
    for i in 1..=black_box(n) {
        total += step(i);
    }
    println!("{total}");
}
