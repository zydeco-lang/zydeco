use std::hint::black_box;

fn main() {
    let n: i64 = std::env::args().nth(1).expect("missing N").parse().expect("invalid N");
    let answer: i64 = (1..=black_box(n))
        .map(|x| x * 3 + 1)
        .filter(|y| y % 2 != 0)
        .sum();
    println!("{answer}");
}
