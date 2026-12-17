use std::hint::black_box;

fn main() {
    let n: i64 = std::env::args().nth(1).expect("missing N").parse().expect("invalid N");
    let answer: i64 = (1..=black_box(n))
        .map(|x| x * 5 + 3)
        .filter(|x| x % 3 != 0)
        .flat_map(|x| [x, x + 11])
        .map(|x| (x * 7 + 19) % 2097152)
        .filter(|x| x % 5 != 0)
        .scan(0_i64, |run, x| {
            *run = (*run + x) % 1048576;
            Some(*run)
        })
        .flat_map(|x| [x, (x + 262143) % 1048576])
        .map(|x| (x * 40503 + 17) % 1048576)
        .filter(|y| y % 2 != 0)
        .sum();
    println!("{answer}");
}
