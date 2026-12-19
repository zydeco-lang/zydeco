fn main() {
    let mut args = std::env::args().skip(1).map(|s| s.parse::<usize>().unwrap());
    let n = args.next().unwrap();
    let view = args.next().unwrap();
    let cap = args.next().unwrap();
    let (left, mut y, width) = if view == 0 { (-2.0, -1.5, 3.0) } else { (-1.25, -0.5, 1.0) };
    let step = width / n.max(1) as f64;
    let mut total = 0;
    let mut hash = 0u64;
    for _ in 0..n {
        let mut x = left;
        for _ in 0..n {
            let (mut a, mut b) = (0.0, 0.0);
            let mut k = 0;
            while k < cap && a * a + b * b <= 4.0 {
                (a, b) = (a * a - b * b + x, 2.0 * a * b + y);
                k += 1;
            }
            total += k;
            hash = (257 * hash + k as u64) % 1_000_000_007;
            x += step;
        }
        y += step;
    }
    println!("{}\n{total}\n{hash}", n * n);
}
