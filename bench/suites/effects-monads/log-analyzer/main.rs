fn main() {
    let mut args = std::env::args().skip(1).map(|s| s.parse::<usize>().unwrap());
    let rows = args.next().unwrap();
    let width = args.next().unwrap();
    let every = args.next().unwrap();
    let (mut valid, mut sum, mut first_bad) = (0, 0, 0);
    for i in 1..=rows {
        let bad = every != 0 && i % every == 0;
        let left = 10 + i % 90;
        let right = 10 + (7 * i) % 90;
        let record = if bad && (i / every) % 2 == 0 {
            format!("{left:0width$}-{right:0width$}")
        } else if bad {
            format!("{left:0width$}:{}xx", "0".repeat(width.saturating_sub(2)))
        } else {
            format!("{left:0width$}:{right:0width$}")
        };
        let fields = record
            .split_once(':')
            .and_then(|(a, b)| Some((a.parse::<usize>().ok()?, b.parse::<usize>().ok()?)));
        if let Some((a, b)) = fields {
            valid += 1;
            sum += 100 * a + b;
        } else if first_bad == 0 {
            first_bad = i;
        }
    }
    println!("{valid}\n{sum}\n{first_bad}");
}
