fn main() {
    let mut args = std::env::args().skip(1).map(|s| s.parse::<usize>().unwrap());
    let n = args.next().unwrap();
    let percent = args.next().unwrap();
    let rounds = args.next().unwrap();
    if n > 1_000_000 || percent > 100 {
        std::process::exit(2);
    }
    let links = n.saturating_sub(1) * percent / 100;
    // Propagate a component label to each newly joined singleton.
    let mut labels: Vec<usize> = (0..n).collect();
    for i in 0..links {
        labels[i + 1] = labels[i];
    }
    let mut hits = 0usize;
    let mut hash = 0u64;
    for _ in 0..rounds {
        for &label in &labels {
            let same = label == labels[0];
            hits += usize::from(same);
            hash = (hash * 257 + u64::from(same)) % 1_000_000_007;
        }
    }
    println!("{links}\n{hits}\n{hash}");
}
