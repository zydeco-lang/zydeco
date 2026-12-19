fn main() {
    let mut args = std::env::args().skip(1).map(|s| s.parse::<usize>().unwrap());
    let n = args.next().unwrap();
    let states = args.next().unwrap();
    let skew = args.next().unwrap();
    let states = states.max(1);
    let table: Vec<_> =
        (0..states).map(|s| [s.checked_sub(1), (s + 1 < states).then_some(s + 1)]).collect();
    let mut state = 0usize;
    let mut digest = 0u64;
    let mut first = 0;
    for i in 0..n {
        let event = usize::from((i * 37) % 100 < skew);
        if let Some(next) = table[state][event] {
            state = next;
        } else if first == 0 {
            first = i + 1;
        }
        digest = (digest * 257 + state as u64) % 1_000_000_007;
    }
    println!("{state}\n{digest}\n{first}");
}
