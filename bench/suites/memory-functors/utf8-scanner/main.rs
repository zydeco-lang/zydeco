fn main() {
    let mut args = std::env::args()
        .skip(1)
        .map(|s| s.parse::<usize>().unwrap_or_else(|_| std::process::exit(2)));
    let len = args.next().unwrap();
    let percent = args.next().unwrap();
    let fault = args.next().unwrap();
    // Validate the shared input contract, but decode the entire stream independently.
    let width = args.next().unwrap_or(8);
    if !(8..=800).contains(&width) || !width.is_multiple_of(8) {
        std::process::exit(2);
    }
    let mut input = Vec::with_capacity(len + 8);
    for i in 0..len.div_ceil(8) {
        let block = if 37 * i % 100 < percent { "éλ🙂" } else { "abcdefgh" };
        input.extend_from_slice(block.as_bytes());
    }
    input.truncate(len);
    if (1..=len).contains(&fault) {
        input[fault - 1] = 255;
    }
    let (s, error) = match std::str::from_utf8(&input) {
        | Ok(s) => (s, 0),
        | Err(e) => (std::str::from_utf8(&input[..e.valid_up_to()]).unwrap(), e.valid_up_to() + 1),
    };
    let digest = s.chars().fold(0u64, |h, c| (257 * h + c as u64) % 1_000_000_007);
    println!("{}\n{digest}\n{error}", s.chars().count());
}
