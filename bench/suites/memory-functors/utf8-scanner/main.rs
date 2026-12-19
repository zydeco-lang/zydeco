fn main() {
    let mut args = std::env::args().skip(1).map(|s| s.parse::<usize>().unwrap());
    let len = args.next().unwrap();
    let percent = args.next().unwrap();
    let fault = args.next().unwrap();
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
