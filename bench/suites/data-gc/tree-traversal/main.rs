use std::collections::VecDeque;

fn main() {
    let mut args = std::env::args().skip(1).map(|s| s.parse::<usize>().unwrap());
    let n = args.next().unwrap();
    let fanout = args.next().unwrap();
    let order = args.next().unwrap();
    let fanout = fanout.max(1);
    let mut queue = VecDeque::new();
    if n > 0 {
        queue.push_back(0usize);
    }
    let mut count = 0;
    let mut hash = queue.len() as u64;
    let mut peak = queue.len();
    while let Some(node) = queue.pop_front() {
        count += 1;
        hash = (257 * hash + node as u64) % 1_000_000_007;
        let start = node * fanout + 1;
        let children = start..(start + fanout).min(n);
        if order == 0 {
            queue.extend(children);
        } else {
            queue.extend(children.rev());
        }
        peak = peak.max(queue.len());
    }
    println!("{count}\n{hash}\n{peak}");
}
