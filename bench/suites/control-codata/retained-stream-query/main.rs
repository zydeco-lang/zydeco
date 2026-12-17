use std::hint::black_box;

enum Tree {
    Leaf,
    Node(i64, i64, Box<Tree>, Box<Tree>),
}

fn build_tree(lo: i64, hi: i64) -> Tree {
    if lo > hi {
        return Tree::Leaf;
    }
    let mid = (lo + hi) / 2;
    let val = (mid * 40503 + 7) % 1048576;
    let left = Box::new(build_tree(lo, mid - 1));
    let right = Box::new(build_tree(mid + 1, hi));
    Tree::Node(mid, val, left, right)
}

fn lookup_opt(mut t: &Tree, key: i64) -> Option<i64> {
    while let Tree::Node(k, v, l, r) = t {
        if key == *k {
            return Some(*v);
        } else if key < *k {
            t = l;
        } else {
            t = r;
        }
    }
    None
}

fn main() {
    let tree_sz: i64 = std::env::args()
        .nth(1)
        .expect("missing tree_sz")
        .parse()
        .expect("invalid tree_sz");
    let n: i64 = std::env::args().nth(2).expect("missing N").parse().expect("invalid N");
    let tree_sz = black_box(tree_sz);
    let tree = black_box(build_tree(0, tree_sz - 1));
    let ss: i64 = (1..=black_box(n))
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
        .map(|x| (x * 13 + 29) % 2097152)
        .filter(|x| x % 4 != 0)
        .scan(0_i64, |run, x| {
            *run = (*run * 3 + x + 7) % 1048576;
            Some(*run)
        })
        .flat_map(|x| [x, (x + 524287) % 1048576])
        .map(|x| (x * 11 + 5) % 1048576)
        .map(|x| (x * 40503 + 17) % 1048576)
        .filter(|y| y % 2 != 0)
        .sum();
    let mut qsum = 0_i64;
    for j in 0..64_i64 {
        let key = (ss + j * 40503) % tree_sz;
        if let Some(v) = lookup_opt(&tree, key) {
            qsum += v;
        }
    }
    println!("{}", ss + qsum);
}
