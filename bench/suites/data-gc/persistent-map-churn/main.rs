use std::rc::Rc;

#[derive(Clone)]
enum Tree {
    Leaf,
    Node(Rc<Node>),
}

struct Node {
    left: Tree,
    key: i64,
    val: i64,
    height: i64,
    right: Tree,
}

impl Tree {
    fn height(&self) -> i64 {
        match self {
            | Self::Leaf => 0,
            | Self::Node(n) => n.height,
        }
    }

    fn mk_node(left: Self, key: i64, val: i64, right: Self) -> Self {
        let height = 1 + left.height().max(right.height());
        Self::Node(Rc::new(Node { left, key, val, height, right }))
    }

    fn rot_right(self) -> Self {
        match self {
            | Self::Node(y) => match &y.left {
                | Self::Node(x) => Self::mk_node(
                    x.left.clone(),
                    x.key,
                    x.val,
                    Self::mk_node(x.right.clone(), y.key, y.val, y.right.clone()),
                ),
                | Self::Leaf => Self::Node(y),
            },
            | Self::Leaf => Self::Leaf,
        }
    }

    fn rot_left(self) -> Self {
        match self {
            | Self::Node(x) => match &x.right {
                | Self::Node(y) => Self::mk_node(
                    Self::mk_node(x.left.clone(), x.key, x.val, y.left.clone()),
                    y.key,
                    y.val,
                    y.right.clone(),
                ),
                | Self::Leaf => Self::Node(x),
            },
            | Self::Leaf => Self::Leaf,
        }
    }

    fn balance(left: Self, key: i64, val: i64, right: Self) -> Self {
        let diff = left.height() - right.height();
        if diff > 1 {
            if let Self::Node(ln) = &left
                && ln.left.height() < ln.right.height()
            {
                return Self::mk_node(left.rot_left(), key, val, right).rot_right();
            }
            Self::mk_node(left, key, val, right).rot_right()
        } else if diff < -1 {
            if let Self::Node(rn) = &right
                && rn.right.height() < rn.left.height()
            {
                return Self::mk_node(left, key, val, right.rot_right()).rot_left();
            }
            Self::mk_node(left, key, val, right).rot_left()
        } else {
            Self::mk_node(left, key, val, right)
        }
    }

    fn insert(&self, key: i64, val: i64) -> Self {
        match self {
            | Self::Leaf => Self::mk_node(Self::Leaf, key, val, Self::Leaf),
            | Self::Node(n) => {
                if key < n.key {
                    Self::balance(n.left.insert(key, val), n.key, n.val, n.right.clone())
                } else if key > n.key {
                    Self::balance(n.left.clone(), n.key, n.val, n.right.insert(key, val))
                } else {
                    Self::mk_node(n.left.clone(), key, val, n.right.clone())
                }
            }
        }
    }

    fn lookup_opt(&self, key: i64) -> Option<i64> {
        let mut cur = self;
        while let Self::Node(n) = cur {
            if key < n.key {
                cur = &n.left;
            } else if key > n.key {
                cur = &n.right;
            } else {
                return Some(n.val);
            }
        }
        None
    }
}

fn main() {
    let n: i64 = std::env::args().nth(1).expect("missing N").parse().expect("invalid N");
    let mut base = Tree::Leaf;
    for i in 1..=n {
        let key = (i * 40503 + 17) % 262144;
        base = base.insert(key, i);
    }
    let mut cur = base.clone();
    let mut acc = 0_i64;
    let churn_steps = n * 4;
    for j in 1..=churn_steps {
        let key = (j * 25165 + 7) % 262144;
        let delta = match cur.lookup_opt(key) {
            | None => 1,
            | Some(v) => v + 3,
        };
        acc += delta;
        if j % 16 == 0 {
            cur = cur.insert(key, j);
        }
    }
    if let Some(v) = base.lookup_opt(17) {
        acc += v;
    }
    println!("{acc}");
}
