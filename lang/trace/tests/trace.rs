//! Traces of small programs, read the way a client reads them.

use serde_json::Value;
use std::collections::{BTreeSet, HashMap};
use zydeco_session::CompilerSession;
use zydeco_stackir::passes::SpsSelection;
use zydeco_trace::Tracer;

/// The events of one compilation as their JSON.
struct Trace {
    programs: Vec<Value>,
    /// Each pass after the position of the program that it worked on.
    passes: Vec<(usize, Value)>,
    /// Each evaluation after the position of the program that ran.
    evaluations: Vec<(usize, Value)>,
}

impl Trace {
    /// Compile a program in an empty folder, next to other files.
    fn of(text: &str, others: &[(&str, &str)]) -> Self {
        let directory = tempfile::tempdir().unwrap();
        let folder = &directory.path().canonicalize().unwrap();
        let session = &mut CompilerSession::with_working_directory(folder);
        for (name, text) in others {
            session.set_overlay(folder.join(name), (*text).to_owned()).unwrap();
        }
        let main = folder.join("main.zy");
        session.set_overlay(&main, text.to_owned()).unwrap();
        let selection = &SpsSelection::default();
        let project = Default::default();
        let tracer = Tracer { session, project, selection, folder, run: true };
        let (mut programs, mut passes, mut evaluations) = (Vec::new(), Vec::new(), Vec::new());
        let traced = tracer.trace(&main, |event| {
            let mut event = serde_json::to_value(event)?;
            let made = match event["event"].as_str().unwrap() {
                | "start" => event["program"].take(),
                | "pass" => {
                    let made = event["result"].get_mut("program").map(Value::take);
                    passes.push((programs.len() - 1, event));
                    made.unwrap_or_default()
                }
                | "evaluation" => {
                    evaluations.push((programs.len() - 1, event));
                    Value::Null
                }
                | other => panic!("unknown event `{other}`"),
            };
            programs.extend((!made.is_null()).then_some(made));
            Ok(())
        });
        traced.unwrap();
        Self { programs, passes, evaluations }
    }

    /// Compile a program that has to reach the last language.
    fn complete(text: &str, others: &[(&str, &str)]) -> Self {
        let trace = Self::of(text, others);
        let end = &trace.passes.last().unwrap().1;
        assert_eq!(end["name"], "close", "{text}\n{end}");
        trace
    }

    /// The text of a range, which counts UTF-16 units.
    fn text(&self, program: usize, range: &Value) -> String {
        let units: Vec<u16> =
            self.programs[program]["text"].as_str().unwrap().encode_utf16().collect();
        let at = |end: usize| range[end].as_u64().unwrap() as usize;
        String::from_utf16(&units[at(0)..at(1)]).unwrap()
    }

    /// The text of a node on one line, without the numbers that tell variables apart.
    fn node(&self, program: usize, node: usize) -> String {
        let text = self.text(program, &self.programs[program]["nodes"][node]["range"]);
        let mut pieces = text.split('#');
        let first = pieces.next().unwrap().to_owned();
        let named = pieces.fold(first, |text, piece| {
            let rest = piece.trim_start_matches(|c: char| c.is_ascii_digit());
            match (text.strip_suffix('['), rest.strip_prefix(']')) {
                | (Some(text), Some(rest)) => format!("{text}{rest}"),
                | _ => text + rest,
            }
        });
        named.split_whitespace().collect::<Vec<_>>().join(" ")
    }

    /// The first node with this text.
    fn find(&self, program: usize, text: &str) -> usize {
        let nodes = self.programs[program]["nodes"].as_array().unwrap().len();
        (0..nodes).find(|node| self.node(program, *node) == text).unwrap_or_else(|| {
            panic!("no node `{text}` in\n{}", self.programs[program]["text"].as_str().unwrap())
        })
    }

    /// What a node was in every program before, back to the source.
    fn history(&self, mut program: usize, mut node: usize) -> Vec<String> {
        let mut history = vec![self.node(program, node)];
        while program > 0 {
            node = self.programs[program]["nodes"][node]["origin"].as_u64().unwrap() as usize;
            program -= 1;
            history.push(self.node(program, node));
        }
        history
    }

    /// The names in the text of a program and their numbers.
    fn names(&self, program: usize) -> impl Iterator<Item = (String, u64)> {
        self.programs[program]["names"].as_array().unwrap().iter().map(move |name| {
            // Printed names end with a number, and captured ones also with `#cap`.
            let text = self.text(program, &name["range"]);
            (text.split(['#', '[']).next().unwrap().to_owned(), name["symbol"].as_u64().unwrap())
        })
    }

    /// Every remark as its pass, its rule or obstacle, and the text of its node.
    fn remarks(&self) -> impl Iterator<Item = (String, String, String)> {
        self.passes.iter().flat_map(move |(input, pass)| {
            let words = |value: &Value| value.as_str().unwrap().to_owned();
            pass["remarks"].as_array().unwrap().iter().map(move |remark| {
                let reason = remark.get("applied").unwrap_or_else(|| &remark["missed"]);
                let node = self.node(*input, remark["node"].as_u64().unwrap() as usize);
                (words(&pass["name"]), words(reason), node)
            })
        })
    }
}

const COUNTDOWN: &str = r#"-- In UTF-16, 𝔸 counts twice.
param (/process) : @(import("lib/std/builtin.zy")) in
let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let int = numeric/int in
let fix loop (i : Int) : OS =
  ! int/eq OS i 0
    { ! process/exit i }
    { do next <- ! int/sub i 1; ! loop next }
in
! loop 3"#;

#[test]
fn every_node_leads_back_to_the_source() {
    let trace = Trace::complete(COUNTDOWN, &[]);
    let last = trace.programs.len() - 1;
    let history = |text| trace.history(last, trace.find(last, text));
    assert_eq!(
        history("jump loop ! arg(next) :: •"),
        [
            "jump loop ! arg(next) :: •",
            "loop ! arg(next) :: •",
            "loop ! arg(next) :: •",
            "loop ! arg(next) :: •",
            "! loop",
            "! loop",
        ]
    );
    // The library unfolds to something that its caller never wrote, but named.
    assert_eq!(
        history("<primitive:int/sub>(i, 1)"),
        [
            "<primitive:int/sub>(i, 1)",
            "<primitive:int/sub>(i, 1)",
            "<primitive:int/sub>(i, 1)",
            "‹int/sub›",
            "@(intrinsic(int/sub))",
            "int/sub",
        ]
    );
    // The program names a part of its parameter. The compiler takes it out in steps of its own.
    let nodes = trace.programs[1]["nodes"].as_array().unwrap();
    let part = |node: &usize| trace.node(1, *node).starts_with("let (_, __static_value__, _) =");
    let part = &nodes[(0..nodes.len()).find(part).unwrap()];
    assert!(part.get("origin").is_none() && part.get("place").is_none(), "{part}");
    // Nothing follows the loop, so this pass leaves the program alone.
    let contify = trace.passes.iter().find(|(_, pass)| pass["name"] == "contify").unwrap();
    assert_eq!(contify.1["result"], "unchanged");
}

#[test]
fn checked_nodes_know_their_type_and_protocol() {
    let trace = Trace::complete(COUNTDOWN, &[]);
    let known = |program: usize, text: &str| {
        let node = &trace.programs[program]["nodes"][trace.find(program, text)];
        ["type", "protocol"].map(|fact| node[fact].as_str().unwrap_or("unknown").to_owned())
    };
    let ty = "Thk (Int -> Int -> Ret Int)";
    assert_eq!(known(0, "int/sub"), [ty, "unknown"]);
    assert_eq!(known(1, "@(intrinsic(int/sub))"), [ty, "Thk(Int :: Int :: cont(Int))"]);
    assert_eq!([known(0, "next"), known(1, "next")], [["Int", "unknown"], ["Int", "Int"]]);
    let nodes = |program: usize| trace.programs[program]["nodes"].as_array().unwrap();
    let recursion = |node: &usize| trace.node(1, *node).starts_with("fix loop");
    let recursion = &nodes(1)[(0..nodes(1).len()).find(recursion).unwrap()];
    assert_eq!([&recursion["type"], &recursion["protocol"]], ["Int -> SystemOS", "Int :: a0"]);
    // Later nodes lead back to these.
    let checked = |node: &&Value| node.get("type").or(node.get("protocol")).is_some();
    assert_eq!((2..trace.programs.len()).flat_map(nodes).filter(checked).count(), 0);
}

#[test]
fn a_type_belongs_to_what_is_written() {
    let monadic = r#"let (/Monad; /Algebra) = @(import("lib/std/effect/monad.zy")) in
@[monadic] begin ret 1 end"#;
    let pick = "({ fn .pick n => ret n } : Thk (codata | .pick : Int -> Ret Int end))";
    let strict = "@[cbv] begin let VType = @(intrinsic(vtype)) that \
        let Int : VType = @(intrinsic(int)) that let x = (1 : Int) that x end";
    let list = "def List : VType = data | +Nil : Unit | +Cons : List end that \
        param (x : List) that ret x";
    for (program, text, expected) in [
        // The function around a body gets the place of the body.
        ("let ! f (x : Int) = do y <- ret x; ret y in ! f 1", "do y <- ret x; ret y", "Ret Int"),
        ("let ! f (x : Int) = (ret x) in ! f 1", "(ret x)", "unknown"),
        (
            "let val f (x : Int) : Thk (Ret Int) = { ret x } in ! (f 1)",
            "{ ret x }",
            "Thk (Ret Int)",
        ),
        // Nobody wrote the thunk around this one.
        ("let ! f = (ret 1) in ! f", "(ret 1)", "unknown"),
        // An arrow also has a pattern, and a thunk has types that nobody wrote.
        (pick, "Int -> Ret Int", "CType"),
        ("{ ! 1 }", "{ ! 1 }", "unknown"),
        // A hole keeps the place until this is translated. Others are what the author wrote.
        (strict, "(1 : Int)", "Ret Int"),
        ("let x : _ = 1 in ret x", "_", "unknown"),
        // These come after their own parts. A file has its built-in names around everything.
        ("{ def one = 1 in ret one }", "def one = 1 in ret one", "Ret Int"),
        ("begin param (x : Int) that ret x end", "param (x : Int) that ret x", "Int -> Ret Int"),
        (&format!("begin {list} end"), list, "List -> Ret List"),
        (
            "ret ((val (x : Int) () => x) 1 ())",
            "val (x : Int) () => x",
            "val pi (_ : Int) . val pi (_ : Unit) . Int",
        ),
        (
            "let _ = pack (= A as Int) (= B as Int) where () end in ret ()",
            "pack (= A as Int) (= B as Int) where () end",
            "exists (= A as Int : VType) . exists (= B as Int : VType) . Unit",
        ),
        (pick, "fn .pick n => ret n", "codata | .pick : Int -> Ret Int end"),
        (monadic, "@[monadic] begin ret 1 end", "forall (M : VType -> CType) . Thk ("),
    ] {
        let trace = Trace::of(program, &[]);
        let node = &trace.programs[0]["nodes"][trace.find(0, text)];
        let words = node["type"].as_str().unwrap_or("unknown").split_whitespace();
        let ty = words.collect::<Vec<_>>().join(" ");
        assert!(ty.starts_with(expected), "`{text}` : {ty}");
    }
}

#[test]
fn core_variables_are_those_of_the_source() {
    let main = r#"param (/process) : @(import("lib/std/builtin.zy")) in
begin
  def Nat : VType =
    data
    | +Z : Unit
    | +S : Nat
    end
  that
  def fix add (x : Nat) (y : Nat) : Ret Nat =
    match x
    | +Z() => ret y
    | +S(rest) => ! add rest +S(y)
    end
  that
  do sum <- ! add +S(+Z()) +Z();
  match sum
  | +Z() => ! process/exit 1
  | +S(_) => ! process/exit 0
  end
end"#;
    let clause = r#"
let Pick = codata | .pick : Int -> Int -> Ret Int end in
! ({ comatch | .pick left right => ret right end } : Thk Pick) .pick 1 2"#;
    let closure = "let same = { fn (x : Int) => ret x } in { ! same 1 }";
    let closures = "let val make (n : Int) : Thk (Ret Int) = { ret n } in
let one = make 1 in let two = make 2 in { do a <- ! one; do b <- ! two; ret (a, b) }";
    let block = r#"let (/Monad; /Algebra) = @(import("lib/std/effect/monad.zy")) in
let plain : Thk (Monad Ret) = {
  comatch | .return A x => ret x | .bind A B m k => do y <- ! m; ! k y end
} in
(@[monadic] begin do inside <- ret 1; ret (inside, inside) end) Ret plain"#;
    // The checker makes variables of its own for what it shares, for parts of a package, for the
    // arguments of a clause, and for all of a monadic block.
    for (program, variable, names) in [
        (main, "x", &["x"][..]),
        (main, "y", &["y"]),
        (main, "rest", &["rest"]),
        (main, "sum", &["sum"]),
        (main, "process", &["__static_value__"]),
        (main, "add", &["__static_value__", "add"]),
        (clause, "right", &["$copattern_argument"]),
        (closure, "same", &["__thunk__"]),
        (closures, "one", &["__thunk__"]),
        (closures, "two", &["__thunk__"]),
        (block, "inside", &["inside"]),
    ] {
        let trace = Trace::of(program, &[]);
        let written: HashMap<_, _> = trace.names(0).collect();
        let printed = trace.names(1).filter(|(_, symbol)| *symbol == written[variable]);
        let printed: BTreeSet<_> = printed.map(|(name, _)| name).collect();
        assert_eq!(printed, names.iter().map(|name| name.to_string()).collect(), "`{variable}`");
    }
}

#[test]
fn a_built_in_name_is_a_variable_of_its_own() {
    let trace = Trace::complete("fix (loop : Thk (Ret (Thk (Ret Int)))) => ret { ret 0 }", &[]);
    let names: BTreeSet<_> = trace.names(0).collect();
    let symbols: BTreeSet<_> = names.iter().map(|(_, symbol)| symbol).collect();
    assert_eq!((names.len(), symbols.len()), (4, 4), "{names:?}");
    // This annotation is the place of every name that it brings in.
    let prelude = r#"param (/process; builtin) : @(import("lib/std/builtin.zy")) in
let closed = @(import("lib/std/prelude.zy")) in
let prelude = (closed, pack (= OS as OS) where () end) in
@[prelude(from(prelude))] let stop : Thk (Int -> OS) = process/exit in ! stop 0"#;
    // Here, nothing brings in `OS`, but every program knows it.
    let host = r#"param (/process) : @(import("lib/std/builtin.zy")) in
let stop : Thk OS = { ! process/exit 1 } in ! stop"#;
    for main in [prelude, host] {
        let names: HashMap<_, _> = Trace::complete(main, &[]).names(0).collect();
        let symbols = ["Thk", "OS", "process", "stop"].map(|name| names[name]);
        assert_eq!(BTreeSet::from(symbols).len(), symbols.len(), "{names:?}");
    }
}

#[test]
fn a_variable_keeps_its_number_through_every_renaming() {
    // Normalization copies the last closure, and closure conversion captures `i` and `then`.
    let main = r#"param (/process) : @(import("lib/std/builtin.zy")) in
let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let int = numeric/int in
let fix loop (i : Int) (then : Thk (Int -> OS)) : OS =
  ! int/eq OS i 0
    { ! then i }
    { do next <- ! int/sub i 1;
      ! loop next { fn result => do sum <- ! int/add i result; ! then sum } }
in
! loop 3 process/exit"#;
    let trace = Trace::complete(main, &[]);
    let written: HashMap<_, _> = trace.names(0).collect();
    for program in 1..trace.programs.len() {
        for variable in ["loop", "i", "then", "next", "result"] {
            let called = trace.names(program).filter(|(name, _)| name == variable);
            let symbols: BTreeSet<_> = called.map(|(_, symbol)| symbol).collect();
            assert_eq!(symbols, [written[variable]].into(), "`{variable}` in program {program}");
        }
    }
    // Nothing wrote the pattern that takes the captured variable, but the variable has one.
    let last = trace.programs.len() - 1;
    let captured = trace.history(last, trace.find(last, "icap"));
    assert_eq!(captured, ["icap", "i", "i", "i", "i", "i : Int"]);
}

#[test]
fn a_read_has_a_variable_of_its_own() {
    // The compiler makes these variables, one for each read. A later pass may copy a read, but it
    // does not make another variable of it.
    let read = r#"param (/OS; /memory_ops; /process) : @(import("lib/std/builtin.zy")) in
let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let (/memory; /scalar) = memory_ops in
let int = numeric/int in
let read = scalar/int/load_le in
! memory/allocate OS 8 8 process/exit { fn base =>
  ! read OS base { fn one => ! read OS base { fn two => do sum <- ! int/add one two; ! process/exit sum } } }"#;
    let read = Trace::complete(read, &[]);
    let names = (0..read.programs.len()).flat_map(|program| read.names(program));
    let symbols = names.filter_map(|(name, symbol)| (name == "__memory_read__").then_some(symbol));
    assert_eq!(symbols.collect::<BTreeSet<_>>().len(), 2);
    let again = read.passes.iter().rfind(|(_, pass)| pass["name"] == "normalize").unwrap();
    assert_eq!(again.1["result"], "unchanged");
    // Only the second normalization finds this function small enough to copy.
    let steps = (0..22).map(|at| format!("do x{} <- ret x{at}; ", at + 1)).collect::<String>();
    let copied = format!(
        r#"param (/OS; /memory_ops; /process) : @(import("lib/std/builtin.zy")) in
let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let (/memory; /scalar) = memory_ops in
let int = numeric/int in
let read = scalar/int/load_le in
! memory/allocate OS 8 8 process/exit {{ fn base =>
  let fix loop (n : Int) : OS =
    let ! get (x0 : Int) (then : Thk (Int -> OS)) : OS =
      {steps}! read OS base {{ fn v => do sum <- ! int/add v x22; ! then sum }}
    in
    ! get n {{ fn a => ! get a {{ fn b => ! loop b }} }}
  in
  ! loop 0 }}"#
    );
    let copied = Trace::complete(&copied, &[]);
    let reads = |program: usize| {
        let names = copied.names(program).filter(|(name, _)| name == "__memory_read__");
        names.map(|(_, symbol)| symbol).collect::<Vec<_>>()
    };
    // The read is unfolded in the first normalization, which makes the fourth program.
    let (unfolded, last) = (reads(3), reads(copied.programs.len() - 1));
    assert!(last.len() > unfolded.len());
    let symbols = unfolded.into_iter().chain(last).collect::<BTreeSet<_>>();
    assert_eq!(symbols.len(), 1);
}

fn with_numbers(body: &str) -> String {
    format!(
        r#"param (/process) : @(import("lib/std/builtin.zy")) in
let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let int = numeric/int in
{body}"#
    )
}

/// Takes its arguments in two steps.
const CURRIED: &str = r#"
let fix sum (n : Int) : Ret (Thk (Int -> Ret Int)) =
  ret { fn total => ! int/eq (Ret Int) n 0
    { ret total }
    { do less <- ! int/sub n 1; do more <- ! int/add total n; do rest <- ! sum less; ! rest more } }
in
do rest <- ! sum 10; do total <- ! rest 0; ! process/exit total"#;

/// Does the same without a loop, and is too large to unfold at its calls.
const CURRIED_FUNCTION: &str = r#"
let ! mix (a : Int) : Ret (Thk (Int -> Ret Int)) =
  ret { fn b =>
    do c <- ! int/add a b; do d <- ! int/mul c a; do e <- ! int/sub d b; do f <- ! int/mul e c;
    do g <- ! int/add f d; do h <- ! int/sub g e; do i <- ! int/mul h f; ! int/sub i g }
in
do one <- ! mix 1; do a <- ! one 2; do two <- ! mix a; do b <- ! two 3; ! process/exit b"#;

/// Adds up a stream that skips some of its numbers.
const STREAM: &str = r#"
begin
  def Stream : CType = codata | .next : Ret Step end that
  def Step : VType = data | +Done : Unit | +Yield : Int * Thk Stream end that
  def fix odd (at : Int) (last : Int) : Stream =
    comatch
    | .next =>
      ! int/gt (Ret Step) at last
        { ret +Done() }
        { do next <- ! int/add at 1; do half <- ! int/mod at 2;
          ! int/eq (Ret Step) half 0
            { ! odd next last .next }
            { ret +Yield(at, { ! odd next last }) } }
    end
  in
  def fix sum (stream : Thk Stream) (total : Int) : Ret Int =
    do step <- ! stream .next;
    match step
    | +Done() => ret total
    | +Yield(value, rest) => do more <- ! int/add total value; ! sum rest more
    end
  in
  let stream : Thk Stream = { ! odd 1 10 } in
  do total <- ! sum stream 0;
  ! process/exit total
end"#;

#[test]
fn a_name_says_where_it_is_bound() {
    let binds = |trace: &Trace, program: usize, variable: &str| {
        let names = trace.programs[program]["names"].as_array().unwrap().iter();
        let called = names.zip(trace.names(program)).filter(|(_, (name, _))| name == variable);
        called.map(|(name, _)| name.get("binds").is_some()).collect::<Vec<_>>()
    };
    let trace = Trace::complete(COUNTDOWN, &[]);
    for program in 0..trace.programs.len() {
        for variable in ["loop", "i", "next"] {
            let [first, rest @ ..] = &binds(&trace, program, variable)[..] else { panic!() };
            assert!(*first && !rest.is_empty() && !rest.contains(&true), "{variable} in {program}");
        }
    }
    // The checker takes a tuple apart in steps of its own, but for variables of the author.
    let parts =
        "do t <- ret (0, 1, 2, 3, 4, 5, 6, 7); let (a, _, _, _, _, _, _, b) = t in ret (a, b)";
    let trace = Trace::complete(parts, &[]);
    let written: HashMap<_, _> = trace.names(0).collect();
    let bound = trace.programs[1]["names"].as_array().unwrap().iter();
    let bound: Vec<_> = bound.filter(|name| name.get("binds").is_some()).collect();
    for variable in ["t", "a", "b"] {
        assert!(bound.iter().any(|name| name["symbol"] == written[variable]), "{variable}");
    }
    // The text only names the pattern that takes the standard library apart.
    let main = r#"param (/stdio; /process) : @(import("lib/std/builtin.zy")) in
! stdio/write_line "done" { ! process/exit 0 }"#;
    let trace = Trace::complete(main, &[]);
    assert_eq!(binds(&trace, 2, "__proj__"), [false], "{}", trace.programs[2]["text"]);
}

#[test]
fn a_procedure_that_a_pass_makes_from_another_keeps_its_number() {
    for (body, original, made) in [
        (CURRIED_FUNCTION, "mix", "__static_value___worker"),
        (CURRIED, "sum", "sum_worker"),
        (STREAM, "sum", "sum_spec"),
        (STREAM, "odd", "pull"),
    ] {
        let trace = Trace::complete(&with_numbers(body), &[]);
        let written: HashMap<_, _> = trace.names(0).collect();
        let mut names = (1..trace.programs.len()).flat_map(|program| trace.names(program));
        let (_, symbol) = names.find(|(name, _)| name == made).unwrap();
        assert_eq!(symbol, written[original], "`{made}`");
    }
}

/// One remark: the pass, the rule or obstacle, and how the text of its node starts.
type Said = (&'static str, &'static str, &'static str);

/// Small programs, and what passes say about them.
const EXPLAINED: &[(&str, &[Said])] = &[
    (
        r#"
do zero <- ! { fn (x : Int) => ret x } 0;
do pair <- ret ({ ! process/exit zero }, { ! process/exit 1 });
let (stop, _) = pair in
! int/eq OS zero 0 stop { ! process/exit 2 }"#,
        &[
            ("normalize", "known-thunk-forced", "{ • -> let arg(x) :: • = • in • @ x } ! arg(0)"),
            ("normalize", "argument-popped", "let arg(x) :: • = • in • @ x"),
            ("normalize", "return-forwarded", "• @ x"),
            ("normalize", "unused-value", "{ • -> __static_value__ ! arg(1) :: • }"),
            ("normalize", "builtin-expanded", "‹int/eq› ! arg(zero) :: arg(0)"),
            ("normalize", "branch-selected", "‹int/eq›"),
            ("normalize", "external-called", "__static_value__ ! arg(zero) :: •"),
            ("normalize", "unused-binding", "let (_, __static_value__, _) ="),
        ],
    ),
    (
        r#"
let stop = { fn (code : Int) => ! process/exit code } in
let fix sum (n : Int) (total : Int) : Ret Int =
  ! int/eq (Ret Int) n 0
    { ret total }
    { do less <- ! int/sub n 1; do more <- ! int/add total n;
      do result <- ! sum less more; ret result }
in
do result <- ! sum 10 0;
! int/eq OS result 55 { ! stop 0 } { ! stop 1 }"#,
        &[
            ("normalize", "forwarding-continuation", "(kont result -> • @ result)"),
            ("normalize", "closure-moved", "__static_value__ ! arg(10) :: arg(0)"),
            ("normalize", "captures-host-or-string", "__static_value__ ! arg(1) :: •"),
            ("localize", "localized", "fix sum ! arg(10) :: arg(0)"),
            ("contify", "continuation-moved", "sum ! arg(10) :: arg(0)"),
            ("normalize", "procedure-moved", "join ! arg(total) :: •"),
            ("normalize", "name-replaced", "result"),
            ("normalize", "uncalled-procedure", "letproc rec sum • ="),
        ],
    ),
    (
        r#"
let fix down (n : Int) : Ret Int =
  ! int/eq (Ret Int) n 0 { ret n } { do less <- ! int/sub n 1; ! down less }
in
let fix start (n : Int) : Ret Int =
  ! int/eq (Ret Int) n 5 { ! down n } { do less <- ! int/sub n 1; do n <- ! start less; ! down n }
in
do a <- ! down 1; do b <- ! down a; do c <- ! down b; do d <- ! start c; ! process/exit d"#,
        &[
            ("specialize", "loop-unwrapped", "letproc __static_value__ • = letproc rec down"),
            ("contify", "several-calls", "letproc rec down • ="),
            ("contify", "not-tail-recursive", "letproc rec start • ="),
        ],
    ),
    (
        r#"
let fix down (n : Int) : Ret Int =
  ! int/eq (Ret Int) n 0 { ret n } { do less <- ! int/sub n 1; ! down less }
in
let fix start (n : Int) : Ret Int =
  ! int/eq (Ret Int) n 5 { ! down n } { do less <- ! int/sub n 1; ! start less }
in
do n <- ! start 9; ! process/exit n"#,
        &[("contify", "no-continuation", "down ! arg(n) :: •")],
    ),
    (CURRIED, &[("localize", "uncurried", "fix sum ! arg(10) ::")]),
    (
        CURRIED_FUNCTION,
        &[
            ("normalize", "too-large", "__static_value__ ! arg(1) ::"),
            ("localize", "uncurried", "let __static_value__ = { • -> let arg(a)"),
        ],
    ),
    (
        r#"
let fix loop (i : Int) (then : Thk OS) : OS =
  ! int/eq OS i 0 then { do next <- ! int/sub i 1; ! loop next { ! then } }
in
! loop 3 { ! process/exit 0 }"#,
        &[("normalize", "forwarding-closure", "{ • -> then ! • }")],
    ),
    (
        r#"
let Counter = codata | .up : Int -> Ret Int | .down : Int -> Ret Int end in
let counter : Thk Counter = {
  comatch
  | .up n =>
    do a <- ! int/add n 1; do b <- ! int/mul a n; do c <- ! int/sub b a; do d <- ! int/add c n;
    do e <- ! int/mul d c; do f <- ! int/sub e n; ! int/add f a
  | .down n => ! int/sub n 1
  end
} in
do a <- ! counter .up 5; do b <- ! counter .down a; ! process/exit b"#,
        &[
            ("normalize", "too-large", "__static_value__ ! tag(.up) :: arg(5)"),
            ("normalize", "closure-copied", "__static_value__ ! tag(.down) :: arg(a)"),
            ("localize", "localized", "let __static_value__ = { • -> cocase •"),
        ],
    ),
    (
        r#"
let Pair = codata | .first : Ret Int | .second : Ret Int end in
do one <- ! { fn (a : Int) => (comatch | .first => ret a | .second => ret 2 end : Pair) } 1 .first;
! process/exit one"#,
        &[("normalize", "destructor-selected", "cocase • | .first -> • @ a")],
    ),
    (
        r#"
let Counter = codata | .up : Int -> Ret Int | .down : Int -> Ret Int end in
let counter : Thk Counter = {
  comatch | .up n => ! int/add n 1 | .down n => ! int/sub n 1 end
} in
do a <- ! counter .up 5; do b <- ! counter .down a; ! process/exit b"#,
        &[("normalize", "destructor-selected", "cocase • | .up ->")],
    ),
    (
        r#"
let ! mix (a : Int) : Ret Int =
  do b <- ! int/add a 1; do c <- ! int/mul b a; do d <- ! int/sub c b; do e <- ! int/add c a;
  do f <- ! int/mul e d; do g <- ! int/sub f a; ! int/add g b
in
let ! twice (n : Int) : Ret Int = do m <- ! mix n; ! mix m in
do a <- ! twice 1; do b <- ! twice a; ! process/exit b"#,
        &[
            ("normalize", "too-large", "__static_value__ ! arg(n) ::"),
            ("normalize", "too-large", "__static_value__ ! arg(m) ::"),
        ],
    ),
    (
        r#"
let fix count (n : Int) (total : Int) : OS =
  do step <- ! int/gt (Ret Int) n 5 { ret 2 } { ret 1 };
  do next <- ! int/sub n step; do more <- ! int/add total step;
  ! int/gt OS next 0 { ! count next more } { ! process/exit more }
in
! count 9 0"#,
        &[("localize", "branches-joined", "let • = (kont step ->")],
    ),
    (
        r#"
let fix each (n : Int) (visit : Thk (Int -> Ret Int)) : Ret Int =
  ! int/lt (Ret Int) n 1 { ret n } { do less <- ! visit n; ! each less visit }
in
let fix run (a : Int) (b : Int) (c : Int) : Ret Int =
  let fix lower (n : Int) : Ret Int =
    ! int/lt (Ret Int) n a { ret b } { do less <- ! int/sub n c; ! lower less }
  in
  ! each a { fn n => do n <- ! lower n; ! lower n }
in
do n <- ! run 5 0 1; ! process/exit n"#,
        &[("localize", "too-many-captures", "let __static_value__ = { • -> fix lower")],
    ),
    (
        r#"
let ! mix (a : Int) : Ret Int =
  do b <- ! int/add a 1; do c <- ! int/mul b a; do d <- ! int/sub c b; do e <- ! int/add c a;
  do f <- ! int/mul e d; do g <- ! int/sub f a; ! int/add g b
in
let ! wrap (x : Int) : Ret Int = ! mix x in
let fix each (visit : Thk (Int -> Ret Int)) (n : Int) : Ret Int =
  ! int/gt (Ret Int) n 9 { ret n } { do more <- ! visit n; ! each visit more }
in
do a <- ! wrap 1; do b <- ! wrap a; do c <- ! each wrap b; ! process/exit c"#,
        &[("normalize", "kept-for-copies", "__static_value__ ! arg(x) :: •")],
    ),
    (
        r#"
let ! mix (a : Int) : Ret (Thk (Int -> Ret Int)) =
  ret { fn b =>
    do c <- ! int/add a b; do d <- ! int/mul c a; do e <- ! int/sub d b; do f <- ! int/mul e c;
    do g <- ! int/add f d; do h <- ! int/sub g e; do i <- ! int/mul h f; ! int/sub i g }
in
let fix each (visit : Thk (Int -> Ret (Thk (Int -> Ret Int)))) (n : Int) : Ret Int =
  ! int/gt (Ret Int) n 9 { ret n } { do rest <- ! visit n; do more <- ! rest 1; ! each visit more }
in
let fix all (visit : Thk (Int -> Ret Int)) (n : Int) : Ret Int =
  ! int/gt (Ret Int) n 9 { ret n } { do more <- ! visit n; ! all visit more }
in
do one <- ! mix 1; do a <- ! all one 2; do b <- ! each mix a; ! process/exit b"#,
        &[("normalize", "kept-for-copies", "__static_value___worker ! arg(a) :: arg(b) :: •")],
    ),
    (
        r#"
let fix loop (b : Int) : OS =
  do c <- ! int/sub b 1;
  ! { fn (a : Int) =>
      let ! again (x : Int) : OS = ! loop a in
      ! int/eq OS b 0 { ! again 1 } { ! again 2 } } c
in
! loop 5"#,
        &[("normalize", "name-replaced", "a")],
    ),
    (
        r#"
let Box : VType = data | +Box : Int end in
let Sum : VType = data | +Left : Int | +Right : Box * Int end in
let fix eat (a : Box) (b : Box) : Ret Int =
  match a | +Box(n) => ! int/gt (Ret Int) n 9 { ret n } { ! eat b a } end
in
let fix loop (n : Int) : Ret Int =
  do sum <- (do m <- ! int/add n 1; ret +Right(+Box(m), n) : Ret Sum);
  match sum
  | +Left(x) => ret x
  | +Right(box, rest) => do _ <- ! eat box box; ! loop rest
  end
in
do n <- ! loop 0; ! process/exit n"#,
        &[
            ("normalize", "branch-selected", "case sum | Left(x)"),
            ("normalize", "unused-binding", "case sum | Left(x)"),
        ],
    ),
    (
        STREAM,
        &[
            ("localize", "used-as-value", "let __static_value__ = { • -> fix odd"),
            ("specialize", "procedures-hoisted", "let __static_value__ = { • -> letproc rec odd"),
            ("specialize", "loop-specialized", "sum ! arg(__static_value__) :: arg(0)"),
        ],
    ),
];

#[test]
fn passes_say_what_they_did_to_which_node() {
    // Each function calls the one before it twice.
    let nested = (1..10).map(|level| {
        let below = level - 1;
        format!(
            "let ! f{level} (n : Int) (then : Thk (Int -> OS)) : OS = \
             ! f{below} n {{ fn m => ! f{below} m then }} in\n"
        )
    });
    let nested = format!(
        "let ! f0 (n : Int) (then : Thk (Int -> OS)) : OS = \
         do m <- ! int/add n 1; ! then m in\n{}! f9 0 process/exit",
        nested.collect::<String>()
    );
    let nested: (&str, &[Said]) = (
        &nested,
        &[
            ("normalize", "inline-depth", "__static_value__ ! arg(m) :: arg("),
            ("normalize", "procedure-copied", "__static_value__ ! arg(m) :: arg("),
        ],
    );
    for (body, expected) in EXPLAINED.iter().chain([&nested]) {
        let trace = Trace::complete(&with_numbers(body), &[]);
        for (_, pass) in &trace.passes {
            let remarks = pass["remarks"].as_array().unwrap();
            let different: BTreeSet<_> = remarks.iter().map(Value::to_string).collect();
            assert_eq!(different.len(), remarks.len(), "{} repeats itself", pass["name"]);
        }
        let said: BTreeSet<_> = trace.remarks().collect();
        for (pass, reason, node) in *expected {
            let is_there = said.iter().any(|(said_by, why, about)| {
                said_by == pass && why == reason && about.starts_with(node)
            });
            assert!(is_there, "{pass}, {reason}, {node} in\n{said:#?}");
        }
        // What else happens in the code of a host operation is of no interest.
        let hosted =
            said.iter().filter(|(_, _, node)| node.starts_with("‹int/") && node.ends_with('›'));
        assert!(hosted.map(|(_, reason, _)| reason).all(|reason| reason == "branch-selected"));
    }
    // The same goes for code from other files.
    let helper = with_numbers(r#"{ fn (n : Int) => ! int/eq (Ret Int) 1 1 { ret n } { ret 2 } }"#);
    let helper = helper.split_once('\n').unwrap().1;
    let main = with_numbers(r#"do n <- ! (@(import("helper.zy"))) 3; ! process/exit n"#);
    let said: Vec<_> = Trace::complete(&main, &[("helper.zy", helper)]).remarks().collect();
    let about_helper = said.iter().filter(|(_, _, node)| node == "‹helper.zy:3›");
    assert_eq!(about_helper.count(), 0, "{said:#?}");
}

#[test]
fn code_of_other_files_is_left_out() {
    let helper = r#"let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let int = numeric/int in
let mix =
  { fn (a : Int) (b : Int) => do c <- ! int/add a b; do d <- ! int/mul c b; ! int/gt (Ret Int) d a { ret c } { ret d } }
in mix"#;
    let main = r#"param (/process) : @(import("lib/std/builtin.zy")) in
let combine = @(import("helper.zy")) in
let fix loop (i : Int) : OS = do next <- ! combine i 4; ! loop next in
! loop 3"#;
    let trace = Trace::complete(main, &[("helper.zy", helper)]);
    let core = trace.programs[1]["text"].as_str().unwrap();
    assert!(core.contains("= ‹helper.zy:4› in"), "{core}");
    assert!(!core.contains("intrinsic"), "{core}");
    // The parts of the standard library are bound around everything, but nothing here uses one.
    assert!(!core.contains("let ("), "{core}");
    let nodes = trace.programs[1]["nodes"].as_array().unwrap().len();
    assert!(trace.programs[1]["size"].as_u64().unwrap() as usize > nodes);
    assert!(trace.programs[1]["nodes"][trace.find(1, "loop")].get("place").is_none());
    // The value is from there and has a name there, but the author gives it another one.
    let shared =
        |node: &usize| trace.node(1, *node).starts_with("let __static_value__ = ‹helper.zy:4› in");
    assert_eq!(trace.history(1, (0..nodes).find(shared).unwrap())[1], "combine");
    // What a pass brings in from there stays complete and says where it is from.
    let last = trace.programs.len() - 1;
    for variable in ["c", "d"] {
        let binder = trace.find(last, variable);
        assert_eq!(trace.programs[last]["nodes"][binder]["place"], "helper.zy:4");
    }
    // Nobody wrote what a comparison unfolds to, but it is about a variable of the file.
    let closed = trace.programs[last]["text"].as_str().unwrap();
    assert!(closed.contains("compare int/gt(d"), "{closed}");
}

#[test]
fn a_change_of_left_out_code_is_a_change() {
    // The loop becomes a procedure.
    let helper = r#"let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let int = numeric/int in
{ fn (OS : CType) (finish : Thk (Int -> OS)) =>
  let fix wait (n : Int) (then : Thk OS) : OS =
    ! int/eq OS n 0 then { do less <- ! int/sub n 1; ! wait less then }
  in
  ! wait 3 { ! finish 0 } }"#;
    let main = r#"param (/OS; /process) : @(import("lib/std/builtin.zy")) in
! (@(import("helper.zy"))) OS process/exit"#;
    let trace = Trace::complete(main, &[("helper.zy", helper)]);
    let localize = trace.passes.iter().find(|(_, pass)| pass["name"] == "localize").unwrap();
    assert_ne!(localize.1["result"], "unchanged");
    let texts = [0, 1].map(|next| trace.programs[localize.0 + next]["text"].as_str().unwrap());
    assert_eq!(texts, ["‹helper.zy:5›"; 2]);
}

#[test]
fn a_long_type_is_cut() {
    // Each pair holds the one before it twice.
    let pairs = (0..12).map(|at| format!("let x{} = (x{at}, x{at}) in ", at + 1));
    let trace = Trace::complete(&format!("let x0 = 1 in {}ret x0", pairs.collect::<String>()), &[]);
    let nodes = trace.programs.iter().flat_map(|program| program["nodes"].as_array().unwrap());
    let types = nodes.filter_map(|node| node["type"].as_str());
    assert_eq!(types.map(|ty| ty.chars().count()).max(), Some(200 + "…".chars().count()));
}

/// How a trace ends.
#[derive(Debug, PartialEq)]
enum End {
    /// The language of the last program.
    Accepted(String),
    /// The text or the place of every fault, and the start of its message.
    Rejected(Vec<(String, String)>),
}

#[test]
fn a_trace_ends_where_the_compiler_does() {
    let end = |text: &str, others: &[(&str, &str)]| {
        let trace = Trace::of(text, others);
        let (_, pass) = trace.passes.last().unwrap();
        let Some(faults) = pass["result"].get("diagnostics") else {
            let last = trace.programs.last().unwrap();
            return End::Accepted(last["language"].as_str().unwrap().to_owned());
        };
        let faults = faults.as_array().unwrap().iter().map(|fault| {
            let place = match (fault.get("range"), fault.get("place")) {
                | (Some(range), None) => trace.text(0, range),
                | (None, Some(place)) => place.as_str().unwrap().to_owned(),
                | _ => "nowhere".to_owned(),
            };
            // A reader who sees the place does not need it in words.
            let message = fault["message"].as_str().unwrap();
            assert!(!message.contains("main.zy"), "{message}");
            (place, message.split(['`', ';', '\n']).next().unwrap().trim_end().to_owned())
        });
        End::Rejected(faults.collect())
    };
    let accepted = |language: &str| End::Accepted(language.to_owned());
    let rejected =
        |place: &str, message: &str| End::Rejected(vec![(place.to_owned(), message.to_owned())]);
    assert_eq!(end("Int -> Ret Int", &[]), accepted("source"));
    assert_eq!(end("{ ret 1 }", &[]), accepted("core"));
    assert_eq!(end("ret 1", &[]), accepted("sps-low"));
    assert_eq!(end("ret (1", &[]), rejected("", "Unrecognized EOF"));
    assert_eq!(end("ret missing", &[]), rejected("missing", "Unbound variable: missing"));
    assert_eq!(end("! 1", &[]), rejected("1", "Type mismatch: expected"));
    let advice = Trace::of("let K = @[typeof] VType -> CType in ret ()", &[]).passes.remove(0).1;
    let advice = advice["result"]["diagnostics"][0]["message"].as_str().unwrap();
    assert!(advice.ends_with("\napply `@[typeof]` to a value, computation, or type"), "{advice}");
    let import = r#"let x = @(import("other.zy")) in ret 1"#;
    let absent = rejected(r#"@(import("other.zy"))"#, "cannot resolve import");
    assert_eq!(end(import, &[]), absent);
    assert_eq!(
        end(import, &[("other.zy", "\n{ ! 1 }")]),
        rejected("other.zy:2", "Type mismatch: expected")
    );
    assert_eq!(end(import, &[("other.zy", "\n(")]), rejected("other.zy:2", "Unrecognized EOF"));
}

#[test]
fn every_program_runs_but_cannot_leave_the_interpreter() {
    let evaluations = |body: &str| {
        let main = format!(
            r#"param (/OS; /process; /random; /system) : @(import("lib/std/builtin.zy")) in {body}"#
        );
        let trace = Trace::complete(&main, &[]);
        // Each program but the source runs once.
        let programs: Vec<_> = trace.evaluations.iter().map(|(program, _)| *program).collect();
        assert_eq!(programs, (1..trace.programs.len()).collect::<Vec<_>>());
        trace.evaluations.into_iter().map(|(_, evaluation)| evaluation)
    };
    for run in evaluations(r#"! system/write_line "so far" { ! process/exit 3 }"#) {
        assert_eq!((&run["outcome"]["exit"], &run["output"]), (&3.into(), &"so far\n".into()));
    }
    for run in evaluations(
        r#"! system/write_line "so far" { ! system/open_reader "f" { fn _ _ => ! process/exit 1 } { fn _ => ! process/exit 0 } }"#,
    ) {
        assert_eq!(run["outcome"]["refused"], "fs_open_reader");
        assert_eq!(run["output"], "so far\n");
    }
    let drawn: BTreeSet<_> = evaluations(r#"! random/generate { fn n => ! process/exit n }"#)
        .map(|run| run["outcome"]["exit"].as_i64().unwrap())
        .collect();
    assert_eq!(drawn.len(), 1, "every program draws the same number");
    // The limit of the output falls inside of an `é`.
    for run in evaluations(r#"(fix loop => ! system/write_line "é" { ! loop })"#) {
        assert_eq!(run["outcome"]["exhausted"], "steps");
        assert_eq!(run["output"], "é\n".repeat(64 * 1024 / 3));
        assert_eq!(run["truncated"], true);
    }
    // Whoever checks a long text over and over again gets no further than others.
    let text = "é".repeat(10_000);
    for run in evaluations(&format!(
        r#"let (/string; /byte_array) = @(import("lib/std/primitive/package.zy")) in
do bytes <- ! string/as_byte_array "{text}";
(fix loop => ! byte_array/to_string OS bytes {{ ! process/exit 1 }} {{ fn _ => ! loop }})"#
    )) {
        assert_eq!(run["outcome"]["exhausted"], "cells");
    }
    // Every closure holds the one before it, and the end of a run releases all of them.
    for run in evaluations(
        r#"let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let fix grow (n : Int) (then : Thk (Int -> OS)) : OS =
  ! grow n { fn m => do more <- ! numeric/int/add m n; ! then more }
in
! grow 1 process/exit"#,
    ) {
        assert_eq!(run["outcome"]["exhausted"], "steps");
    }
    // It is no executable, because it does not exit.
    assert!(Trace::of("ret 1", &[]).evaluations.is_empty());
}
