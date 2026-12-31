//! The events of a trace, one line of JSON each.
//!
//! A pass works on the last program before it, and an evaluation runs that program. A node is known
//! by its position in the `nodes` of its program.

use serde::Serialize;
use zydeco_stackir::remark::{Decision, Obstacle, Rule};

/// Raised when an older reader would misread a trace.
pub const FORMAT: u32 = 1;

#[derive(Debug, Serialize)]
#[serde(tag = "event", rename_all = "kebab-case")]
pub enum Event {
    /// The first event. Its program is the source.
    Start {
        format: u32,
        compiler: &'static str,
        program: Program,
    },
    Pass(Pass),
    Evaluation(Evaluation),
}

/// A program between two passes.
#[derive(Debug, Serialize)]
pub struct Program {
    pub language: Language,
    pub text: String,
    /// How many nodes the program has, with those that the text leaves out.
    pub size: usize,
    /// In the order of the text.
    pub names: Vec<Name>,
    /// Outer nodes first. No two of them cross.
    pub nodes: Vec<Node>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum Language {
    Source,
    Core,
    Sps,
    SpsLow,
}

/// Part of a text, from the first number to before the second. Both count UTF-16 units.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize)]
pub struct Range(pub usize, pub usize);

/// A variable, procedure, or label. The number is the same wherever it is the same one.
#[derive(Debug, Serialize)]
pub struct Name {
    pub range: Range,
    pub symbol: usize,
    /// Whether this is where it is bound, and not only mentioned.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub binds: bool,
}

#[derive(Debug, Serialize)]
pub struct Node {
    pub range: Range,
    /// The node in the program before the pass that this one was made from.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub origin: Option<usize>,
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub protocol: Option<String>,
    /// Where the code is from, unless it is from the traced file.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub place: Option<String>,
}

#[derive(Debug, Serialize)]
pub struct Pass {
    pub name: &'static str,
    pub millis: f64,
    /// About nodes of the program before the pass.
    pub remarks: Vec<Remark>,
    pub result: Outcome,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Outcome {
    Program(Program),
    /// The program is the one before.
    Unchanged,
    /// The file is fine, but there is nothing to run in it, as in a type.
    Accepted,
    /// The program is rejected.
    Diagnostics(Vec<Diagnostic>),
}

#[derive(Debug, Serialize)]
pub struct Diagnostic {
    pub message: String,
    #[serde(flatten)]
    pub site: Option<Site>,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Site {
    /// In the traced file.
    Range(Range),
    /// In another file, such as `int.zy:12`.
    Place(String),
}

/// Why a pass changed a node of its input, or why it did not.
#[derive(Debug, Serialize)]
pub struct Remark {
    pub node: usize,
    #[serde(flatten)]
    pub decision: Reason,
    pub message: String,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Reason {
    Applied(Rule),
    Missed(Obstacle),
}

impl From<Decision> for Reason {
    fn from(decision: Decision) -> Self {
        match decision {
            | Decision::Applied(rule) => Self::Applied(rule),
            | Decision::Missed(obstacle) => Self::Missed(obstacle),
        }
    }
}

/// What happened when the last program ran, without files, raw memory, or foreign code.
#[derive(Debug, Serialize)]
pub struct Evaluation {
    pub outcome: Ending,
    /// What the program wrote to its standard output, or the start of it.
    pub output: String,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub truncated: bool,
    /// The computations that it entered.
    pub steps: u64,
    /// The closures, constructors, product items, and stack frames that it made.
    pub cells: u64,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Ending {
    Exit(i32),
    Error(String),
    /// The program was stopped after so many `steps` or `cells`, so its output may be incomplete.
    Exhausted(String),
    /// The program was stopped at an operation that reaches outside of it.
    Refused(String),
}
