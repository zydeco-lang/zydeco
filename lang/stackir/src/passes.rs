//! Built-in SPS plans.

use crate::{
    FragmentError, FragmentProgram, SpsScheme,
    high::{
        contify::Contifier, fmt::Pretty, localize::Localizer, normalize::Normalizer,
        specialize::Specializer, syntax::DefId,
    },
};
use std::{
    cell::RefCell,
    convert::Infallible,
    fmt,
    io::{self, Write},
    rc::Rc,
    str::FromStr,
    time::Duration,
};
use zydeco_foundation::pass::{
    CompilerPass, PassFailure, PassInvocation, PassLocation, PassObserver, PassSequence,
};

/// A selectable SPS transformation.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SpsPass {
    Normalize,
    Localize,
    Specialize,
    Contify,
}

impl SpsPass {
    pub const ALL: &'static [Self] =
        &[Self::Normalize, Self::Localize, Self::Specialize, Self::Contify];

    pub fn name(self) -> &'static str {
        match self {
            | Self::Normalize => "normalize",
            | Self::Localize => "localize",
            | Self::Specialize => "specialize",
            | Self::Contify => "contify",
        }
    }

    pub fn description(self) -> &'static str {
        match self {
            | Self::Normalize => "sharing-preserving local reductions and demand-driven rebuilding",
            | Self::Localize => {
                "localize closures, fixed points, and branch-guarded continuations into procedures"
            }
            | Self::Specialize => "specialize recursive stream and call-pattern wrappers",
            | Self::Contify => "contify trailing continuations on tail-recursive procedures",
        }
    }

    fn location(self, index: usize) -> PassLocation {
        PassLocation { path: vec![index], name: self.name().into() }
    }
}

impl fmt::Display for SpsPass {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

/// An owned selection of built-in SPS passes.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub enum SpsPlan {
    #[default]
    Default,
    None,
    Custom(Vec<SpsPass>),
}

#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum SpsPlanError {
    #[error("empty SPS pass selection; use `none` to disable optional passes")]
    Empty,
    #[error("empty SPS pass at position {position}")]
    EmptyPass { position: usize },
    #[error(
        "unknown SPS pass `{name}` at position {position}; available passes: normalize, localize, specialize, contify"
    )]
    UnknownPass { position: usize, name: String },
    #[error(
        "`{name}` selects a complete plan and cannot occur at position {position} in a pass list"
    )]
    NestedPreset { position: usize, name: String },
}

impl FromStr for SpsPlan {
    type Err = SpsPlanError;

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        match text.trim() {
            | "" => Err(SpsPlanError::Empty),
            | "default" => Ok(Self::Default),
            | "none" => Ok(Self::None),
            | text => text
                .split(',')
                .enumerate()
                .map(|(index, token)| {
                    let position = index + 1;
                    match token.trim() {
                        | "normalize" => Ok(SpsPass::Normalize),
                        | "localize" => Ok(SpsPass::Localize),
                        | "specialize" => Ok(SpsPass::Specialize),
                        | "contify" => Ok(SpsPass::Contify),
                        | "" => Err(SpsPlanError::EmptyPass { position }),
                        | name @ ("default" | "none") => {
                            Err(SpsPlanError::NestedPreset { position, name: name.into() })
                        }
                        | name => Err(SpsPlanError::UnknownPass { position, name: name.into() }),
                    }
                })
                .collect::<Result<Vec<_>, _>>()
                .map(Self::Custom),
        }
    }
}

impl fmt::Display for SpsPlan {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            | Self::Default => f.write_str("default"),
            | Self::None => f.write_str("none"),
            | Self::Custom(passes) if passes.is_empty() => f.write_str("none"),
            | Self::Custom(passes) => {
                for (index, pass) in passes.iter().enumerate() {
                    if index > 0 {
                        f.write_str(",")?;
                    }
                    write!(f, "{pass}")?;
                }
                Ok(())
            }
        }
    }
}

/// The configuration that defines an SPS product: the lowering scheme and the optional passes.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct SpsSelection {
    pub scheme: SpsScheme,
    pub plan: SpsPlan,
}

impl SpsSelection {
    /// Explain the lowering scheme and the expanded passes with their required phase boundaries.
    pub fn explain(&self) -> String {
        let Self { scheme, plan } = self;
        let stages = plan
            .passes()
            .iter()
            .enumerate()
            .map(|(index, pass)| format!("  {}\n", pass.location(index)))
            .collect::<String>();
        format!(
            "SPS scheme: {scheme} ({})\nSPS selection: {plan}\n  check closed root (required)\n{stages}  check closed root (required)\n  closure conversion (required)\n",
            scheme.description()
        )
    }
}

impl SpsPlan {
    pub fn passes(&self) -> &[SpsPass] {
        match self {
            | Self::Default => &[
                SpsPass::Normalize,
                SpsPass::Localize,
                SpsPass::Specialize,
                SpsPass::Contify,
                SpsPass::Normalize,
                SpsPass::Localize,
            ],
            | Self::None => &[],
            | Self::Custom(passes) => passes,
        }
    }

    /// Instantiate independent occurrences, preserving the selected order.
    pub fn instantiate(&self) -> PassSequence<'static, FragmentProgram, Infallible> {
        self.passes().iter().fold(PassSequence::new(), |passes, pass| match pass {
            | SpsPass::Normalize => passes.with_pass(Normalizer),
            | SpsPass::Localize => passes.with_pass(Localizer),
            | SpsPass::Specialize => passes.with_pass(Specializer),
            | SpsPass::Contify => passes.with_pass(Contifier),
        })
    }

    /// Share a borrowed observer among this plan's distinct pass occurrences.
    pub fn instantiate_observed<'a, O>(
        &self, observer: &'a mut O,
    ) -> PassSequence<'a, FragmentProgram, PassFailure<Infallible, O::Error>>
    where
        O: PassObserver<FragmentProgram, FragmentProgram, Infallible>,
    {
        let observer = Rc::new(RefCell::new(observer));
        self.passes().iter().enumerate().fold(PassSequence::new(), |passes, (index, pass)| {
            match pass {
                | SpsPass::Normalize => passes
                    .with_pass(Normalizer.with_observer(pass.location(index), observer.clone())),
                | SpsPass::Localize => passes
                    .with_pass(Localizer.with_observer(pass.location(index), observer.clone())),
                | SpsPass::Specialize => passes
                    .with_pass(Specializer.with_observer(pass.location(index), observer.clone())),
                | SpsPass::Contify => passes
                    .with_pass(Contifier.with_observer(pass.location(index), observer.clone())),
            }
        })
    }
}

/// SPS trace, verification, and dump options.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct SpsInspection {
    pub trace: bool,
    pub verify: bool,
    pub dump: bool,
}

impl SpsInspection {
    pub fn enabled(self) -> bool {
        self.trace || self.verify || self.dump
    }
}

#[derive(Debug, thiserror::Error)]
pub enum SpsObservationError {
    #[error(transparent)]
    Invalid(#[from] zydeco_foundation::diagnostic::Diagnostics<SpsInvariant>),
    #[error("could not write SPS inspection output: {0}")]
    Output(#[from] io::Error),
}

#[derive(Debug, thiserror::Error)]
pub enum SpsInvariant {
    #[error("SPS invariant failed: {0}")]
    Fragment(FragmentError),
    #[error("SPS invariant failed: root has free definitions {0:?}")]
    FreeDefinitions(Vec<DefId>),
}

pub type SpsFailure = PassFailure<Infallible, SpsObservationError>;

/// Render and verify borrowed IR using each program's own naming arena.
pub struct SpsObserver<W> {
    pub inspection: SpsInspection,
    pub output: W,
}

impl<W: Write> SpsObserver<W> {
    fn inspect(&mut self, program: &FragmentProgram) -> Result<(), SpsObservationError> {
        if self.inspection.verify {
            use crate::high::{
                check::FragmentValidator,
                traverse::{Together, Traversal},
                variables::Variables,
            };
            let scheme = program.scheme();
            let program = program.as_program();
            let mut analyses = Together {
                first: FragmentValidator::new(scheme, &program.arena().inner),
                second: Variables::default(),
            };
            Traversal { arena: &program.arena().inner }.run(program.root().into(), &mut analyses);
            let errors = analyses
                .first
                .errors()
                .iter()
                .cloned()
                .map(SpsInvariant::Fragment)
                .chain(
                    analyses
                        .second
                        .free_variables(program.root().into())
                        .filter(|free| !free.is_empty())
                        .map(|free| SpsInvariant::FreeDefinitions(free.iter().copied().collect())),
                )
                .collect();
            if let Some(errors) = zydeco_foundation::diagnostic::Diagnostics::with_errors(errors) {
                return Err(errors.into());
            }
        }
        if self.inspection.dump {
            let program = program.as_program();
            let arena = program.arena();
            let formatter = crate::high::fmt::Formatter::new(&arena.admin, &arena.inner);
            program.pretty(&formatter).render(100, &mut self.output)?;
            writeln!(self.output)?;
        }
        Ok(())
    }
}

impl<W: Write> PassObserver<FragmentProgram, FragmentProgram, Infallible> for SpsObserver<W> {
    type Error = SpsObservationError;

    fn before(
        &mut self, invocation: &PassInvocation, input: &FragmentProgram,
    ) -> Result<(), Self::Error> {
        if self.inspection.trace || self.inspection.dump {
            writeln!(self.output, "before SPS {invocation}")?;
        }
        self.inspect(input)
    }

    fn after(
        &mut self, invocation: &PassInvocation, output: &FragmentProgram, elapsed: Duration,
    ) -> Result<(), Self::Error> {
        if self.inspection.trace || self.inspection.dump {
            writeln!(
                self.output,
                "after SPS {invocation}: {:.3} ms",
                elapsed.as_secs_f64() * 1000.0
            )?;
        }
        self.inspect(output)
    }
}

#[cfg(test)]
mod tests;
