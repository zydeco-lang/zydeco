use super::*;

/// An inconsistency between a selected native convention and the frozen program.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum ClosedLabelError {
    #[error("closed label {label:?} is ineligible for direct parameters")]
    Ineligible { label: DefId },
    #[error(
        "closed label {label:?} selected {params} parameters for {patterns} patterns and {available} leading bindings"
    )]
    Bindings { label: DefId, params: usize, patterns: usize, available: usize },
    #[error("closed label {label:?} slot {slot} expected pattern {expected:?}, found {actual:?}")]
    Pattern { label: DefId, slot: usize, expected: VPatId, actual: VPatId },
    #[error("closed label {label:?} expected body {expected:?}, found {actual:?}")]
    Body { label: DefId, expected: CompuId, actual: CompuId },
    #[error("closed label {label:?} slot {slot} supports {expected:?}, found {actual:?}")]
    Representation { label: DefId, slot: usize, expected: ClosedParamAbi, actual: ClosedParamAbi },
    #[error(
        "closed label {label:?} needs {width} extra parameters, limit is {MAX_CLOSED_LABEL_REGS}"
    )]
    Width { label: DefId, width: usize },
    #[error(
        "closed label {label:?} expects {expected} arguments, stack {stack:?} supplies {actual}"
    )]
    Prefix { label: DefId, stack: StackId, expected: usize, actual: usize },
    #[error(
        "closed label {label:?} slot {slot} expects {expected:?}, stack {stack:?} supplies incompatible value {value:?}"
    )]
    Argument { label: DefId, stack: StackId, slot: usize, expected: ClosedParamAbi, value: ValueId },
}

impl ClosedLabelCollector<'_> {
    /// Check the final rows independently of the greedy prefix and register budget decisions.
    pub(super) fn verify(
        &self, cases: &[Case], selected: HashMap<DefId, ClosedLabelAbi>,
    ) -> Result<HashMap<DefId, ClosedLabelAbi>, ClosedLabelError> {
        use ClosedLabelError as Error;
        for (&label, row) in &selected {
            let case = self
                .case_labels
                .get(&label)
                .map(|&idx| &cases[idx])
                .ok_or(Error::Ineligible { label })?;
            let jumps = self.eligible(case).ok_or(Error::Ineligible { label })?;
            let params = row.params.len();
            let bindings = peel_leading_let_args_with_tails(
                self.arena,
                self.layout.unboxing(),
                case.body,
                params,
            );
            if params == 0 || row.patterns.len() != params || bindings.len() != params {
                return Err(Error::Bindings {
                    label,
                    params,
                    patterns: row.patterns.len(),
                    available: bindings.len(),
                });
            }
            let mut width = 0;
            for (slot, &(expected, _)) in bindings.iter().enumerate() {
                let actual = row.patterns[slot];
                if actual != expected {
                    return Err(Error::Pattern { label, slot, expected, actual });
                }
                let param = row.params[slot];
                let supported = self.preferred_param(expected);
                if param != ClosedParamAbi::Word && param != supported {
                    return Err(Error::Representation {
                        label,
                        slot,
                        expected: supported,
                        actual: param,
                    });
                }
                width += param.slots().len();
            }
            if width > MAX_CLOSED_LABEL_REGS {
                return Err(Error::Width { label, width });
            }
            let expected = bindings[params - 1].1;
            if row.inner_body != expected {
                return Err(Error::Body { label, expected, actual: row.inner_body });
            }
            for &stack in jumps {
                let (args, _) = self.layout.peel_args(stack, params);
                if args.len() != params {
                    return Err(Error::Prefix {
                        label,
                        stack,
                        expected: params,
                        actual: args.len(),
                    });
                }
                for (slot, value) in args.into_iter().enumerate() {
                    let expected = row.params[slot];
                    if !self.accepts(expected, value) {
                        return Err(Error::Argument { label, stack, slot, expected, value });
                    }
                }
            }
        }
        Ok(selected)
    }
}
