//! The `@[cbn]` annotation's typed meaning and its argument contract.
//!
//! The annotation carries no arguments; its payload is a call-by-name
//! expression that type checking elaborates into the CBPV core.

use super::{MetadataKind, MetadataValidationError};
use thiserror::Error;
use zydeco_syntax::{Meta, SpecializeMeta};

/// The typed meaning of a `@[cbn]` annotation.
#[derive(Copy, Clone, Debug, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct CbnMeta;

impl SpecializeMeta for CbnMeta {
    type Error = CbnMetaError;

    fn name() -> &'static str {
        MetadataKind::Cbn.name()
    }

    fn from_arguments(arguments: &[Meta]) -> Result<Self, Self::Error> {
        MetadataKind::Cbn.definition().validate_arguments(arguments).map_err(
            |error| match error {
                | MetadataValidationError::Arity { found, .. } => CbnMetaError::Arguments { found },
                | _ => unreachable!("cbn has only an empty argument contract"),
            },
        )?;
        Ok(Self)
    }
}

#[derive(Clone, Debug, Error, Hash, PartialEq, Eq)]
pub enum CbnMetaError {
    #[error("cbn does not accept arguments, but found {found}")]
    Arguments { found: usize },
}
