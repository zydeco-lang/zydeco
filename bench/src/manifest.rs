//! Structured domain representation and validation for `bench.toml` manifests.

use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::{Display, Formatter},
    path::{Path, PathBuf},
    str::FromStr,
};

use serde::{Deserialize, Serialize};
use thiserror::Error;
use toml_edit::{Document, Item, Table};
use walkdir::WalkDir;

/// Checked identifier `<tier>/<name>` naming one benchmark workload.
#[derive(Clone, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(transparent)]
pub struct WorkloadId(String);

impl WorkloadId {
    pub fn parse(raw: &str) -> Result<Self, ManifestError> {
        let Some((tier_part, name_part)) = raw.split_once('/') else {
            return Err(ManifestError::InvalidWorkloadId(raw.to_owned()));
        };
        let valid_segment = |segment: &str| {
            !segment.is_empty()
                && !segment.contains('/')
                && segment
                    .bytes()
                    .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'-')
        };
        if !valid_segment(tier_part) || !valid_segment(name_part) {
            return Err(ManifestError::InvalidWorkloadId(raw.to_owned()));
        }
        Ok(Self(raw.to_owned()))
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }

    pub fn slug(&self) -> String {
        self.0.replace('/', "__")
    }
}

impl Display for WorkloadId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

/// Checked identifier naming a configured compiler backend or ablation variant.
#[derive(Clone, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(transparent)]
pub struct ToolchainId(pub String);

impl ToolchainId {
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl Display for ToolchainId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

/// Architectural tier classifying which compiler and runtime boundary a workload stresses.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum TierKind {
    TailControl,
    DataGc,
    ControlCodata,
    EffectsMonads,
    MemoryFunctors,
}

impl TierKind {
    pub const ALL: [Self; 5] = [
        Self::TailControl,
        Self::DataGc,
        Self::ControlCodata,
        Self::EffectsMonads,
        Self::MemoryFunctors,
    ];

    pub fn as_str(self) -> &'static str {
        match self {
            | Self::TailControl => "tail-control",
            | Self::DataGc => "data-gc",
            | Self::ControlCodata => "control-codata",
            | Self::EffectsMonads => "effects-monads",
            | Self::MemoryFunctors => "memory-functors",
        }
    }
}

impl Display for TierKind {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

impl FromStr for TierKind {
    type Err = ManifestError;

    fn from_str(raw: &str) -> Result<Self, Self::Err> {
        match raw {
            | "tail-control" => Ok(Self::TailControl),
            | "data-gc" => Ok(Self::DataGc),
            | "control-codata" => Ok(Self::ControlCodata),
            | "effects-monads" => Ok(Self::EffectsMonads),
            | "memory-functors" => Ok(Self::MemoryFunctors),
            | _ => Err(ManifestError::UnknownTier(raw.to_owned())),
        }
    }
}

/// Named input-size profile shared across every implementation of a workload.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum ScaleKind {
    Smoke,
    Standard,
    Large,
}

impl ScaleKind {
    pub const ALL: [Self; 3] = [Self::Smoke, Self::Standard, Self::Large];

    pub fn as_str(self) -> &'static str {
        match self {
            | Self::Smoke => "smoke",
            | Self::Standard => "standard",
            | Self::Large => "large",
        }
    }
}

impl Display for ScaleKind {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

impl FromStr for ScaleKind {
    type Err = ManifestError;

    fn from_str(raw: &str) -> Result<Self, Self::Err> {
        match raw {
            | "smoke" => Ok(Self::Smoke),
            | "standard" => Ok(Self::Standard),
            | "large" => Ok(Self::Large),
            | _ => Err(ManifestError::UnknownScale(raw.to_owned())),
        }
    }
}

/// Expected primary numeric representation across implementations of a workload.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum NumericContract {
    TaggedInt63,
    BoxedInt64,
    UnboxedInt64,
    IeeeFloat64,
    Mixed,
}

impl FromStr for NumericContract {
    type Err = ManifestError;

    fn from_str(raw: &str) -> Result<Self, Self::Err> {
        match raw {
            | "tagged-int63" => Ok(Self::TaggedInt63),
            | "boxed-int64" => Ok(Self::BoxedInt64),
            | "unboxed-int64" => Ok(Self::UnboxedInt64),
            | "ieee-float64" => Ok(Self::IeeeFloat64),
            | "mixed" => Ok(Self::Mixed),
            | _ => Err(ManifestError::UnknownNumericContract(raw.to_owned())),
        }
    }
}

/// Source language family selecting which toolchain family compiles an implementation.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum LanguageKind {
    Zydeco,
    Ocaml,
    Ghc,
    Koka,
    Chez,
    Rust,
    C,
}

impl LanguageKind {
    pub fn as_str(self) -> &'static str {
        match self {
            | Self::Zydeco => "zydeco",
            | Self::Ocaml => "ocaml",
            | Self::Ghc => "ghc",
            | Self::Koka => "koka",
            | Self::Chez => "chez",
            | Self::Rust => "rust",
            | Self::C => "c",
        }
    }
}

impl Display for LanguageKind {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

impl FromStr for LanguageKind {
    type Err = ManifestError;

    fn from_str(raw: &str) -> Result<Self, Self::Err> {
        match raw {
            | "zydeco" => Ok(Self::Zydeco),
            | "ocaml" => Ok(Self::Ocaml),
            | "ghc" => Ok(Self::Ghc),
            | "koka" => Ok(Self::Koka),
            | "chez" => Ok(Self::Chez),
            | "rust" => Ok(Self::Rust),
            | "c" => Ok(Self::C),
            | _ => Err(ManifestError::UnknownLanguage(raw.to_owned())),
        }
    }
}

/// Analytical role played by an implementation inside a workload comparison.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum ImplementationRole {
    Canonical,
    Variant,
    HandSpecialized,
    ReferenceCeiling,
}

impl ImplementationRole {
    pub fn as_str(self) -> &'static str {
        match self {
            | Self::Canonical => "canonical",
            | Self::Variant => "variant",
            | Self::HandSpecialized => "hand-specialized",
            | Self::ReferenceCeiling => "reference-ceiling",
        }
    }
}

impl Display for ImplementationRole {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

impl FromStr for ImplementationRole {
    type Err = ManifestError;

    fn from_str(raw: &str) -> Result<Self, Self::Err> {
        match raw {
            | "canonical" => Ok(Self::Canonical),
            | "variant" => Ok(Self::Variant),
            | "hand-specialized" => Ok(Self::HandSpecialized),
            | "reference-ceiling" => Ok(Self::ReferenceCeiling),
            | _ => Err(ManifestError::UnknownRole(raw.to_owned())),
        }
    }
}

/// Runtime arguments and expected standard output for one workload scale.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct ScaleSpec {
    pub args: Vec<String>,
    pub expected_stdout: String,
}

/// One language or idiom implementation registered inside a workload's `bench.toml`.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct ImplementationSpec {
    pub name: String,
    pub language: LanguageKind,
    pub source: PathBuf,
    pub role: ImplementationRole,
    pub numeric_note: Option<String>,
    pub wasm_compatible: bool,
}

impl ImplementationSpec {
    pub fn source_path(&self, manifest_dir: &Path) -> PathBuf {
        manifest_dir.join(&self.source)
    }
}

/// Complete validated specification for one benchmark workload.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct WorkloadSpec {
    pub id: WorkloadId,
    pub tier: TierKind,
    pub summary: String,
    pub numeric_contract: NumericContract,
    pub manifest_dir: PathBuf,
    pub scales: BTreeMap<ScaleKind, ScaleSpec>,
    pub implementations: Vec<ImplementationSpec>,
}

impl WorkloadSpec {
    pub fn parse_toml(text: &str, manifest_dir: &Path) -> Result<Self, ManifestError> {
        let doc = Document::parse(text).map_err(|err| ManifestError::TomlSyntax {
            dir: manifest_dir.to_owned(),
            message: err.to_string(),
        })?;
        let root = doc.as_table();

        let workload_table = Self::require_table(root, "workload", manifest_dir)?;
        let id = WorkloadId::parse(Self::require_str(workload_table, "id", manifest_dir)?)?;
        let tier = TierKind::from_str(Self::require_str(workload_table, "tier", manifest_dir)?)?;
        if !id.as_str().starts_with(&format!("{tier}/")) {
            return Err(ManifestError::TierPrefixMismatch { id: id.as_str().to_owned(), tier });
        }
        let summary = Self::require_str(workload_table, "summary", manifest_dir)?.to_owned();
        let numeric_contract = NumericContract::from_str(Self::require_str(
            workload_table,
            "numeric_contract",
            manifest_dir,
        )?)?;

        let scales_table = Self::require_table(root, "scales", manifest_dir)?;
        let scales = Self::parse_scales(scales_table, manifest_dir)?;
        if !scales.contains_key(&ScaleKind::Smoke) {
            return Err(ManifestError::MissingSmokeScale { id: id.as_str().to_owned() });
        }

        let implementations = Self::parse_implementations(root, manifest_dir, &id)?;
        Ok(Self {
            id,
            tier,
            summary,
            numeric_contract,
            manifest_dir: manifest_dir.to_owned(),
            scales,
            implementations,
        })
    }

    fn parse_scales(
        scales_table: &Table, manifest_dir: &Path,
    ) -> Result<BTreeMap<ScaleKind, ScaleSpec>, ManifestError> {
        scales_table
            .iter()
            .map(|(name, item)| {
                let kind = ScaleKind::from_str(name)?;
                let table = item.as_table().ok_or_else(|| ManifestError::MissingField {
                    dir: manifest_dir.to_owned(),
                    field: format!("scales.{name}"),
                })?;
                let args = table
                    .get("args")
                    .and_then(Item::as_array)
                    .ok_or_else(|| ManifestError::MissingField {
                        dir: manifest_dir.to_owned(),
                        field: format!("scales.{name}.args"),
                    })?
                    .iter()
                    .map(|val| {
                        val.as_str().map(str::to_owned).ok_or_else(|| ManifestError::MissingField {
                            dir: manifest_dir.to_owned(),
                            field: format!("scales.{name}.args[]"),
                        })
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                let expected_stdout =
                    Self::require_str(table, "expected_stdout", manifest_dir)?.to_owned();
                Ok((kind, ScaleSpec { args, expected_stdout }))
            })
            .collect()
    }

    fn parse_implementations(
        root: &Table, manifest_dir: &Path, id: &WorkloadId,
    ) -> Result<Vec<ImplementationSpec>, ManifestError> {
        let array =
            root.get("implementations").and_then(Item::as_array_of_tables).ok_or_else(|| {
                ManifestError::MissingField {
                    dir: manifest_dir.to_owned(),
                    field: "implementations".to_owned(),
                }
            })?;
        let mut names = BTreeSet::new();
        let specs = array
            .iter()
            .map(|table| {
                let name = Self::require_str(table, "name", manifest_dir)?.to_owned();
                if !names.insert(name.clone()) {
                    return Err(ManifestError::DuplicateImplementation {
                        id: id.as_str().to_owned(),
                        name,
                    });
                }
                let language =
                    LanguageKind::from_str(Self::require_str(table, "language", manifest_dir)?)?;
                let source = PathBuf::from(Self::require_str(table, "source", manifest_dir)?);
                let full_source = manifest_dir.join(&source);
                if !full_source.is_file() {
                    return Err(ManifestError::MissingSourceFile {
                        id: id.as_str().to_owned(),
                        path: full_source,
                    });
                }
                let role =
                    ImplementationRole::from_str(Self::require_str(table, "role", manifest_dir)?)?;
                let numeric_note =
                    table.get("numeric_note").and_then(Item::as_str).map(str::to_owned);
                let wasm_compatible =
                    table.get("wasm_compatible").and_then(Item::as_bool).unwrap_or(true);
                Ok(ImplementationSpec {
                    name,
                    language,
                    source,
                    role,
                    numeric_note,
                    wasm_compatible,
                })
            })
            .collect::<Result<Vec<_>, _>>()?;
        if !specs.iter().any(|spec| spec.language == LanguageKind::Zydeco) {
            return Err(ManifestError::MissingZydecoImplementation { id: id.as_str().to_owned() });
        }
        Ok(specs)
    }

    fn require_table<'a>(
        table: &'a Table, key: &str, manifest_dir: &Path,
    ) -> Result<&'a Table, ManifestError> {
        table.get(key).and_then(Item::as_table).ok_or_else(|| ManifestError::MissingField {
            dir: manifest_dir.to_owned(),
            field: key.to_owned(),
        })
    }

    fn require_str<'a>(
        table: &'a Table, key: &str, manifest_dir: &Path,
    ) -> Result<&'a str, ManifestError> {
        table.get(key).and_then(Item::as_str).ok_or_else(|| ManifestError::MissingField {
            dir: manifest_dir.to_owned(),
            field: key.to_owned(),
        })
    }
}

/// Discovered benchmark corpus ordered deterministically by [`WorkloadId`].
#[derive(Clone, Debug, Default)]
pub struct SuiteCatalog {
    workloads: BTreeMap<WorkloadId, WorkloadSpec>,
}

impl SuiteCatalog {
    pub fn discover(suites_root: &Path) -> Result<Self, ManifestError> {
        if !suites_root.is_dir() {
            return Err(ManifestError::SuitesRootMissing(suites_root.to_owned()));
        }
        let mut manifest_paths = WalkDir::new(suites_root)
            .into_iter()
            .filter_map(Result::ok)
            .filter(|entry| entry.file_type().is_file() && entry.file_name() == "bench.toml")
            .map(|entry| entry.into_path())
            .collect::<Vec<_>>();
        manifest_paths.sort();

        let mut workloads = BTreeMap::new();
        for manifest_path in manifest_paths {
            let dir = manifest_path.parent().expect("manifest file has parent directory");
            let text = std::fs::read_to_string(&manifest_path).map_err(|error| {
                ManifestError::ReadFailed {
                    path: manifest_path.clone(),
                    message: error.to_string(),
                }
            })?;
            let spec = WorkloadSpec::parse_toml(&text, dir)?;
            if workloads.insert(spec.id.clone(), spec.clone()).is_some() {
                return Err(ManifestError::DuplicateWorkloadId(spec.id.as_str().to_owned()));
            }
        }
        Ok(Self { workloads })
    }

    pub fn workloads(&self) -> impl Iterator<Item = &WorkloadSpec> {
        self.workloads.values()
    }

    pub fn select(
        &self, tier: Option<TierKind>, workload_filter: Option<&str>,
    ) -> Vec<&WorkloadSpec> {
        self.workloads
            .values()
            .filter(|spec| tier.is_none_or(|wanted| spec.tier == wanted))
            .filter(|spec| workload_filter.is_none_or(|substr| spec.id.as_str().contains(substr)))
            .collect()
    }
}

#[derive(Debug, Eq, Error, PartialEq)]
pub enum ManifestError {
    #[error("benchmark suites directory `{0}` does not exist")]
    SuitesRootMissing(PathBuf),
    #[error("failed to read `{path}`: {message}")]
    ReadFailed { path: PathBuf, message: String },
    #[error("invalid TOML in `{dir}`: {message}")]
    TomlSyntax { dir: PathBuf, message: String },
    #[error("missing or malformed field `{field}` in `{dir}`")]
    MissingField { dir: PathBuf, field: String },
    #[error("invalid workload id `{0}` (expected `<tier>/<kebab-name>`)")]
    InvalidWorkloadId(String),
    #[error("unknown benchmark tier `{0}`")]
    UnknownTier(String),
    #[error("workload id `{id}` must start with declared tier `{tier}/`")]
    TierPrefixMismatch { id: String, tier: TierKind },
    #[error("unknown scale profile `{0}`")]
    UnknownScale(String),
    #[error("workload `{id}` must define a `[scales.smoke]` profile")]
    MissingSmokeScale { id: String },
    #[error("unknown numeric contract `{0}`")]
    UnknownNumericContract(String),
    #[error("unknown implementation language `{0}`")]
    UnknownLanguage(String),
    #[error("unknown implementation role `{0}`")]
    UnknownRole(String),
    #[error("duplicate implementation `{name}` in workload `{id}`")]
    DuplicateImplementation { id: String, name: String },
    #[error("missing source file `{path}` referenced by workload `{id}`")]
    MissingSourceFile { id: String, path: PathBuf },
    #[error("workload `{id}` must include at least one `zydeco` implementation")]
    MissingZydecoImplementation { id: String },
    #[error("duplicate workload id `{0}` across benchmark suites")]
    DuplicateWorkloadId(String),
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn valid_manifest_parses_and_rejected_counterparts_fail_with_intended_errors() {
        let temp = tempfile::tempdir().unwrap();
        std::fs::write(temp.path().join("main.zy"), "-- stub\n").unwrap();
        std::fs::write(temp.path().join("main.hs"), "-- stub\n").unwrap();

        let valid = r#"
[workload]
id = "tail-control/even-odd"
tier = "tail-control"
summary = "Mutual tail recursion"
numeric_contract = "tagged-int63"

[scales.smoke]
args = ["100"]
expected_stdout = "1\n"

[[implementations]]
name = "zydeco"
language = "zydeco"
source = "main.zy"
role = "canonical"

[[implementations]]
name = "ghc"
language = "ghc"
source = "main.hs"
role = "canonical"
"#;
        let parsed = WorkloadSpec::parse_toml(valid, temp.path()).unwrap();
        assert_eq!(parsed.id.as_str(), "tail-control/even-odd");
        assert_eq!(parsed.tier, TierKind::TailControl);
        assert_eq!(parsed.implementations.len(), 2);

        // Rejected counterpart 1: tier prefix mismatch.
        let bad_prefix = valid.replace("tier = \"tail-control\"", "tier = \"data-gc\"");
        assert_eq!(
            WorkloadSpec::parse_toml(&bad_prefix, temp.path()),
            Err(ManifestError::TierPrefixMismatch {
                id: "tail-control/even-odd".to_owned(),
                tier: TierKind::DataGc,
            })
        );

        // Rejected counterpart 2: missing smoke scale.
        let no_smoke = valid.replace("[scales.smoke]", "[scales.standard]");
        assert_eq!(
            WorkloadSpec::parse_toml(&no_smoke, temp.path()),
            Err(ManifestError::MissingSmokeScale { id: "tail-control/even-odd".to_owned() })
        );

        // Rejected counterpart 3: missing source file.
        let missing_src = valid.replace("source = \"main.hs\"", "source = \"absent.hs\"");
        assert_eq!(
            WorkloadSpec::parse_toml(&missing_src, temp.path()),
            Err(ManifestError::MissingSourceFile {
                id: "tail-control/even-odd".to_owned(),
                path: temp.path().join("absent.hs"),
            })
        );

        // Rejected counterpart 4: no zydeco implementation.
        let no_zydeco = r#"
[workload]
id = "tail-control/even-odd"
tier = "tail-control"
summary = "Mutual tail recursion"
numeric_contract = "tagged-int63"

[scales.smoke]
args = ["100"]
expected_stdout = "1\n"

[[implementations]]
name = "ghc"
language = "ghc"
source = "main.hs"
role = "canonical"
"#;
        assert_eq!(
            WorkloadSpec::parse_toml(no_zydeco, temp.path()),
            Err(ManifestError::MissingZydecoImplementation {
                id: "tail-control/even-odd".to_owned(),
            })
        );
    }
}
