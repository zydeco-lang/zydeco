//! Collector and stack runtime telemetry parsers shared across Zydeco, GHC, and OCaml runs.

use std::{collections::BTreeMap, path::Path};

use serde::{Deserialize, Serialize};
use thiserror::Error;

/// Normalized garbage-collector and control-stack telemetry for one benchmark execution.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize, Deserialize)]
pub struct RuntimeTelemetry {
    pub allocated_bytes: Option<u64>,
    pub copied_bytes: Option<u64>,
    pub collections: Option<u64>,
    pub live_bytes: Option<u64>,
    pub peak_heap_bytes: Option<u64>,
    pub sps_capacity_words: Option<usize>,
    pub sps_grows: Option<u64>,
}

/// Format emitted by a prepared executable's exit telemetry hook.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TelemetryFormat {
    ZydecoJson,
    GhcMachineReadable,
    OcamlKeyValue,
}

#[derive(Deserialize)]
struct ZydecoRawMetrics {
    allocated_bytes: u64,
    copied_bytes: u64,
    collections: u64,
    live_bytes: u64,
    peak_semispace_bytes: u64,
    sps_capacity_words: usize,
    sps_grows: u64,
}

impl RuntimeTelemetry {
    pub fn read_file(path: &Path, format: TelemetryFormat) -> Result<Self, TelemetryError> {
        let text = std::fs::read_to_string(path).map_err(|err| TelemetryError::ReadFailed {
            path: path.display().to_string(),
            message: err.to_string(),
        })?;
        Self::parse_str(&text, format)
    }

    pub fn parse_str(text: &str, format: TelemetryFormat) -> Result<Self, TelemetryError> {
        match format {
            | TelemetryFormat::ZydecoJson => Self::parse_zydeco_json(text),
            | TelemetryFormat::GhcMachineReadable => Self::parse_ghc_rts(text),
            | TelemetryFormat::OcamlKeyValue => Self::parse_ocaml_kv(text),
        }
    }

    fn parse_zydeco_json(text: &str) -> Result<Self, TelemetryError> {
        let raw: ZydecoRawMetrics = serde_json::from_str(text)
            .map_err(|err| TelemetryError::MalformedPayload(err.to_string()))?;
        Ok(Self {
            allocated_bytes: Some(raw.allocated_bytes),
            copied_bytes: Some(raw.copied_bytes),
            collections: Some(raw.collections),
            live_bytes: Some(raw.live_bytes),
            peak_heap_bytes: Some(raw.peak_semispace_bytes),
            sps_capacity_words: Some(raw.sps_capacity_words),
            sps_grows: Some(raw.sps_grows),
        })
    }

    /// Parses GHC's `+RTS -t<file> --machine-readable -RTS` association list ` [("k", "v"), ...]`.
    fn parse_ghc_rts(text: &str) -> Result<Self, TelemetryError> {
        let mut fields = BTreeMap::new();
        for line in text.lines() {
            let trimmed =
                line.trim_matches(|ch: char| ch.is_whitespace() || matches!(ch, '[' | ']' | ','));
            let Some(inner) = trimmed.strip_prefix('(').and_then(|s| s.strip_suffix(')')) else {
                continue;
            };
            let Some((raw_key, raw_val)) = inner.split_once(',') else {
                continue;
            };
            let key = raw_key.trim().trim_matches('"');
            let val = raw_val.trim().trim_matches('"');
            fields.insert(key.to_owned(), val.to_owned());
        }
        if fields.is_empty() {
            return Err(TelemetryError::MalformedPayload(
                "GHC machine-readable stats contained no `(key, value)` entries".to_owned(),
            ));
        }
        let get_u64 = |key: &str| fields.get(key).and_then(|val| val.parse::<u64>().ok());
        let allocated_bytes = get_u64("bytes allocated");
        if allocated_bytes.is_none() {
            return Err(TelemetryError::MalformedPayload(
                "GHC stats missing `bytes allocated`".to_owned(),
            ));
        }
        Ok(Self {
            allocated_bytes,
            copied_bytes: get_u64("bytes copied"),
            collections: get_u64("num_GCs"),
            live_bytes: None,
            peak_heap_bytes: get_u64("max_bytes_used"),
            sps_capacity_words: None,
            sps_grows: None,
        })
    }

    /// Parses `key=value` lines emitted by our OCaml `Gc.quick_stat` exit epilogue.
    fn parse_ocaml_kv(text: &str) -> Result<Self, TelemetryError> {
        let mut fields = BTreeMap::new();
        for line in text.lines() {
            if let Some((key, value)) = line.trim().split_once('=') {
                fields.insert(key.trim().to_owned(), value.trim().to_owned());
            }
        }
        let minor_words =
            fields.get("minor_words").and_then(|v| v.parse::<f64>().ok()).ok_or_else(|| {
                TelemetryError::MalformedPayload("OCaml stats missing `minor_words`".to_owned())
            })?;
        let major_words =
            fields.get("major_words").and_then(|v| v.parse::<f64>().ok()).unwrap_or(0.0);
        let promoted_words =
            fields.get("promoted_words").and_then(|v| v.parse::<f64>().ok()).unwrap_or(0.0);
        let minor_gcs =
            fields.get("minor_collections").and_then(|v| v.parse::<u64>().ok()).unwrap_or(0);
        let major_gcs =
            fields.get("major_collections").and_then(|v| v.parse::<u64>().ok()).unwrap_or(0);
        let top_heap_words = fields.get("top_heap_words").and_then(|v| v.parse::<u64>().ok());

        let total_words = (minor_words + major_words - promoted_words).max(0.0);
        Ok(Self {
            allocated_bytes: Some((total_words * 8.0).round() as u64),
            copied_bytes: Some((promoted_words.max(0.0) * 8.0).round() as u64),
            collections: Some(minor_gcs + major_gcs),
            live_bytes: None,
            peak_heap_bytes: top_heap_words.map(|words| words.saturating_mul(8)),
            sps_capacity_words: None,
            sps_grows: None,
        })
    }
}

#[derive(Debug, Eq, Error, PartialEq)]
pub enum TelemetryError {
    #[error("failed reading telemetry `{path}`: {message}")]
    ReadFailed { path: String, message: String },
    #[error("malformed runtime telemetry: {0}")]
    MalformedPayload(String),
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_zydeco_ghc_and_ocaml_telemetry_and_rejects_malformed_inputs() {
        let zydeco = r#"{"allocated_bytes":4096,"copied_bytes":512,"collections":3,"live_bytes":256,"peak_semispace_bytes":65536,"sps_capacity_words":1024,"sps_grows":0}"#;
        let parsed_zy = RuntimeTelemetry::parse_str(zydeco, TelemetryFormat::ZydecoJson).unwrap();
        assert_eq!(parsed_zy.allocated_bytes, Some(4096));
        assert_eq!(parsed_zy.collections, Some(3));
        assert_eq!(parsed_zy.sps_capacity_words, Some(1024));
        assert!(RuntimeTelemetry::parse_str("{bad", TelemetryFormat::ZydecoJson).is_err());

        let ghc = r#" [("bytes allocated", "128000")
 ,("num_GCs", "4")
 ,("max_bytes_used", "44000")
 ,("bytes copied", "16000")
 ]"#;
        let parsed_ghc =
            RuntimeTelemetry::parse_str(ghc, TelemetryFormat::GhcMachineReadable).unwrap();
        assert_eq!(parsed_ghc.allocated_bytes, Some(128_000));
        assert_eq!(parsed_ghc.copied_bytes, Some(16_000));
        assert_eq!(parsed_ghc.collections, Some(4));
        assert_eq!(parsed_ghc.peak_heap_bytes, Some(44_000));
        assert!(RuntimeTelemetry::parse_str("[]", TelemetryFormat::GhcMachineReadable).is_err());

        let ocaml = "minor_words=1000.0\nmajor_words=250.0\npromoted_words=200.0\nminor_collections=5\nmajor_collections=1\ntop_heap_words=65536\n";
        let parsed_ml = RuntimeTelemetry::parse_str(ocaml, TelemetryFormat::OcamlKeyValue).unwrap();
        assert_eq!(parsed_ml.allocated_bytes, Some(1050 * 8));
        assert_eq!(parsed_ml.copied_bytes, Some(200 * 8));
        assert_eq!(parsed_ml.collections, Some(6));
        assert!(RuntimeTelemetry::parse_str("foo=1", TelemetryFormat::OcamlKeyValue).is_err());
    }
}
