//! Non-parametric summary statistics, geometric means, and bootstrap confidence intervals.

use serde::{Deserialize, Serialize};

/// Summary statistics computed over a nonempty sample vector.
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
pub struct DistributionSummary {
    pub count: usize,
    pub min: f64,
    pub q1: f64,
    pub median: f64,
    pub q3: f64,
    pub iqr: f64,
    pub mad: f64,
    pub mean: f64,
    pub max: f64,
}

impl DistributionSummary {
    pub fn from_samples(samples: &[f64]) -> Option<Self> {
        if samples.is_empty() || samples.iter().any(|value| !value.is_finite()) {
            return None;
        }
        let mut sorted = samples.to_vec();
        sorted.sort_by(f64::total_cmp);

        let count = sorted.len();
        let min = sorted[0];
        let max = sorted[count - 1];
        let q1 = Self::quantile_sorted(&sorted, 0.25);
        let median = Self::quantile_sorted(&sorted, 0.50);
        let q3 = Self::quantile_sorted(&sorted, 0.75);
        let iqr = q3 - q1;

        let mut abs_deviations =
            sorted.iter().map(|value| (value - median).abs()).collect::<Vec<_>>();
        abs_deviations.sort_by(f64::total_cmp);
        let mad = Self::quantile_sorted(&abs_deviations, 0.50);
        let mean = sorted.iter().copied().sum::<f64>() / count as f64;

        Some(Self { count, min, q1, median, q3, iqr, mad, mean, max })
    }

    fn quantile_sorted(sorted: &[f64], probability: f64) -> f64 {
        debug_assert!(!sorted.is_empty());
        if sorted.len() == 1 {
            return sorted[0];
        }
        let position = probability.clamp(0.0, 1.0) * (sorted.len() - 1) as f64;
        let lower = position.floor() as usize;
        let upper = position.ceil() as usize;
        if lower == upper {
            sorted[lower]
        } else {
            let weight = position - lower as f64;
            sorted[lower] * (1.0 - weight) + sorted[upper] * weight
        }
    }
}

/// Ratio `candidate / baseline` of sample medians with deterministic 95% percentile bootstrap CI.
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
pub struct ComparisonRatio {
    pub ratio_median: f64,
    pub ci95_low: f64,
    pub ci95_high: f64,
}

impl ComparisonRatio {
    const BOOTSTRAP_ITERATIONS: usize = 2_000;
    const SEED: u64 = 0x9E37_79B9_7F4A_7C15;

    pub fn between(candidate: &[f64], baseline: &[f64]) -> Option<Self> {
        let cand_summary = DistributionSummary::from_samples(candidate)?;
        let base_summary = DistributionSummary::from_samples(baseline)?;
        if base_summary.median <= 0.0 || cand_summary.median < 0.0 {
            return None;
        }
        let ratio_median = cand_summary.median / base_summary.median;
        if candidate.len() < 2 || baseline.len() < 2 {
            return Some(Self { ratio_median, ci95_low: ratio_median, ci95_high: ratio_median });
        }

        let mut rng = Xorshift64(Self::SEED);
        let mut scratch_cand = vec![0.0; candidate.len()];
        let mut scratch_base = vec![0.0; baseline.len()];
        let mut ratios = Vec::with_capacity(Self::BOOTSTRAP_ITERATIONS);

        for _ in 0..Self::BOOTSTRAP_ITERATIONS {
            Self::resample_sorted(candidate, &mut scratch_cand, &mut rng);
            Self::resample_sorted(baseline, &mut scratch_base, &mut rng);
            let med_c = DistributionSummary::quantile_sorted(&scratch_cand, 0.50);
            let med_b = DistributionSummary::quantile_sorted(&scratch_base, 0.50);
            if med_b > 0.0 {
                ratios.push(med_c / med_b);
            }
        }
        if ratios.is_empty() {
            return None;
        }
        ratios.sort_by(f64::total_cmp);
        let ci95_low = DistributionSummary::quantile_sorted(&ratios, 0.025);
        let ci95_high = DistributionSummary::quantile_sorted(&ratios, 0.975);
        Some(Self { ratio_median, ci95_low, ci95_high })
    }

    fn resample_sorted(source: &[f64], out: &mut [f64], rng: &mut Xorshift64) {
        for slot in out.iter_mut() {
            *slot = source[rng.next_index(source.len())];
        }
        out.sort_by(f64::total_cmp);
    }
}

/// Geometric mean utility over strictly positive ratios or durations.
pub struct GeometricMean;

impl GeometricMean {
    pub fn compute(values: &[f64]) -> Option<f64> {
        if values.is_empty() || values.iter().any(|&val| !val.is_finite() || val <= 0.0) {
            return None;
        }
        let log_mean = values.iter().map(|val| val.ln()).sum::<f64>() / values.len() as f64;
        Some(log_mean.exp())
    }
}

struct Xorshift64(u64);

impl Xorshift64 {
    fn next_u64(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        self.0 = x;
        x
    }

    fn next_index(&mut self, len: usize) -> usize {
        (self.next_u64() as usize) % len
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn summary_bootstrap_and_geomean_handle_valid_and_degenerate_inputs() {
        let samples = [10.0, 12.0, 11.0, 13.0, 100.0];
        let summary = DistributionSummary::from_samples(&samples).unwrap();
        assert_eq!(summary.count, 5);
        assert_eq!(summary.min, 10.0);
        assert_eq!(summary.median, 12.0);
        assert_eq!(summary.iqr, 2.0);
        assert_eq!(summary.mad, 1.0);
        assert_eq!(DistributionSummary::from_samples(&[]), None);
        assert_eq!(DistributionSummary::from_samples(&[f64::NAN]), None);

        let fast = [10.0, 10.2, 9.9, 10.1, 10.0, 10.05];
        let slow = [20.0, 20.4, 19.8, 20.2, 20.0, 20.1];
        let ratio = ComparisonRatio::between(&fast, &slow).unwrap();
        assert!((ratio.ratio_median - 0.5).abs() < 0.02);
        assert!(ratio.ci95_low < ratio.ci95_high);
        assert!(ratio.ci95_high < 0.55);
        assert_eq!(ComparisonRatio::between(&fast, &[0.0, 0.0]), None);

        let geomean = GeometricMean::compute(&[0.5, 2.0, 1.0]).unwrap();
        assert!((geomean - 1.0).abs() < 1e-12);
        assert_eq!(GeometricMean::compute(&[1.0, 0.0]), None);
    }
}
