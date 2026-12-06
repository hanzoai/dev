import { msg } from "gt-react";

export interface StarterRecommendation {
  readonly label: string;
  readonly prompt: string;
}

export const CHAT_RECOMMENDATIONS: ReadonlyArray<StarterRecommendation> = [
  {
    label: msg("Exoplanet spectroscopy"),
    prompt:
      "Walk me through analyzing JWST transmission spectra to detect biosignatures like methane and DMS on temperate exoplanets, including noise modeling and false-positive checks.",
  },
  {
    label: msg("CRISPR prime editing"),
    prompt:
      "Design a CRISPR prime-editing pegRNA strategy to correct a point mutation in a human gene, comparing PBS/RTT lengths, off-target risks, and validation assays.",
  },
  {
    label: msg("Quantum error correction"),
    prompt:
      "Compare surface-code logical qubits and qLDPC codes from first principles, with error thresholds and a worked syndrome-decoding example.",
  },
  {
    label: msg("Decentralized training"),
    prompt:
      "Compare DiLoCo, asynchronous gradient compression, and pipeline parallelism for training frontier AI models across geo-distributed consumer GPUs.",
  },
];

export const DEV_RECOMMENDATIONS: ReadonlyArray<StarterRecommendation> = [
  {
    label: msg("Review git diff"),
    prompt: "Review my latest changes and flag any risks, edge cases, or regressions.",
  },
  {
    label: msg("Fix failing tests"),
    prompt: "Run the test suite, diagnose any failures, and implement minimal verified fixes.",
  },
  {
    label: msg("Benchmark & profile"),
    prompt:
      "Profile the hottest path in this repo, design a reproducible microbenchmark, and optimize it.",
  },
  {
    label: msg("Research & prototype"),
    prompt:
      "Compare architectural trade-offs with citations and prototype the cleanest solution for ",
  },
];

/**
 * True when a starter chip prompt is an open-ended prefix (trailing whitespace or colon)
 * meant to seed and focus the composer rather than auto-submit a cut-off sentence.
 */
export function isIncompleteStarterPrompt(prompt: string): boolean {
  return /(?:\s|[:(\u2014-])$/.test(prompt);
}
