# jasp2rmarkdown 0.2.0

First publish since 2026-03-29 — this release carries ~38 commits of fixes
developed in the app repo since 0.1.1. Highlights:

## Numeric correctness

* **JASP missing values are read as NA, not 0.** Previously a missing cell
  became a literal zero and silently biased every downstream statistic — the
  worst failure mode a converter has. Regression-guarded.
* Bayesian correlation matches JASP's prior and emits Pearson r.
* Bayesian ANOVA/ANCOVA coerce `fixedFactors` to factor before `anovaBF`/`lmBF`,
  which otherwise silently fit the wrong model.
* Linear regression passes `modelTest = TRUE` so the omnibus model F-test
  matches JASP.
* RM-ANOVA: sphericity-corrected (GG/HF) rows, augmented sphericity and Simple
  Main Effects tables, Post Hoc Tests from JASP `postHocTerms`, gated marginal
  means.
* Meta-analysis: PET/PEESE regressions, selection models with one-sided
  p-cutoffs and FE/RE via `metafor`, RoBMA wrapped with a clearer fallback.

## Robustness

* Raw model-summary console output is fenced, fixing pandoc error 64 that
  aborted the render entirely. Regression-guarded.
* Invalid R identifiers are backtick-quoted in generated formulas.
* `jmv` tables flagged `visible=FALSE` are skipped (empty structural shells).
* Global knitr error hook in the generated setup chunk.

## Output

* Analysis tables render as real HTML (fixes Unicode box-drawing mojibake),
  with a floating TOC and code folding.

# jasp2rmarkdown 0.1.1

* Backtick-quote any generated variable name that is not a valid R identifier
  (cross-project rec R-0009, ported from STATA2Rmarkdown's `is_valid_r_ident()`):
  `q()` now also protects numeric-leading (`1abc`) and dot-digit (`.5`) names,
  not just names containing special characters, so they are never emitted as a
  broken bare identifier in a generated formula.
* Also includes earlier fixes since 0.1.0: read JASP missing values (`nan`) as
  `NA` rather than 0; fence raw model-summary console output to avoid pandoc
  error 64; match JASP's Bayesian-correlation prior and emit Pearson r;
  emit the repeated-measures Post Hoc Tests table from JASP `postHocTerms`.

# jasp2rmarkdown 0.1.0

* Initial release
* Extract data and analyses from .jasp files (ZIP archives with SQLite + JSON)
* Support for modern SQLite, legacy xdata.json, and CSV data formats
* Map 80+ JASP analysis functions to their R package equivalents
* Generate reproducible R Markdown reports with JASP compatibility patches
* Validated against JASP .jasp files from academic research
