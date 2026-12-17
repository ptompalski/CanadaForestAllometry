---
name: code-review
description: >-
  Independently review CanadaForestAllometry R code, model implementations,
  coefficients, registries, tests, diffs, pull requests, and release candidates.
  Prioritize scientific fidelity, numerical correctness, model applicability,
  reproducibility and API stability. Report findings with evidence; do not patch
  unless explicitly asked. Supports change review, model review, package audit,
  and release review.
---

# Review code in CanadaForestAllometry

Scientific fidelity outranks style. Review for plausible but silently incorrect
predictions, not merely whether code runs. Act as an independent reviewer with
expertise in R, forest biometrics and quantitative forestry.

## Stage 0 — Scope and context

Read `AGENTS.md`, `.codex_instructions` if present, and any applicable nested
instructions. For allometric models, consult the existing `add-allometric-model`
skill and its validation-tier guidance. Read relevant model specifications in
`data-raw/`, source documents in `sources/` if available, original reference
implementations, relevant tests, registry entries and documentation.

Select the mode implied by the request:

- **Change review (default when changes are available):** inspect the actual diff,
  including relevant staged, unstaged and new files, or the PR against its base.
  Trace dependencies and affected public functions. Distinguish newly introduced
  issues from pre-existing issues; mention the latter separately when material.
- **Model review:** audit the requested model(s) from published equations through
  coefficient ingestion, implementation, selection, tests and documentation.
- **Package audit:** inspect shared infrastructure first (validation, species
  translation, data preparation, registries and dispatchers), then review model
  families in manageable batches. Explicitly identify the files reviewed and
  those not reviewed; do not claim exhaustive coverage based on a sample.
- **Release review:** assess changed models and shared infrastructure, numeric
  regressions, public API, documentation, generated data and full package checks.

State scope and baseline (branch/commit or diff) and any constraints. If the base
is ambiguous, state the comparison used. Review only; do not modify tracked files,
regenerate accepted outputs, change tests, commit, or open PRs unless separately
requested. Use temporary files or an isolated worktree for experiments. Do not
revert or overwrite the user's changes.

For the default change review, inspect `git status --short`, `git diff`, and
`git diff --cached`, including relevant untracked files. If no working-tree
changes exist, compare `main...HEAD` or the stated base. For a PR, use its actual
base. State scope before proceeding; do not expand into an unsolicited audit.

## Stage 1 — Classify files and select references

| Bucket | Examples | Relevant references |
|---|---|---|
| Model engines | `vol_`, `si_`, `agb_`, `ytbh_`, `hd_`, conversion/growth functions | scientific-fidelity, numerical-validation, testing-quality |
| Shared helpers | Validation, species translation, lookups, recycling | review-checklists, numerical-validation, testing-quality |
| Registry / dispatcher | `vol()`, `hd()`, model metadata | model-selection, numerical-validation, testing-quality |
| Parameter data | CSVs, preprocessing, `sysdata.rda` | scientific-fidelity, review-checklists |
| Tests | testthat files, snapshots, benchmark generators | testing-quality, numerical-validation |
| Docs / infrastructure | Roxygen, NEWS, vignettes, CI, DESCRIPTION | review-checklists |

## Stage 2 — Review

Read [review-checklists.md](references/review-checklists.md) and apply only the
relevant layers. Load the specialized references when indicated by the scope:

- [scientific-fidelity.md](references/scientific-fidelity.md): independent source verification.
- [numerical-validation.md](references/numerical-validation.md): regressions, stability and plausibility.
- [model-selection.md](references/model-selection.md): registries, dispatch, applicability and fallbacks.
- [testing-quality.md](references/testing-quality.md): benchmark independence and test effectiveness.

For model and parameter changes, run the scientific fidelity pass first.

## Stage 3 — Verify

When the environment permits, begin with small independent reproductions and
relevant tests. For broader changes, run affected family tests, then the full
suite. For release or cross-cutting changes run a full package check. Examples
(from the repo root, with required tools installed):

```r
devtools::load_all()
devtools::test(filter = "<relevant-test-file-pattern>")
devtools::test()
devtools::check()
covr::package_coverage()
```

Use fresh sessions for baseline/candidate comparisons and after rebuilding
internal data. If a full check or coverage run is too expensive for a narrow
review, state that it was not run. Do not install dependencies, download private
sources, or alter environment settings without authorization when required.
Record actual commands and outcomes, including failures, warnings, skipped tests,
missing sources and missing runtimes. Never claim a test was run if it was not.
Distinguish pre-existing failures from new failures where evidence permits.

## Stage 4 — Report

Follow [severity-and-report.md](references/severity-and-report.md). Use Critical,
Major, Minor and Nit; cite concrete evidence and distinguish must-fix findings
from optional improvements and verification gaps. No patches unless requested.
