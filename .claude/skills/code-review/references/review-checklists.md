# Review checklists

Apply only the relevant buckets. Fidelity outranks all other layers; for model
code, use scientific-fidelity.md first. For numerical or shared behavior use
numerical-validation.md; for dispatchers and registries use model-selection.md;
for tests use testing-quality.md.

## API, validation and naming

- [ ] Public signatures, defaults, output names/types/units and behavior stable
      unless changes are explicitly approved; vectorized and safe in mutate().
- [ ] Length recycling and incompatible length errors are explicit; mixed-row
      data preserve alignment. Output follows the documented family convention
      (including documented list-column modes).
- [ ] NFI species codes and accepted variants use standard translation; model-
      specific jurisdiction/subregion and fallback policy is respected.
- [ ] User-facing validation uses appropriate assert helpers and cli/rlang errors;
      internal helpers may assume validated input. Check missing/nonfinite inputs.
- [ ] Naming, argument ordering, helper conventions and structure follow AGENTS.md.
- [ ] Registry IDs, engine names, predictor metadata and REFERENCES.bib keys match.

## Data, docs and tests

- [ ] CSV coefficients and keys verified against source; no unjustified embedded
      coefficients. Preprocessing includes the CSV and downstream schemas agree.
- [ ] sysdata.rda rebuilt through preprocess_data.R, with fresh R session; never
      hand-edited. Verify generated objects in isolation if needed.
- [ ] Roxygen describes actual inputs, units, outputs, applicability, warnings,
      citations and examples; generated man and NAMESPACE match source.
- [ ] NEWS has a single brief sentence when required; REFERENCES.bib and relevant
      vignettes updated. Never edit generated man files directly.
- [ ] Tests cover normal, boundary, invalid and vectorized cases; benchmark tiers
      and provenance clear. Snapshot changes justified, not blindly accepted.
- [ ] Target existing coverage goal for new models; justify genuinely unreachable
      code marked # nocov. Assess test effectiveness separately from coverage.

## General R quality and infrastructure

Use repository conventions, not generic style rules. Prioritize issues that
matter to scientific users: R vector recycling, row-changing joins, type
coercion, `NA` logic, unexpected global state, implicit dependencies, hidden I/O,
non-reproducible randomness, platform-specific behavior and memory blowups.
Favor readable equations and transparent domain logic over clever abstractions.
Flag repeated logic only when it increases maintenance or correctness risk.
Recommend performance work only with evidence or a realistic high-impact case;
benchmark representative inputs before claiming a speedup. Do not demand new
frameworks, dependencies, OOP, C++ rewrites or speculative optimization.

- [ ] Native pipe, tidyverse conventions and testthat 3e per repository guidance.
- [ ] No hardcoded absolute paths, unnecessary dependencies, or unexplained changes
      to DESCRIPTION. Light CI/tooling review unless specifically requested.
