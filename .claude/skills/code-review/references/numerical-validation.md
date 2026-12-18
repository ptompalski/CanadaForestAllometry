# Numerical validation and regressions

Construct small, deterministic, reproducible examples for high-risk paths.
Select representative and boundary inputs within the source domain, and inspect
out-of-domain behavior separately. Check, as applicable:

- Zero, negative, NA, NaN, Inf, empty vectors, extreme valid inputs, and values
  immediately around thresholds; divisions by zero, undefined logs/powers,
  overflow/underflow, cancellation and solver/integration tolerance.
- Finite, biologically plausible results; response curves, expected monotonicity
  under fixed covariates, expected continuity, nonnegative values, volume and
  biomass component relationships, site-index/height round trips. Apply only
  properties justified by the actual formulation and domain; do not enforce
  monotonicity or additivity indiscriminately.
- Scalar inputs vs equivalent vector inputs, length-one recycling, incompatible
  lengths, mixed species/jurisdictions, reordered rows, repeated rows, and NA
  positions. Check output row alignment, especially after joins and dispatch.
- Compare before/after predictions for refactors or shared changes using the same
  inputs and package versions in separate clean R sessions where possible.
  Report absolute and relative differences, affected strata, and worst cases.
  Near zero, favor absolute errors; choose tolerances based on reference precision
  and numerical methods, not a threshold widened to hide a discrepancy.
- Compare independent implementations/published benchmarks where available;
  compare similar same-family models for overlapping species/regions as a
  plausibility diagnostic, never as proof of fidelity or a requirement to agree.

Do not mask invalid predictions by silently clipping, coercing, suppressing
warnings or substituting defaults unless the documented model/API warrants it.

### Regression procedure

Record the exact baseline and candidate commit/worktree, R version and relevant
dependencies. Use separate R processes and identical deterministic input grids.
Include representative species, regions, model variants and realistic boundary
cases; include NA and unsupported cases separately. For shared changes, trace
all affected models, not only those directly edited. Compare output names, types,
row order, missingness, warnings/errors, selected model IDs and predictions.
Use model-appropriate absolute and relative tolerances, explain their rationale,
and report counts, maximum absolute/relative differences and representative worst
cases. Treat intended behavior changes separately from regressions. Preserve
existing fixtures; do not regenerate them from the candidate to make tests pass.
Use temporary scripts or worktrees and retain commands/input definitions in the
report so the comparison can be reproduced.
