# Severity and report format

Use the existing severity vocabulary. Classify by demonstrated impact, not just
which file was changed. A scientific limitation is not automatically a defect.

| Severity | Use for |
|---|---|
| Critical | Severe or pervasive wrong predictions, corrupted coefficient data, consequential source-fidelity violation, or release-blocking API break. Hand-edited generated data/docs remain Critical under repository guardrails. |
| Major | Material wrong outputs or selection, silent misuse, public API/return-type change (at least Major unless approved), missing essential validation or independent benchmark where available. |
| Minor | Localized defect, incomplete docs, missing tests or references, meaningful maintenance risk. |
| Nit | Concrete low-impact style or wording issues; omit cosmetic preferences with no benefit. |

When uncertain about severity explain why; uncertainty about existence belongs in
verification gaps, not confirmed findings. Prioritize must-fix issues based on
scientific/user impact and scope. Avoid repeating the same root cause.

## Report

1. **Scope and verdict**: mode, baseline, files/models reviewed, constraints;
   changes required / acceptable with caveats / no blocking findings within
   scope / inconclusive due to missing evidence.
2. **Findings**: grouped Critical → Major → Minor → Nit; omit empty sections.
   Each includes file:line, problem, evidence (source table/page/equation or
   reproducible input/output), scientific/user impact, proposed fix and a
   regression test where appropriate. Keep concise for small changes.
3. **Verification performed**: commands and actual outcomes; benchmark provenance
   and evidence tier; numeric comparison scope, tolerances and differences.
4. **Verification gaps and limitations**: unavailable original sources, missing
   runtime, skipped checks, ambiguous source details, inherent model limitations,
   and material pre-existing issues outside the requested change set. Never
   imply that passing tests establishes source fidelity or exhaustive correctness.
5. **Summary**: severity counts, must-fix vs consider, and next steps. Do not
   include patches unless requested. If no findings, state this explicitly.
