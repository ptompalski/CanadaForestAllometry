# Testing quality

Inspect test assertions and the provenance of expected values. Classify evidence:

1. **Fidelity benchmark:** a published worked example, independently calculated
   value or external reference implementation with known provenance and precision.
2. **Regression:** a verified baseline for detecting unintended output changes;
   does not establish that the baseline is scientifically correct.
3. **Plausibility:** domain-aware properties, ranges and comparisons against
   other models. Cannot establish source fidelity.
4. **Structural:** output shape, inputs, warnings, errors and API behavior.

Find circular tests (expected values computed by the same function or shared
faulty logic), tests asserting only positivity or type when numerical accuracy
matters, missing edge cases, excessive tolerances, and skipped branches. Check
whether benchmarks actually exercise the relevant coefficient groups, variants,
thresholds, and selection paths. Confirm that a regression test would fail for
its intended bug when feasible using a temporary copy or the previous version.
Target the existing 100% coverage goal for new model functions/helpers, but never
confuse coverage with correctness. Treat coverage gaps by risk, not just count.
Avoid demanding arbitrary tests solely to increase coverage.

For further R-specific guidance: https://r-pkgs.org/testing-design.html and
https://r-pkgs.org/testing-advanced.html.
