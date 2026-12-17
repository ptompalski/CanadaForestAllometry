# Model spec: `agb_xing2019`

Status: equations and coefficients reviewed and approved.

## Source

- **Citation:** Xing, D., Bergeron, J. A. C., Solarik, K. A., Tomm, B.,
  Macdonald, S. E., Spence, J. R., and He, F. 2019. Challenges in estimating
  forest biomass: use of allometric equations for three boreal tree species.
  Canadian Journal of Forest Research 49(12): 1613–1622.
  <https://doi.org/10.1139/cjfr-2019-0258>
- **BibTeX key:** `Xing2019`.
- **Documents:** `sources/biomass_equations/xing-et-al-2019-challenges-in-estimating-forest-biomass.pdf`
  and `xing-et-al-2019-supplement-{a,b}.docx` in the same directory.
- **Model family:** individual-tree biomass (`agb_`), with separately estimated
  or jointly fitted belowground biomass where available.

## Scope and applicability

The calibration trees were mature upland trees at the EMEND research site in
the Lower Boreal Highlands Natural Subregion of northwestern Alberta
(manuscript pp. 5–7). Supplement A, Table S1.1, gives occupied DBH classes and
mean heights, not exact species-specific minima and maxima. Classes and heights
are calibration context, not hard limits. The inventory threshold of 5 cm in
the stand-level comparison (manuscript p. 11) is not a calibration lower bound.

| Species | NFI code | Sampled trees | Occupied DBH classes span (cm) | Mean height (m) | Published fits |
| --- | --- | ---: | --- | ---: | --- |
| White spruce (*Picea glauca*) | `PICE.GLA` | 34 | 10–15 through 35–40 | 22.1 | Separate; additive aboveground; additive total |
| Trembling aspen (*Populus tremuloides*) | `POPU.TRE` | 34 | 15–20 through 35–40 | 24.4 | Separate; additive aboveground; additive total |
| Balsam poplar (*Populus balsamifera*) | `POPU.BAL` | 8 | 20–25 through 40–45 | 24.5 | Separate only |

Component sample sizes differ when measurements are missing. Balsam poplar
has only seven trees for belowground fits, and adding height did not improve
the balsam poplar aboveground fits as it did for the other species (manuscript
p. 13). Keep the published height coefficients when that form is selected,
including those not significant at 0.05; do not zero or swap them out.

Supplement A, Table S1.2, uses branch basal diameter to estimate biomass of
individual branches, twigs, and leaves during sampling. It is not a tree-level
DBH model and is outside the agreed prediction scope. The stand comparisons and
root-to-shoot ratio regressions are also outside this scope.

## Variables and units

| Symbol | Package name or meaning | Units | Locator |
| --- | --- | --- | --- |
| `D` | `DBH`, stem diameter at breast height | cm | Tables 1–2 |
| `H` | `height`, total tree height measured after felling | m | Manuscript p. 7; Table 2 |
| `B_i` | Oven-dry mass of stem, branches, foliage, or belowground component | kg/tree | Manuscript pp. 7–9; Tables 1–2 |
| `B_tot` | Sum of all included components: AGB when belowground is excluded; total tree biomass when included | kg/tree | Manuscript pp. 9, 11; Supplement B |
| `log(a)`, `b`, `c` | Log intercept, DBH exponent, height exponent | fitted for cm, m, kg | Tables 1–2 and S2.1–S2.4 |
| `SEE` | Residual standard error on the log scale; not a prediction coefficient | log scale | Manuscript p. 10; Tables 1–2 and S2.1–S2.4 |

Foliage includes leaves and current-year twigs. The paper's belowground
component was estimated from stumps and roots excavated within a 1 m radius
of the pith (manuscript pp. 8–9). Supplement B labels the corresponding
component `Root`; no separately fitted stump equation is tabulated.

## Published prediction equations

```text
Eq. 1 (DBH):          B_i = a * D^b
Eq. 2 (DBH + height): B_i = a * D^b * H^c

Table 1 / S2.1 / S2.3: log(B_i) = log(a) + b * log(D)
Table 2 / S2.2 / S2.4: log(B_i) = log(a) + b * log(D) + c * log(H)

B_aboveground = B_stem + B_branch + B_foliage
B_total       = B_aboveground + B_belowground  (where belowground is fitted)
```

Predict biomass from positive DBH, plus positive total height for the height
form; there is no inverse in scope. Use `a = exp(log_a)` (the natural-log
convention indicated by the correction-factor derivation on manuscript p. 10).
Do not apply `exp(SEE^2 / 2)` or any other bias correction: the authors report
uncorrected values (manuscript p. 10, lines 175–182).

| Fit | DBH | DBH + height | Component treatment |
| --- | --- | --- | --- |
| `separate` | Table 1 | Table 2 | Each component fitted on its own by log-linear regression. Sum predictions for AGB and total where appropriate. This is the main-paper approach. |
| `additive_aboveground` | Table S2.1 | Table S2.2 | Nonlinear seemingly unrelated regression (NSUR) with an aboveground total constraint. No belowground prediction; do not borrow one from another fit to form a total. |
| `additive_total` | Table S2.3 | Table S2.4 | NSUR with a whole-tree total constraint. Use all component coefficients from this fit, including its own aboveground coefficients. |

## Parameters

See [Xing2019_parameters.csv](Xing2019_parameters.csv): 52 rows, one per
species, fit, predictor form, and component. Each row gives the source page
and table; `species_scientific` and `source_component` locate the row in
that table, and `log_a`, `b`, and `c` match its coefficient columns. `c` is
blank for equations without height. `see` and `n` are retained as diagnostics,
not prediction inputs.

Main Tables 1–2 were read from 300-dpi renders of manuscript pp. 27–28
(PDF pp. 28–29). Supplement B Tables S2.1–S2.4 were rendered from the
original Word table cells (S2.1–S2.2 on the first page, S2.3–S2.4 on the second).
No coefficient cells are flagged as illegible. Confirm the natural-log
interpretation and the mapping of `Root` to the belowground component at review.

## Benchmark plan

- **No source benchmark.** Figures 2–3 compare measured biomass to predictions
  made using leave-one-out refits; they do not supply paired predictors and
  predictions from the full-data coefficients. Main Tables 3–4 use aggregated
  stand estimates without the underlying inventory inputs. Tables S1.3, S1.4,
  and S2.5 supply error summaries, not tree-level prediction benchmarks.
- **Tier 2 (plausibility):** Compare AGB with `agb_lambert_ung()` using
  `dbh` and `dbh_height` for all overlapping species. Use representative
  DBH–height pairs in the occupied classes and around the reported mean
  heights; report signed absolute and relative differences by species,
  fit, form, and size. Compare stem to wood plus bark and compare branches
  and foliage separately as context for any AGB differences. The paper
  itself reports species- and predictor-dependent differences (Figure 2
  and Table S1.3), so close agreement is not a fidelity requirement.
  The [comparison grid](../tmp/agb_xing2019_comparison_values.csv) records
  the regional and national predictions and their signed differences.
- For belowground biomass, check positive predictions, monotonic increase
  with DBH at fixed positive height, and the sum of components where total
  biomass is defined. The national AGB comparator does not predict roots;
  neither these structural checks nor the AGB comparison establish fidelity.
