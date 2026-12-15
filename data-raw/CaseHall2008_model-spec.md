# Model spec: `agb_casehall2008`

Human-reviewed extraction for the implemented regional total-AGB model.

## Source

- **Citation:** Case, B. S., and Hall, R. J. (2008). Assessing prediction
  errors of generalized tree biomass and volume equations for the boreal
  forest region of west-central Canada. *Canadian Journal of Forest Research*,
  38, 878–889. <https://doi.org/10.1139/X07-212>
- **BibTeX key:** `CaseHall2008`.
- **Original:** `sources/Case and Hall - 2008 - Assessing prediction errors of generalized tree biomass and volume equations for the boreal forest r.pdf`.
- **Erratum:** Vol. 38, p. 1701, <https://doi.org/10.1139/X08-906>, checked in
  `sources/biomass_equations/case-hall-2008-erratum-assessing-prediction-errors-of-generalized-tree-biomass-and-volume-equations-for-the-boreal.pdf`.
  It restores only Figure 2's panel labels: (a) local, (b) regional,
  (c) national. It does not revise Tables 1 or 2 or the back-transformation.
- **Family:** Aboveground biomass (`agb`).

## Scope and input ranges

- Only the 10 generalized regional total-AGB fits in Table 2, one fit per
  species pooled across sites. The study covers the boreal region of
  west-central Canada; Methods (p. 881) lists the Boreal Cordillera, Boreal
  Plain, Boreal Shield, and Taiga Plains. There are no separate ecozone
  coefficients. The local fits, national models, volume fits, and component
  predictions are out of scope.
- `DBH_min` and `DBH_max` in the candidate CSV are the observed per-species
  endpoints in Table 1's **DBH (cm), Range** column (p. 881), from the data
  used to fit the models (1,736 trees at 119 sites). They identify
  extrapolation, not author-stated hard prediction limits. The log model
  requires positive DBH.

## Variables and equation

| Symbol | Meaning | Units |
|---|---|---|
| `DBH` | Individual-tree diameter at breast height | cm |
| `Y` | Total aboveground dry biomass, summed from stem, bark, branch, and foliage measurements | kg/tree |
| `b0`, `b1` | Species-specific intercept and slope on the natural-log scale | dimensionless |
| `CF` | Tabulated bias correction factor | dimensionless |

Equation [1] and Table 2 (p. 882), for forward prediction only:

```text
ln(Y) = b0 + b1 * ln(DBH)
Y_hat = CF * exp(b0 + b1 * ln(DBH))
```

The first line is the published fitted form. The second is the agreed
back-transformation interpretation: use the **printed** CF once as a
multiplier on the kg scale (equivalently, add `ln(CF)` before exponentiating).
Do not add CF directly to the log prediction, exponentiate it again, or
derive a correction from SEE, which is on the original scale.

**Source ambiguity:** The methods and Table 2 note b describe half the
log-scale residual variance without explicitly distinguishing it from
the tabulated factor. Under the cited Baskerville correction, the factor
is `exp(residual_variance / 2)`. Treating the printed white-spruce CF as
half-variance would imply a mean prediction of at least 226.0 kg: the
fitted power function is convex, so its value at the mean DBH (18.1 cm)
is a lower bound on the mean prediction. Against Table 1's measured mean
of 156.6 kg, even that lower bound gives a mean error of 69.4 kg, exceeding
the 35.9 kg SEE reported in Table 2. This supports the multiplier
interpretation; the paper and erratum do not explicitly confirm it with
a worked prediction.

## Parameters and provenance

Parameter file: [`CaseHall2008_parameters.csv`](CaseHall2008_parameters.csv).
Each row's source species label identifies the row in both tables.
`b0`, `b1`, and `cf` are from the identically labelled columns in the
**Biomass** block of Table 2 (p. 882); both DBH endpoints are from
Table 1 (p. 881). Both tables were read from 300-dpi renderings of the original
PDF (PDF pages 5 and 4, respectively), without OCR. No numeric cells are flagged
as illegible.

| Source label | Source taxon | Package NFI code |
|---|---|---|
| White spruce | *Picea glauca* | `PICE.GLA` |
| Black spruce | *Picea mariana* | `PICE.MAR` |
| Lodgepole pine | *Pinus contorta* var. *latifolia* | `PINU.CON.LAT` |
| Jack pine | *Pinus banksiana* | `PINU.BAN` |
| Tamarack | *Larix laricina* | `LARI.LAR` |
| Alpine fir | *Abies lasiocarpa* | `ABIE.LAS` |
| Balsam fir | *Abies balsamea* | `ABIE.BAL` |
| Trembling aspen | *Populus tremuloides* | `POPU.TRE` |
| Balsam poplar | *Populus balsamifera* | `POPU.BAL` |
| White birch | *Betula papyrifera* | `BETU.PAP` |

The lodgepole pine row uses the variety-level code available in the package
dictionary. The source does not establish coverage for other varieties.

## Benchmark plan

- **Tier 1: no source benchmark.** Table 3 and Figure 3 summarize
  cross-validation error and bias, not individual-tree predictions from the
  full-data fits in Table 2. Table 1 lists sample statistics, not predictions.
- **Tier 2: plausibility only.** Compare against `agb_lambert_ung()` with
  `variant = "dbh"` (`Btotal`), the package implementation of the national
  DBH-only Lambert equations used as a comparator in the original paper.
  Compare matching taxa across a shared in-range DBH grid, using `PINU.CON`
  on the Lambert side only for `PINU.CON.LAT`. Check that predictions
  are positive, increase with DBH, and are of comparable magnitude. Report
  the direction and size of discrepancies by species and DBH rather than
  treating model agreement as proof of fidelity.
- **Observed comparison:** Across five DBHs per species, Case & Hall estimates
  ranged from 44.5% lower (white spruce at 2.0 cm) to 53.9% higher (balsam
  poplar at 39.0 cm). White spruce, white birch, jack pine, and trembling
  aspen were lower throughout the grid; balsam poplar was higher throughout.
  The remaining species crossed the national estimates within the grid.
  See [`agb_casehall2008_comparison_values.csv`](../tmp/agb_casehall2008_comparison_values.csv)
  for all 50 comparisons.
