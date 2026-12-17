# Model spec: `agb_ker1980`

## Source

- **Citation:** Ker, M. F. (1980). *Tree biomass equations for ten major species
  in Cumberland County, Nova Scotia*. Canadian Forestry Service, Maritimes
  Forest Research Centre, Fredericton, New Brunswick. Information Report M-X-108.
- **BibTeX key:** `Ker1980b`, following the local source identifier.
- **PDF:** `sources/biomass_equations/Ker-1980b-M-X-108.pdf`.
- **Model family:** aboveground biomass (`agb`).

## Scope and applicability

These are individual-tree models fitted in Cumberland County, Nova Scotia, not
province-wide or national fits. The ranges below are observed sample DBH ranges,
not independent validation limits. Predictions outside them are extrapolations.
No height, crown measurements, or age are needed for the selected DBH-only fits.

| Table | Printed / PDF page | Source species | Scientific name (p. 1) | NFI code | Sample DBH (cm) |
|---|---|---|---|---|---|
| 1 | 9 / 13 | Balsam fir | *Abies balsamea* | `ABIE.BAL` | 1.5–32.1 |
| 2 | 10 / 14 | White spruce | *Picea glauca* | `PICE.GLA` | 2.1–32.3 |
| 3 | 11 / 15 | Black spruce | *Picea mariana* | `PICE.MAR` | 1.6–33.8 |
| 4 | 12 / 16 | Jack pine | *Pinus banksiana* | `PINU.BAN` | 2.5–33.9 |
| 5 | 13 / 17 | Red pine | *Pinus resinosa* | `PINU.RES` | 2.3–34.3 |
| 6 | 14 / 18 | Larch | *Larix laricina* | `LARI.LAR` | 2.0–30.7 |
| 7 | 15 / 19 | Red maple | *Acer rubrum* | `ACER.RUB` | 1.1–29.6 |
| 8 | 16 / 20 | White birch | *Betula papyrifera* | `BETU.PAP` | 2.7–32.8 |
| 9 | 17 / 21 | Aspen | *Populus tremuloides* | `POPU.TRE` | 1.8–33.3 |
| 10 | 18 / 22 | Grey birch | *Betula populifolia* | `BETU.POP` | 1.1–22.7 |

**Source label to verify:** Table 8's printed “white spruce” is crossed out and
corrected by hand to “birch” in the supplied scan. White spruce has its own fit
in Table 2, and the species list (p. 1) identifies white birch as
*Betula papyrifera*. Table 8 is mapped to `BETU.PAP`, not `PICE.GLA`.

## Variables and model form

| Symbol | Meaning | Units |
|---|---|---|
| `D` (`DBH`) | Tree diameter outside bark at 1.3 m above ground (pp. 1, 3) | cm |
| `W` | Oven-dry or fresh weight of the modeled component | kg per tree |
| `W*` | Weight estimate after applying the published log-scale correction | kg per tree |
| `b0`, `b1` | Log-scale intercept and coefficient of `ln D` | fitted on the stated units |
| `c` | Multiplicative correction factor | dimensionless |

The DBH-only form in Tables 1–10 and the back-transformation on p. 4
(PDF p. 8) are:

```text
ln W = b0 + b1 ln D
W*   = c · exp(b0 + b1 ln D)
```

`ln` is the natural logarithm; `D` must be positive. The direction is DBH to
weight. Use the independent published fits for stem, crown, and total rather
than summing or rescaling the component predictions; the fits need not add up
exactly.

- **Oven-dry:** stem wood, stem bark, whole stem, branches, foliage, whole crown
  (branches plus foliage), and total aboveground.
- **Fresh:** stem wood, stem bark, whole stem, whole crown, and total aboveground.
  No separate fresh branch or foliage equations were published.
- **Out of scope:** two-predictor regressions (no separate `c` values are
  tabulated for them) and the subsampling equations used to construct the
  calibration data. Do not infer missing equations or borrow correction factors.

## Parameters

[`Ker1980b_agb_parameters.csv`](Ker1980b_agb_parameters.csv) contains 120
parameter sets (7 oven-dry and 5 fresh per species). The locator for each value
is `table`, `page` (printed), `pdf_page`, and the `weight_basis` / `component`
row. `stem_wood`, `stem_bark`, `stem`, `branches`, `foliage`, `crown`, and
`total` correspond to Stem wood, Stem bark, Stem, Branches, Foliage, Crown, and
Total (a.g.), respectively. `b0` and `b1` are the intercept and `ln D` term
under Equation on the DBH-only line; `c` is from column `c` on that same
line. The DBH bounds come from each table caption.

All ten tables were rendered at 300 dpi for visual transcription; crops are
available locally under `tmp/Ker1980b_table_pdf-13.png` through
`tmp/Ker1980b_table_pdf-22.png` (numbers are PDF pages). No numeric coefficients
were left unresolved; verify the Table 8 species-label correction during review.

## Validation

- **Limited source fidelity check:** p. 6 (PDF p. 10) reports balsam-fir crown
  shares of 45% at 5 cm DBH and 24% at 25 cm. Check corrected oven-dry crown
  divided by corrected oven-dry total, to the nearest percentage point. This
  is a check of the ratio, not independent validation of absolute kg or of
  every equation.
- **No source benchmark for absolute kg:** Tables 11, 18, and 19 and Figure 1
  summarize sample averages or shares; they are not predictions for specified
  individual trees. The p. 6 Maine comparison gives relative differences,
  not matching per-tree predictions.
- **Plausibility cross-check:** The
  [comparison CSV](../tmp/agb_ker1980_comparison_values.csv) covers all 10
  overlapping species at 5, 10, 20, 25, and 30 cm where within Ker's observed
  ranges. Ker's oven-dry totals are 21.1% lower (white spruce at 30 cm) to
  7.4% higher (balsam fir at 5 cm) than the DBH-only Lambert–Ung fits.
  At 20 cm and above in this grid, Ker's totals are consistently lower.
  Components differ more: balsam-fir branches are 217.7% higher at 5 cm,
  while larch foliage is 81.3% lower at 5 cm. These are differences between
  separate fits, not fidelity errors. Fresh weight is not compared with
  the oven-dry Lambert–Ung estimates.
