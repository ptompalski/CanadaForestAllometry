# Model spec: `agb_voicu2026`

## Source

- **Citation:** Voicu, M., Metsaranta, J., Hararuk, O., Shaw, C., Rea, T.,
  Groenewegen, K., Smith, L., Zhang, G., Fellows, M., Kurz, W., and Bona, K.
  (2026). Revised allometric representations for small black spruce trees on
  treed peatlands of Canada: individual-tree and plot-level models and their
  implementation into the Canadian model for peatlands. *Wetlands Ecology and
  Management* 34:76. <https://doi.org/10.1007/s11273-026-10146-8>.
- **BibTeX key:** `Voicu2026`.
- **Source PDF:** `sources/biomass_equations/voicu-et-al-2026-small-black-spruce-peatlands.pdf`.
- **License:** [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
  Coefficients are unchanged; labels are formatted for the package CSV.
- **Model family:** Individual-tree aboveground biomass (`agb_`). Plot-level
  yield and volume-to-biomass equations in the paper are out of scope.

## Scope and applicability

Black spruce (*Picea mariana*, `PICE.MAR`) on treed peatlands of the Boreal
Plains (BP) and Taiga Plains (TP). Table 1 fits BD and DBH separately for BP,
TP, and both pooled (`BP+TP`). The BD-H and DBH-H fits are pooled only.
Table 1 uses 679 trees for the BD fits and 501 for the DBH fits; trees below
breast height cannot supply DBH. Prefer a height-inclusive fit when the
corresponding diameter and height are available (p. 11).

The study targets small trees (Fig. 2B focuses on DBH up to 10 cm). The
companion workbook's `v1.0.2_BSIT` sheet contains 679 black spruce records:
field BD 0.6-12.3 cm, field total height 0.4-7.74 m, and 501 positive field
DBH measurements spanning 0.1-7.7 cm. These are observed bounds, not hard
validity limits; the extended curves in Fig. 2A are not evidence of
calibration at larger diameters.

## Variables and equations

| Symbol | Meaning | Unit |
|--------|---------|------|
| `D` | Basal diameter (`BD`) for BD and BD-H; diameter at breast height (`DBH`, measured at 1.3 m) for DBH and DBH-H | cm |
| `H` | Total tree height (`height`), not height above breast height | m |
| `AGB_i` | Oven-dry biomass of component `i`: stemwood inside bark, stem bark, branches, or foliage | kg/tree |

```text
AGB_i = a_i * D^b_i             (Eq. 1, BD and DBH)
AGB_i = a_i * D^b_i * H^c_i     (Eq. 2, BD-H and DBH-H)
```

Equations 1 and 2 (p. 4) predict biomass from size, not the reverse. The
estimates come from weighted seemingly unrelated regression. Stem biomass
outside bark is stemwood plus bark; total AGB is the sum of all four
components. There is no separate total biomass coefficient, log
back-transformation, or height offset.

**BD-H unit discrepancy (p. 4):** Equation 2 defines `H` in metres, but
the model summary calls it centimetres for BD-H. The companion protocol
defines total height in metres. Applying the printed Table 1 coefficients
to the 679 black spruce records in
`voicu-rea-2026-black-spruce-individual-tree-data.xlsx`, sheet `v1.0.2_BSIT`
(BD from `Fld_BslDmtr_cm`, H from `Fld_TotHt_m`, observed component masses
converted from g to kg), supports metres:

| Component | Median predicted / observed, H in m | Median predicted / observed, H in cm |
|-----------|-------------------------------------:|--------------------------------------:|
| Stemwood  | 1.01 | 494 |
| Bark      | 1.03 | 164 |
| Branches  | 1.10 | 21.5 |
| Foliage   | 1.12 | 50.0 |

This is an empirical check of the fitting units, not an exact reproduction
of the published weighted residual statistics.

## Parameters

[`Voicu2026_parameters.csv`](Voicu2026_parameters.csv) contains the 32
component rows from Table 1, p. 7, transcribed from the 300 dpi render (no
OCR). The model, ecozone, and component identify the source row; `a`, `b`,
and `c` identify the publication's coefficient columns. Blank `c` cells
are not applicable. Standard errors and fit statistics are not prediction
parameters. No coefficient digits were illegible. Review the height-unit
interpretation above together with the coefficients.

## Benchmark plan

- **Tier 1 (graphical, DBH only):** Fig. 2B (p. 10), total AGB at 7.5 cm DBH
  for BP (11.4 kg) and the pooled fit (10.5 kg). The TP curve overlaps the
  pooled curve within the observed range, so read it at 9.5 cm (16.9 kg,
  extrapolated). Readings use a 0.3 kg tolerance for curve width and
  overlapping marks, not as a model error threshold.
- **No source benchmark with explicit input pairs** for BD, BD-H, or DBH-H.
  Fig. 2 uses model-derived heights for the DBH-H curve without tabulating
  the heights there; Supplementary Fig. S3 plots predicted against observed
  biomass without listing the input values. Use independent equation
  evaluations to check implementation, and the companion workbook to check
  the scale and direction of component predictions. Neither is a published
  worked example.
- **Cross-model plausibility:** On the comparison grid, the DBH-only fits
  were 17-24% below `agb_lambert_ung()` at 7.5 cm DBH and ranged from 9%
  below to 24% above at 2 cm. The pooled DBH-H fit was 16% below at
  7.5 cm and 6.5 m, and 30% above at 2 cm and 2.5 m.
- **Paired measurements:** For 501 trees with positive field BD and DBH and
  field height at least 1.3 m in `v1.0.2_BSIT`, the regional BD fits had a
  median difference of +9% from Lambert & Ung DBH-only (middle half:
  -22% to +79%). The pooled BD-H fit differed by a median of +15% from
  Lambert & Ung DBH-H (middle half: -6% to +93%). Each fit used its own
  measured diameter and both height-based fits used the same field height.
  These are comparisons between models, not accuracy estimates.
