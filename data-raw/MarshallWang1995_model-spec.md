# Model spec: `agb_marshallwang1995`

Human-reviewed extraction for the implemented §§3.2–3.5 equation sets.

## Source

- **Citation:** Marshall, P. L., and Wang, Y. (1995). *Above Ground Tree Biomass
  of Interior Uneven-Aged Douglas-Fir Stands*. Working Paper WP-1.5-003, July
  1995. Canada–British Columbia Partnership Agreement on Forest Resource
  Development (FRDA II).
- **Proposed BibTeX key:** `MarshallWang1995`.
- **Document:** `sources/biomass_equations/Marshall-Wang-1995-WP15-003.pdf`.
- **Family:** Tree-level aboveground biomass (AGB).

## Scope and applicability

- Interior Douglas-fir (*Pseudotsuga menziesii* var. *glauca*; `PSEU.MEN.GLA`
  in the package species dictionary), not coastal Douglas-fir.
- The authors sampled 60 trees near six permanent sample plots on the Knife
  Creek Block, Alex Fraser Research Forest, near Williams Lake, BC (p. 1).
  Section 3.2 used 59 trees; tree 20 lacked crown length, a candidate predictor
  that did not enter the final equations (pp. 1–2, 5; Appendix I).
- Observed calibration ranges: DBH 5.4–53.7 cm, total height 5.7–31.1 m and,
  for average crown width, 1.55–7.95 m for the full sample (§3.5; Appendix II).
  The authors recommend the no-intercept equations for small trees, but did not
  sample trees below 5.4 cm DBH; predictions there are extrapolations
  (§§3.5 and 5.2). The intercept-based fits can give negative component
  estimates, especially for small trees.
- Scope is §§3.2–3.5. Section 3.1 is deferred: it does not define the crown
  class labels corresponding to its numeric codes and prints `PPDSQH` and
  `PPDH` where only `PDDSQH` and `PDDH` are defined. Section 4 reports
  tests of differences among groups, not fitted coefficients for the group
  models.

## Variables and units

| Symbol | Meaning | Units |
|---|---|---|
| `DBH` | Outside-bark diameter at breast height | cm |
| `TOTHT` | Total tree height (`height`) | m |
| `AVCRNWD` | Average crown width (`crown_width`; averaging protocol not described in the report) | m |
| `DBHSQ` | `DBH^2` | cm² |
| `PDDH` | `DBH * TOTHT` | cm·m |
| `PDDSQH` | `DBH^2 * TOTHT` | cm²·m |
| `STEMWOOD`, `STEMBARK` | Stem wood and bark, excluding the separately estimated stump | kg dry mass per tree |
| `LTWIGS`, `LNEEDLES` | Living branches and living needles, excluding dead material | kg dry mass per tree |
| `STUMPWOOD`, `STUMPBARK` | Stump wood and bark (`STUMWOOD` and `STUMBARK` in parts of the report) | kg dry mass per tree |
| `CROWN`, `TOTAL` | Living crown and total aboveground biomass, respectively; total includes the stump | kg dry mass per tree |

Predictor definitions are on p. 2 and units are in Appendix I. These are linear
regressions on the biomass scale, not log-scale models. No back-transformation
is needed. No age or stand predictor enters the retained equations.

## Model forms

### §3.2 `psp`: Permanent-sample-plot predictors (pp. 4–5)

Uses DBH, total height, and average crown width. Crown and total are separately
fitted, not sums of component predictions.

```text
[1] STEMWOOD  = -30.0095 + 7.0994*DBH - 0.4632*DBHSQ + 0.0265*PDDSQH
[2] STEMBARK  =   0.7291 + 0.0600*DBHSQ - 0.0497*PDDH + 0.0021*PDDSQH
[3] LTWIGS    = -56.0638 + 6.9452*TOTHT + 11.8575*AVCRNWD - 0.4891*PDDH + 0.0110*PDDSQH
[4] LNEEDLES  =  -6.4910 + 2.6513*AVCRNWD + 0.0288*PDDH
[5] STUMWOOD  =   0.0748 + 0.0106*DBHSQ
[6] STUMBARK  =  -0.0516 + 0.0034*DBHSQ
[7] CROWN     = -57.9002 + 6.2061*TOTHT + 14.5738*AVCRNWD - 0.4334*PDDH + 0.0107*PDDSQH
[8] TOTAL     =  29.9912 - 0.2266*DBHSQ + 0.0312*PDDSQH
```

### §3.3 `dbh_height`: DBH and total height (pp. 5–6)

Crown and total are separately fitted, not sums of component predictions.

```text
[1] STEMWOOD  = -29.7680 + 7.0610*DBH - 0.4615*DBHSQ + 0.0265*PDDSQH
[2] STEMBARK  =   0.8941 + 0.0642*DBHSQ - 0.0545*PDDH + 0.0021*PDDSQH
[3] LTWIGS    =   8.2260 - 0.1230*DBHSQ + 0.0084*PDDSQH
[4] LNEEDLES  =   0.0344 + 0.0386*PDDH
[5] STUMPWOOD =   0.1344 + 0.0104*DBHSQ
[6] STUMPBARK =  -0.0089 + 0.00326*DBHSQ
[7] CROWN     =  10.0156 - 0.0916*DBHSQ + 0.0080*PDDSQH
[8] TOTAL     =  32.129 - 0.2342*DBHSQ + 0.0312*PDDSQH
```

### §3.4 `additive`: Additive DBH and total height (pp. 6–7)

The source publishes six equations. Derive crown as `LTWIGS + LNEEDLES`
and total as the sum of all six, with no separate coefficients.

```text
[1] STEMWOOD  = -87.6484 + 0.0350*PDDSQH - 0.6594*DBHSQ + 18.6937*DBH - 0.4425*PDDH
[2] STEMBARK  =  -4.1937 + 0.0028*PDDSQH + 0.0455*DBHSQ +  0.9694*DBH - 0.0877*PDDH
[3] LTWIGS    = -61.4782 + 0.0188*PDDSQH - 0.3564*DBHSQ + 14.2277*DBH - 0.5563*PDDH
[4] LNEEDLES  =  -6.3050 + 0.00056*PDDSQH - 0.0048*DBHSQ + 1.2559*DBH - 0.0221*PDDH
[5] STUMPWOOD =  -2.9811 + 0.00061*PDDSQH - 0.0085*DBHSQ + 0.5993*DBH - 0.0150*PDDH
[6] STUMPBARK =  -0.4455 - 0.000006*PDDSQH + 0.0038*DBHSQ + 0.0634*DBH - 0.0027*PDDH
```

### §3.5 `no_intercept`: Small-tree equations (pp. 7–9)

Uses DBH and total height, with no fitted intercept. Crown and total are
separately fitted, not sums of component predictions.

```text
[1] STEMWOOD  = 0.014186*PDDSQH
[2] STEMBARK  = 0.003396*PDDSQH
[3] LTWIGS    = 0.003788*PDDSQH
[4] LNEEDLES  = 0.038669*PDDH
[5] STUMPWOOD = 0.010506*DBHSQ
[6] STUMPBARK = 0.003262*DBHSQ
[7] CROWN     = 0.004677*PDDSQH
[8] TOTAL     = 0.022802*PDDSQH
```

### §5.1: Switching rules for the report's plot analysis (pp. 14, 16)

The authors switched from §3.5 to §3.2 at 7.0 cm for stem wood, branches,
foliage, stump bark, and crown; at 10 cm for stem bark, stump wood, and
total. Negative §3.2 values were replaced by §3.5 estimates **only** for
branches, foliage, and crown. These thresholds describe the analysis of the
six plots, not a universal rule or an adjustment to the standalone fits.

## Parameters

`MarshallWang1995_agb_parameters.csv` has 30 rows, one per printed equation.
The source section, equation number, printed page, PDF page, and coefficient
column identify each value. Blank coefficient fields denote terms absent from
the printed equation, including the omitted §3.5 intercepts.

Coefficients were transcribed from the rendered equation pages (PDF pp. 9–13,
300 dpi), not from the OCR text. No illegible or ambiguous coefficient digits
were identified in the retained sets. Review the printed precision in
particular for §3.3 equations 6 and 8 and §3.4 equation 6.

## Benchmark plan

- **No source benchmark** for individual-tree predictions. Tables 5–6
  (p. 15) give modelled plot totals in kg/ha for the §5.1 switching protocol;
  reproducing those predictions would require the original plot-tree records
  (`FTYPE2.DAT`). Appendix I contains observed biomass and predictors for the
  calibration trees, not worked predictions.
- **Source-fit cross-check:** Refits to the 60 printed observations in
  Appendix I (59 for §3.2, omitting tree 20) reproduced the reported
  standard errors of estimate within 0.001 kg for 29 equations. The
  exception is §3.3 stump bark (1.0404 kg refitted vs. 1.032 kg printed).
  Some refitted coefficients differ in the last printed digits; the
  implementation retains the published equations, not refitted values.
  This checks transcription and model form, not out-of-sample predictive
  fidelity.
- **Tier 2 plausibility:** `tmp/generate_agb_marshallwang1995_comparison_values.R`
  compares all four fits against the DBH-and-height `agb_lambert_ung()` fit
  for species-level Douglas-fir (`PSEU.MEN`) at five Appendix I tree sizes.
  At 22.4 cm DBH the totals are 2% lower to 12% higher than the national
  model; at 53.7 cm they are 36–49% higher. At 6.7 cm the additive and
  no-intercept totals are 57% and 39% lower, respectively, whereas the other
  two totals are 186–204% higher. Foliage predictions are lower in all
  comparisons. Branch differences vary with tree size and variant, including
  a negative §3.2 estimate for the smallest example. Marshall and Wang
  report stump separately and include it in total; compare woody components
  only after checking that definitions align. The national predictions are
  not a fidelity benchmark.
