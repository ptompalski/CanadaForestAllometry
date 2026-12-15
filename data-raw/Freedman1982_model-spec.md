# Model spec: `agb_freedman1982`

Human-approved extraction used by `agb_freedman1982()`.

## Source

- **Citation:** Freedman, B., Duinker, P. N., Barclay, H., Morash, R., and
  Prager, U. (1982). *Forest Biomass and Nutrient Studies in Central Nova
  Scotia*, Part 1. Information Report M-X-134. Maritimes Forest Research
  Centre, Canadian Forestry Service, Department of the Environment,
  Fredericton, New Brunswick.
- **Proposed BibTeX key:** `Freedman1982`.
- **PDF:** `sources/biomass_equations/Freedman-et-al-1982-M-X-134-Part-1.pdf`.
- **Family:** individual-tree aboveground biomass (`agb`).

## Scope and applicability

The calibration trees came from 12 stands in central Nova Scotia: nine in Kings
County, one in Annapolis County, and two in Hants County (printed p. 1 / PDF
p. 10). The authors preferred the DBH-only models for the study stands (p. 9 /
PDF p. 18); these are not province-wide or national fits. The extraction includes
both fresh and oven-dry biomass; it excludes models with height, quadratics,
nutrient equations, and Part 2 stand estimates.

Table 2 (p. 13 / PDF p. 22) gives the overall sample bounds below, also
recorded in [`Freedman1982_agb_dbh_limits.csv`](Freedman1982_agb_dbh_limits.csv). These are
observed ranges, not hard model limits or merchantable-stem calibration bounds.
The merchantable-stem regressions use fewer trees than the total regressions.
The field definition uses an 8 cm diameter limit, not a published DBH cutoff
for applying the regression (pp. 2–3 / PDF pp. 11–12). Do not treat a positive
extrapolated merchantable-stem estimate on a small tree as evidence that the
tree is merchantable.

| Source species | Scientific name | NFI code | Sample DBH (cm) | Biomass table | Printed pages / PDF pages |
|---|---|---|---:|---|---|
| Balsam Fir | *Abies balsamea* | `ABIE.BAL` | 2.5–28.3 | 6a | 23–25 / 32–34 |
| White Spruce | *Picea glauca* | `PICE.GLA` | 1.5–29.5 | 7a | 31–33 / 40–42 |
| Black Spruce | *Picea mariana* | `PICE.MAR` | 2.2–30.2 | 8a | 39–41 / 48–50 |
| Red Spruce | *Picea rubens* | `PICE.RUB` | 1.2–31.3 | 9a | 47–49 / 56–58 |
| Red Maple | *Acer rubrum* | `ACER.RUB` | 1.3–32.3 | 10a | 55–56 / 64–65 |
| Sugar Maple | *Acer saccharum* | `ACER.SAH` | 1.2–33.5 | 11a | 62–63 / 71–72 |
| Yellow Birch | *Betula alleghaniensis* | `BETU.ALL` | 2.6–29.0 | 12a | 75, 65 / 84, 74 |
| White Birch | *Betula papyrifera* | `BETU.PAP` | 1.1–34.1 | 13a | 76–77 / 85–86 |
| Large-tooth Aspen | *Populus grandidentata* | `POPU.GRA` | 1.2–33.8 | 14a | 83–84 / 92–93 |
| Trembling Aspen | *Populus tremuloides* | `POPU.TRE` | 0.8–26.5 | 15a | 90–91 / 99–100 |

## Variables and model form

| Symbol | Meaning | Units |
|---|---|---|
| `D` (`DBH`) | Diameter at breast height, measured by diameter tape (p. 2) | cm |
| `W`, `W*` | Component weight before and after the log-scale bias correction | kg per tree |
| `a`, `b` (`b0`, `b1` in the CSV) | Intercept and slope of the log fit | fitted on the stated units |
| `s` | Standard error of estimate on the natural-log scale | dimensionless |
| `c` | Multiplicative correction factor | dimensionless |

The source's model (b) and back-transformation (pp. 5 and 9 / PDF pp. 14 and
18) are:

```text
ln W = a + b ln D
W*   = exp(a + b ln D) * c
c    = exp(s^2 / 2)
```

`ln` is the natural logarithm; `D` must be positive. Predict weight from DBH.
Use the **printed `c`**, not a recomputed factor: it reproduces the worked
example and preserves the values published with each fit. Each component
and total has an independent regression; do not make the outputs additive.

## Components and parameters

[`Freedman1982_agb_parameters.csv`](Freedman1982_agb_parameters.csv) contains
120 fits: three fresh fits for every species, plus twelve oven-dry fits per
softwood and seven per hardwood. The locator for each coefficient is `table`,
`page` (printed), `pdf_page`, and the `weight_basis` / `component` row. `b0` and
`b1` come from the line with `ln D` (or `ln DBH`) alone; `s` and `c` come from
that same line's columns.

- **Fresh, all species:** merchantable stem (wood plus bark), unmerchantable
  crown, and total aboveground. The unmerchantable crown is `crown_2` for
  softwoods and `crown_1` for hardwoods.
- **Oven-dry, all species:** merchantable stem wood, bark, and wood plus bark;
  live branches; foliage; crown 1; and total aboveground.
- **Additional oven-dry softwood fits:** total stem wood, bark, and wood plus
  bark; dead branches; and crown 2. There is no separate fit for
  unmerchantable stem, or for hardwood dead branches, in the selected tables.
- **Definitions (pp. 3–4 / PDF pp. 12–13):** Softwood crown 1 is foliage and
  all branches; softwood crown 2 also includes the unmerchantable stem.
  Hardwood crown 1 is the unmerchantable crown, and hardwood live-branch
  and crown weights include unmerchantable wood under 8 cm diameter. Do not
  substitute these for whole-stem or branch-only fits from another source.

The scan has no usable text layer. Coefficients were read visually from
300 dpi renders; local review crops are under `tmp/Freedman1982_table_pdf-*.png`.
Two details to review:

- **Yellow birch:** The first page of Table 12a appears out of sequence on
  PDF p. 84, printed p. 75. Its continuation is on PDF p. 74, printed p. 65.
- **Correction factors as printed:** Three rows differ by 0.01 from rounding
  `exp(s^2 / 2)` to two decimals: red spruce oven-dry foliage (9a, p. 48;
  1.23 vs 1.22), sugar maple oven-dry merchantable stem bark (11a, p. 62;
  1.03 vs 1.02), and white birch fresh total (13a, p. 76; 1.03 vs 1.02).
  The implementation uses the approved printed values.

## Validation

- **Source fidelity:** Table 16 (p. 97 / PDF p. 106) gives oven-dry red maple
  weights at 10, 15, 20, 25, and 30 cm DBH. Check merchantable stem, crown 1,
  and independently fitted aboveground total to the reported 0.01 kg. For
  example, at 20 cm the published values are 118.34, 42.48, and 157.77 kg;
  do not replace the total with the 160.82 kg sum. This tests those three
  fits, not every species or the fresh fits. The test uses the
  [transcribed Table 16 values](../tests/testthat/fixtures/freedman1982-table16.csv).
- **Cross-model check:** The [comparison grid](../tmp/agb_freedman1982_comparison_values.csv)
  uses 5, 10, 15, 20, 25, and 30 cm where within the reported sample ranges.
  For the six species shared with `agb_ker1980()`, Freedman oven-dry totals
  were 8.4% lower to 44.0% higher; fresh totals were 20.4% lower to 23.3%
  higher. Against DBH-only `agb_lambert_ung()` for the ten species, Freedman
  oven-dry totals were 33.8% lower to 31.7% higher. All six extremes were at
  5 cm. At 20 cm and above the oven-dry differences were +0.5% to +34.4%
  against Ker and −16.9% to +18.0% against Lambert–Ung. These are differences
  between fits, not fidelity errors; unlike merchantable-stem and crown
  definitions were excluded from the comparison.
