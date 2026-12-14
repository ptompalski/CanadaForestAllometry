# Model spec: `agb_bondlamberty2002`

## Source

- **Citation:** Bond-Lamberty, B., Wang, C., and Gower, S.T. (2002).
  Aboveground and belowground biomass and sapwood area allometric equations
  for six boreal tree species of northern Manitoba. *Canadian Journal of
  Forest Research*, 32, 1441–1450. <https://doi.org/10.1139/X02-063>
- **Proposed BibTeX key:** `BondLamberty2002`
- **Local source:** `sources/biomass_equations/Bond-Lamberty et al. - 2002 - Aboveground and belowground biomass and sapwood area allometric equations for six boreal tree specie.pdf`
- **Scope:** Pooled aboveground biomass equations from Tables 2 and 3. Excludes
  coarse roots, sapwood area, and the supplemental diameter-only and
  site-specific equations, whose coefficients are not in the supplied PDF.

## Applicability

The study sampled 17 post-wildfire stands near Thompson and Leaf Rapids,
Manitoba. The study-wide stand-age range is 4–130 years (p. 1442); Table 1
(p. 1443) reports stand ages at sampling. Tables 2 and 3 list contributing
stands by species group and the number of stands per response, but do not
identify the exact stand subset or age range for every individual fit.
Soil drainage was tested but is not a predictor in the published pooled
equations (p. 1444). The diameter limits below are observed ranges, not
validated extrapolation limits.

| Published group | Scientific name | NFI code | D0 range (cm) | DBH range (cm) |
|---|---|---|---:|---:|
| Trembling aspen | *Populus tremuloides* | `POPU.TRE` | 0.2–8.4 | 0.3–23.7 |
| Paper birch | *Betula papyrifera* | `BETU.PAP` | 0.7–2.4 | 0.3–0.7 |
| Black spruce | *Picea mariana* | `PICE.MAR` | 0.1–8.9 | 0.5–17.0 |
| Jack pine | *Pinus banksiana* | `PINU.BAN` | 0.2–11.0 | 0.3–17.0 |
| Tamarack | *Larix laricina* | `LARI.LAR` | 0.7–4.1 | 0.2–2.0 |
| Willow | *Salix* spp. | `SALI.SPP` | 0.5–2.2 | 0.3–1.0 |

Both variants provide total AGB, stem, total/new/old branch, total foliage,
and wood fits for all six groups. Separate new and old foliage fits are
published only for black spruce and jack pine. New tissue means current-year
growth; conifer cones were excluded (p. 1443). Tamarack AGB was sampled in
one stand; birch and willow DBH fits were based on just 6 and 10 trees,
respectively. The `Wood` response is kept under its source label: the
paper does not explicitly define it as bark-free stem wood, so do not equate
it with the Lambert & Ung `Bwood` component. Total and component fits are
separate regressions; use the published total fit rather than adding fitted
components or deriving missing fits by subtraction.

## Variables, units, and equations

| Symbol | Definition | Units |
|---|---|---|
| `D0` | Stem diameter at the soil surface, measured immediately above root-collar swelling, if present | cm |
| `DBH` | Stem diameter measured 1.37 m above ground | cm |
| `AGE` | Stand age at sampling, measured as elapsed time since wildfire; not individual tree age or breast-height age | years |
| `Y` | Dry mass for the selected aboveground response | g per tree |
| `a`, `b`, `c`, `d` | Intercept and slopes for log diameter, stand age, and their interaction, respectively | fitted on the stated scales |
| `CF` | Row-specific correction factor for log back-transformation, not included in the published coefficients | dimensionless |

```text
Table 2: log10(Y) = a + b*log10(D0)  + c*AGE + d*(log10(D0) * AGE)
Table 3: log10(Y) = a + b*log10(DBH) + c*AGE + d*(log10(DBH) * AGE)

Corrected dry biomass in kg per tree = CF * 10^(log10(Y)) / 1000
```

These are forward predictions only. Select the coefficient set according to
where diameter was measured; neither variant converts between D0 and DBH.
The approximately 3 cm DBH breakpoints in Table 4 describe the underlying
data, not a branch condition in either pooled equation.

## Parameters for review

[`BondLamberty2002_parameters.csv`](BondLamberty2002_parameters.csv) has one
row per diameter variant × group × fitted AGB response (46 rows per variant).
The table, printed page, source group, response label, and coefficient column
identify each value. The coefficient tables were read from 300-dpi renders:
Table 2 on pp. 1445–1446 (PDF pp. 5–6) and Table 3 on pp. 1446–1447 (PDF
pp. 6–7). Printed `0.000` values are preserved as zeros, not missing terms.

**Reviewed decision:** The DBH tamarack `Total foliage` row prints `MSE = 0.018`
and `CF = 1.027` (Table 3, p. 1447). The correction factor is smaller than
the approximately 1.049 implied by the usual log-normal correction
`exp(log(10)^2 * MSE / 2)`. Both values are retained as printed; use the
published `CF = 1.027` rather than substituting a computed value.

## Benchmark plan

**No source benchmark (Tier 2 only).** Figure 1 plots measured data, not
predictions at known stand ages; Table 4 reports breakpoints, not predictions.
Use separately evaluated examples from both coefficient tables to check
transcription, log base, interaction, bias correction, and unit conversion.
These are equation checks, not independent source benchmarks.

Compare total, stem (Lambert & Ung stem wood plus bark), total branch, and
total foliage against `agb_lambert_ung(variant = "dbh")` for overlapping
tree species, prioritizing aspen, black spruce, and jack pine. Use DBH within
common calibration ranges where available and stand-age/diameter pairs
consistent with the Manitoba sampling design. Report ratios and systematic
differences rather than expecting agreement, especially at small DBH. For
an additional plausibility check, compare small black spruce DBH predictions
with `agb_voicu2026()` where size and peatland conditions overlap. Do not
compare the D0 predictions by putting soil-surface diameters into another
model's DBH or 30 cm diameter equations;
without matched measurements at both heights there is no direct D0
comparison in these models.

The [comparison grid](../tmp/agb_bondlamberty2002_comparison_values.csv)
shows that total AGB is 8–20% lower than Lambert & Ung for jack pine.
For aspen it is 6% lower at 4 cm DBH and 142–181% higher at 10–20 cm.
For black spruce it is 108% higher at 2 cm and 18–32% lower at 8–15 cm.
Compared with Voicu's pooled black spruce fit at nominally equal DBH
(the studies measured DBH at different heights), total AGB is 94%
higher at 2 cm and 18 years, largely from higher foliage and branch
estimates; it is 4–9% higher at 4–6 cm and 69 years.
