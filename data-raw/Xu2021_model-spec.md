# Model spec: `agb_xu2021`

Status: coefficient and equation extraction reviewed and approved.

## Source

- **Citation:** Xu, K., Jiang, J., and He, F. 2021. Climate-based allometric
  biomass equations for five major Canadian timber species. Canadian Journal of
  Forest Research 51: 1633–1642. <https://doi.org/10.1139/cjfr-2020-0485>
- **BibTeX key:** `Xu2021`.
- **Document:** `sources/biomass_equations/xu-et-al-2021-climate-based-allometric-biomass-equations-for-five-major-canadian-timber-species.pdf`.
- **Model family:** aboveground biomass (`agb_`).

## Scope and applicability

Canadian ENFOR biomass samples collected in 1978–1983. Sample counts are from
Table 1 (p. 1634); the ranges below are observed calibration ranges, not
hard validity limits (Table A1, p. 1641).

| Species | Scientific name | NFI code | Stems / sites | DBH (cm) | Required site climate predictor |
| --- | --- | --- | --- | --- | --- |
| Trembling aspen | *Populus tremuloides* | `POPU.TRE` | 460 / 63 | 1.5–47.2 | FFP: 40–122 days |
| Tamarack | *Larix laricina* | `LARI.LAR` | 287 / 27 | 1.9–44.5 | MAT: −3.8 to 6.6 °C |

Climate inputs represent site normals for 1961–1990 derived from ClimateNA 5.1
(Table 2, p. 1635). Values outside the observed ranges are extrapolations.
The source evaluated black spruce, white spruce, and balsam fir but did not
publish final climate-adjusted equations for them. The refitted non-climate
baselines (eqs. 1–3) are outside scope; the source does not tabulate their fitted
coefficients.

## Variables and units

| Symbol | Meaning | Units | Locator |
| --- | --- | --- | --- |
| `DBH` | Stem diameter at breast height | cm | Eq. 1, p. 1636; Table A1, p. 1641 |
| `FFP` | Site frost-free period: time between the beginning and end of the frost-free period | days | Table 2, p. 1635; eq. 13, p. 1637 |
| `MAT` | Site mean annual temperature: mean of monthly temperatures | °C | Table 2, p. 1635; eq. 14, p. 1637 |
| `AGB` | Total oven-dry aboveground biomass of a tree, including stem wood, stem bark, branches, foliage, and twigs | kg | Biomass dataset, p. 1634; Table A1, p. 1641 |

## Published prediction equations

```text
Trembling aspen (eq. 13): AGB = (0.0389 + 0.000513 * FFP) * DBH^2.453
Tamarack        (eq. 14): AGB = (0.142 + 0.00613 * MAT) * DBH^2.261
```

Predict total AGB from DBH and the species-specific climate predictor. Height
is not required, and the equations do not predict individual biomass components.
Use the equations as published for prediction, without adding a fitted site
effect or any back-transformation.

## Parameters

See [Xu2021_parameters.csv](Xu2021_parameters.csv). Each row cites the printed
equation and page for all three coefficients: `a` is the constant multiplier
term, `b` multiplies the climate predictor, and `d` is the DBH exponent in
`AGB = (a + b * climate) * DBH^d`. All six coefficients were read from the
rendered p. 1637 (PDF page 5); the calibration bounds were checked against the
rendered Table A1 (PDF page 9). No values were illegible or ambiguous.

## Benchmark plan

- **No source benchmark.** Figure 2 plots predictions against observed AGB but
  does not identify the DBH and climate inputs for individual points. Table 3 and
  Table A2 report aggregate comparisons, not reproducible tree-level predictions.
- **Tier 2 (plausibility):** Compare total biomass against `Btotal` from
  `agb_lambert_ung(variant = "dbh")` for both species across overlapping DBHs,
  using low, middle, and high climate settings within the Xu calibration ranges.
  Check the order of magnitude and the expected increases with DBH and with
  the relevant climate variable. Report signed and relative differences by DBH
  and climate setting; agreement is not expected at every point and cannot
  establish fidelity or reproduce Xu's non-climate baseline.
