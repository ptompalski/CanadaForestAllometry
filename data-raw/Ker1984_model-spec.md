# Model spec: `agb_ker1984`

Reviewed extraction for the implemented whole-tree and component model.

## Source

- **Citation:** Ker, M. F. (1984). *Biomass equations for seven major Maritimes
  tree species*. Information Report M-X-148. Canadian Forestry Service,
  Maritimes Forest Research Centre, Fredericton, New Brunswick.
- **BibTeX key:** `Ker1984`
- **Document:** `sources/biomass_equations/Ker-1984-M-X-148.pdf`
- **Family:** Tree aboveground biomass, fresh and oven-dry.

## Scope and applicability

The trees were sampled in New Brunswick and Nova Scotia in 1980–1982
(pp. 2–3; Table 1, p. 29). The models pool those provinces and do not use
climate or region as predictors (p. 13). The function covers whole
live aboveground mass, whole bole (including stump and top), bole wood and
bark, crown, branches, and foliage. It does not estimate roots or separately
estimate stump, merchantable stem, or top biomass. The height equation in
Table 24 is not needed for this scope: Appendix I uses estimated height for
merchantability, not for DBH-only whole-tree biomass.

| Fitted group | NFI species | Coefficient table | Observed DBH span (cm) | Observed height span (m) |
|---|---|---:|---:|---:|
| Balsam fir | `ABIE.BAL` | 10 | 35.6 | 19.6 |
| White spruce | `PICE.GLA` | 11 | 39.3 | 22.2 |
| Red/black spruce | `PICE.RUB`, `PICE.MAR` | 12 | 36.6 | 19.6 |
| Jack pine | `PINU.BAN` | 13 | 37.6 | 18.9 |
| Red maple | `ACER.RUB` | 14 | 35.2 | 18.7 |
| White birch | `BETU.PAP` | 15 | 32.8 | 17.9 |
| Trembling aspen | `POPU.TRE` | 16 | 35.9 | 19.2 |

Table 4 (p. 32, PDF p. 38) gives range widths, not separate minima and
maxima. Table 1 gives pooled sample diameter classes through 31–40 cm,
not observed endpoints. Do not treat either as exact species-specific
limits. Appendix I additionally rejects nonpositive DBH and total height
at or below 1.3 m in Model 2 (p. 23); these are input guards, not observed
size limits. Red and black spruce are one fitted group, not separate fits.

## Variables and units

| Symbol | Meaning | Units |
|---|---|---|
| `D` | Diameter outside bark at 1.30 m above ground (`DBH`) | cm |
| `H` | Total tree height (`height`) | m |
| `W_i` | Weight per tree for Table 2 component index `i` | kg, fresh or oven-dry |
| `a`, `b`, `c` | Species- and component-specific coefficients | As fitted for the stated inputs and output |

## Model forms

Pages 8–9 and Tables 10–16 give forward prediction equations on the original
weight scale, fitted by nonlinear least squares; no back-transformation is
needed. Ker recommends Model 2 when height is available.

```text
Model 1 (dbh):        f_i(D)    = a_i * D^b_i
Model 2 (dbh_height): f_i(D,H)  = a_i * D^b_i * H^c_i
```

Appendix I (p. 27, statements 3430–3570) uses the Model 1 coefficients
and a zero height exponent for unlisted Model 2 crown-component fits:
branches and foliage for balsam fir, red maple, and white birch; foliage
only for pooled red/black spruce. The blanks in the CSV preserve the
published dashes, not zeros or missing transcriptions.

Use the additive system in Table 2 (p. 30, PDF p. 36) and Appendix I
(pp. 23–24, statements 1860–2100):

| Component | Fresh | Oven-dry |
|---|---|---|
| Total live aboveground | `W1 = f_1` | `W14 = W15 + W24` |
| Bole | `W2 = f_2` | `W15 = f_15` |
| Bole wood | `W3 = f_3` | `W16 = f_16` |
| Bole bark | `W7 = W2 - W3` | `W20 = W15 - W16` |
| Crown | `W11 = W1 - W2` | `W24 = W25 + W26` |
| Branches | `W12 = W11 * (W25 / W24)` | `W25 = f_25` |
| Foliage | `W13 = W11 - W12` | `W26 = f_26` |

Tables 10–16 also publish independently fitted oven-dry totals (`f_14`).
These are retained in the CSV for traceability, but neither
Table 2 nor the Appendix I calculation uses them for the additive total.
Fresh branch and foliage weights use the predicted oven-dry branch share
of the crown, not separate fresh regressions. Appendix I checks negative
component weights against a tolerance and flags any fresh component
weighing less than its dry counterpart (pp. 24–25). Its top-weight
adjustment is out of scope; nonphysical whole-tree predictions should be
flagged rather than silently clamped or rebalanced.

## Parameters

[`Ker1984_agb_parameters.csv`](Ker1984_agb_parameters.csv) transcribes
Tables 10–16 (printed pp. 41–47, PDF pp. 47–53) from 300 dpi page renders.
Each value is located by `table`, `page`, `pdf_page`, `component_index`,
and its headed model/coefficient column. The pipe in the Table 12 species
field maps the same row to both NFI codes. Table 10 and Table 15 mark
their Model 1 foliage fits as weighted regressions. No numeric
coefficients were flagged as illegible.

## Validation

- **No printed prediction benchmark:** Tables 4–9 and Figure 2 summarize
  observations; they are not tree-level predictions.
- **Source-code fidelity:** A local transcription of Appendix I's original
  `WEIGHT` routine and coefficient block generated the
  [reference fixture](../tests/testthat/fixtures/ker1984-appendix-i.csv)
  independently of the R implementation. It returned status zero at 8, 20,
  and 32 cm DBH with 7, 13, and 19 m heights for Model 2. The tests compare
  all seven components for both models and weight bases with tolerance for
  the original single-precision arithmetic. The
  [generator](../tmp/generate_agb_ker1984_comparison_values.R) accepts a local
  fixed-form transcription; its predictions are not printed benchmarks.
- **Cross-model plausibility:** The [comparison grid](../tmp/agb_ker1984_comparison_values.csv)
  reports matched component weights in kg. Only species and sizes within
  Ker (1980)'s published DBH limits were compared with that model. Ker (1984)
  total biomass differs from Lambert–Ung by −19.2% to +17.6% for DBH only
  (largest deficit: 32 cm red maple, −92.7 kg) and −13.1% to +50.4% for
  DBH plus height (largest relative excess: 8 cm by 7 m red spruce, +5.2 kg).
  Relative to Ker (1980), DBH-only totals differ by −7.2% to +27.8% oven-dry
  and −17.0% to +28.2% fresh. The largest fresh differences occur for jack
  pine: +8.3 kg at 8 cm and −129.8 kg at 32 cm. The largest relative
  component difference from Lambert–Ung is oven-dry branch mass of red
  spruce at 8 cm: +607% (+2.75 kg) for DBH only and +593% (+2.91 kg) with
  height. Against Ker (1980), at 8 cm white birch has +110% (+2.63 kg)
  oven-dry branch mass and +100% (+6.31 kg) fresh crown mass. These are
  comparisons between fits, not fidelity benchmarks.
