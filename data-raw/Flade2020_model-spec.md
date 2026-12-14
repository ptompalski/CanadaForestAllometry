# Model spec: `agb_flade2020`

Reviewed source extraction and implementation notes.

## Source

- Flade, L., Hopkinson, C., and Chasmer, L. (2020). Allometric Equations for Shrub and Short-Stature Tree Aboveground Biomass within Boreal Ecosystems of Northwestern Canada. *Forests*, 11(11), 1207. [doi:10.3390/f11111207](https://doi.org/10.3390/f11111207).
- Proposed citation key: `Flade2020`. Model family: `agb`.
- Main article: `sources/biomass_equations/flade-et-al-2020-shrub-and-short-stature-tree-biomass.pdf`.
- Supplement: `sources/biomass_equations/flade-et-al-2020-supplement.zip` (`forests-977999-supplementary.docx`).

## Scope and applicability

These are individual-plant equations for oven-dry **total** aboveground biomass, not component, belowground, or stand-level equations. Shrubs were sampled in peatlands and upland forests of the Taiga Plains and Taiga Shield, Northwest Territories (Table 1; §§2.1–2.2). Short trees were sampled near Fort Liard in the Taiga Plains (§2.3; Table 1), with a sampling height limit of 4.5 m. The multispecies tree fit pools taxa, not two observed tree ecozones: §2.5 describes pooling across ecoregions, but Table 1 reports tree samples only in the Taiga Plains. Treat regional transfer and sizes beyond the observed ranges as extrapolation, not as validated use.

Table S1 (captioned “Table 1” in the DOCX) gives observed shrub volume ranges (m³): *Alnus* 0.004–10.4; *Betula* 0.004–3.8; *Dasiphora* 0.004–1.3; *Salix* 0.004–10.4; *Shepherdia* 0.001–4.4; pooled 0.004–10.4 as printed. The pooled minimum is higher than the *Shepherdia* minimum; do not treat it as an enforced bound. Pooled maximum basal diameter spans 0.2–3.5 cm. Maximum **height** ranges in S1 are not maximum **stem length** ranges. S1 does not tabulate shrub basal cross-sectional area or stem length limits, or volume limits by ecozone.

Table S2 gives observed diameters at 0.3 m (cm): *Betula papyrifera* 0.3–2.4; *Picea glauca* 0.3–4.8; *P. mariana* 0.3–4.9; *Populus balsamifera* 0.1–2.3; *P. tremuloides* 0.1–2.2; pooled spruces 0.3–4.9; pooled hardwoods 0.1–2.4; all trees 0.1–4.9. Area bounds can be derived by converting these endpoints, not by using the separate DBH column. Pooled tree maximum heights were 0.2–4.2 m; these are not hard stem-length limits. No combined-model calibration limits are tabulated. An age basis and base age do not apply.

## Variables and units

| Candidate predictor key | Unit | Source measurement per individual |
|---|---|---|
| `shrub_volume` | m³ | Maximum shrub height × line-intercept cover (upper foliage extent parallel to transect) × width (perpendicular extent), all in m (§2.2, Eq. 1). This is not woody stem volume. |
| `basal_area` | cm² | For a shrub, sum the basal cross-sectional areas of its individual stems, `sum(pi * (d / 2)^2)` with each basal diameter `d` in cm (§2.2, Table 2). Not stand basal area or the area of only the largest stem. |
| `max_basal_diameter` | cm | Basal diameter of the shrub's thickest stem (§2.2, Table 3). The thickest stem need not be the longest. |
| `diameter_at_0_3m` | cm | Tree stem diameter 0.30 m along the stem from the average ground surface (§2.3, Table 5). Not `DBH` and not necessarily vertical height above ground. |
| `area_at_0_3m` | cm² | Tree cross-sectional area at the same 0.30 m position, `pi * (d / 2)^2` from the diameter in cm (§2.3, Table 5). |
| `cross_sectional_area` | cm² | Combined shrub/tree model: use summed basal area for a shrub and area at the 0.30 m position for a tree (§3.5, Table 7). The pooled fit is still applied to one plant at a time. |
| `stem_length` | m | Longest stem for shrubs (§2.2, Table 3); measured stem length for trees (§2.3, Table 5). Table 7 and Fig. 5a label the combined predictor “Stem length”; the extraction assumes the same plant-type-specific measurements, not vertical heights. Confirm at review. |

The source response `y` is dry mass in grams per plant. Dead shrub stems and dead tree branches were not included; twigs and fruits were included with foliage and bark with tree stems (§§2.2–2.3). The proposed package `agb_total` would use kg per plant, matching the existing AGB functions; convert the final prediction from g to kg, not the coefficients.

## Equations

For a selected fit, `x` is **one** positive predictor from the table above. `beta` is the published scale coefficient on the native predictor and response scales; `alpha` is its exponent. `cf` is dimensionless.

| Fit | Source form | Prediction |
|---|---|---|
| LLR (not in scope) | `ln(y) = ln(beta) + alpha * ln(x)` (Eq. 2) | `y = beta * x^alpha` (Eq. 3). The authors included this for comparison and recommend against uncorrected use. |
| LLRC | `ln(y) = ln(beta) + alpha * ln(x) + ln(cf)` (Eq. 4); `cf = exp(MSE / 2)` (Eq. 6), with MSE from the log-scale regression | `y = beta * x^alpha * cf` (Eq. 5). Use the tabulated `beta` and multiply by the tabulated `cf` once; retain the rounded `ln_beta` for provenance, not to recompute `beta`. The RMSE column in grams is not the MSE in Eq. 6. |
| NLS | Unweighted nonlinear least squares with additive error (§2.4) | `y = beta * x^alpha` (Eq. 7) for the fitted response; no bias multiplier or residual draw. |

Direction is predictor → AGB only. No age effects, mixed effects, or inverse equations. Sections 3.2 and 3.5 recommend LLRC with its correction factor for transferring the models. The authors report better performance for shrub volume than for the pooled shrub 1D predictors, and for tree diameter or area at 0.30 m than for tree stem length. The combined stem-length model is a lower-accuracy alternative to area, not interchangeable with it.

## Parameters and audit trail

`Flade2020_parameters.csv` contains 40 distinct parameter sets. A value's locator is the source table and page (main PDF), group and predictor row, fit, and corresponding coefficient column. The supplement has no printed page locators, so use the named table and group/fit row; `source_predictor` for S3–S5 comes from the article's descriptions of those tables.

| Source | Included fits | Rows |
|---|---|---:|
| S3 | Shrub volume: five taxon fits, two ecozone pools, and one multispecies pool, each with LLRC and NLS | 16 |
| S4 | Tree area at 0.30 m: five species fits, spruce and hardwood pools, and one multispecies pool, each with LLRC and NLS | 16 |
| S5 | Combined shrub and tree cross-sectional area, LLRC and NLS | 2 |
| Tables 3 (p. 9), 5 (p. 11), 7 (p. 14) | Pooled NLS alternatives: shrub maximum stem length, maximum basal diameter, and basal area; tree stem length and diameter at 0.30 m; combined stem length | 6 |

The supplement supplies the higher-precision coefficients for overlapping pooled fits. Do not retain duplicate rounded main-table rows. Main-table LLRC alternatives without a published `cf` for that same predictor are excluded; do not borrow a correction factor from another fit. The main-table alternatives have only prediction coefficients in the CSV; the supplemental rows also preserve the published standard errors (NLS only), RMSE, and R². Blank numeric cells are not zeros.

The PDF coefficient tables were read from 300-dpi crops (no OCR), saved locally as `tmp/flade-table-{3,5,7}.png`. The DOCX supplement was read as structured Word table cells preserving the group rows and fit columns, not as flattened PDF text.

### Taxon and pool mapping

| Source group | Package NFI code or mapping note |
|---|---|
| *Alnus* spp.; *Betula* spp.; *Salix* spp. | `ALNU.SPP`, `BETU.SPP`, `SALI.SPP`, respectively; shrub fits only. |
| *Dasiphora fruticosa*; *Shepherdia canadensis* | No matching entry in `species_dictionary`, including a check for *Potentilla fruticosa*. Leave `nfi_species` blank pending review; retain the scientific names as distinct source selectors, not a pooled fallback. |
| *Betula papyrifera*; *Picea glauca*; *Picea mariana*; *Populus balsamifera*; *Populus tremuloides* | `BETU.PAP`, `PICE.GLA`, `PICE.MAR`, `POPU.BAL`, `POPU.TRE`, respectively. |
| Softwood (*Picea* spp.); Hardwood | `PICE.SPP` is a pool of the sampled white and black spruces. Hardwood is a named pool of the sampled paper birch and two poplars, not a taxon code. Do not apply either pool automatically to every Canadian softwood or hardwood. |
| Pooled Taiga Plains; Pooled Taiga Shield | Shrub-only pools with the named `ecozone`. |
| Multispecies shrubs; multispecies trees; general shrubs and trees | Distinct named pools without an NFI code. Do not confuse an unknown species with a request for a pooled fit. |

### Flags for review

- The supplement captions describe S4 and S5 as volume-based. The article explicitly identifies S4 as tree cross-sectional area at 0.30 m (§§3, 3.4) and defines the general cross-sectional-area fit (§3.5). The pooled S4 and S5 coefficients also match their respective cross-sectional-area rows in Tables 5 and 7 to printed precision. The extraction uses those area definitions, not volume.
- Figure 4b's dashed curve labeled NLS appears inconsistent with Table 5: at 4 cm the tabulated NLS fit predicts about 1,836 g, higher than the dashed curve and closer to the dash-dot curve. Keep the table coefficients; do not infer revised coefficients from the figure. The figure is not a reliable numerical oracle without clarification.
- Supplement S1/S2 and main Table 1 list 206 shrubs and 105 trees, while §3 says 205 and 106. This affects the reported sample counts, not the coefficient transcription. No coefficient cell in the approved extraction was illegible.

## Benchmark plan

**No exact source benchmark.** The paper provides fitted curves (Figs. 3–5), measured-vs-fitted plots (Fig. 6), descriptive sample ranges (S1–S2), and aggregate fit statistics (main Tables 2, 4, 6 and supplementary S6–S7), but no tabulated predictor/prediction pairs or worked predictions. Use the plots as qualitative checks only; see the Figure 4b discrepancy above.

**Tier 2 (plausibility):** compare the tree fits with `agb_lambert_ung()` for the five shared species on measured or explicitly constructed small trees tall enough to have both a diameter at 0.30 m and a separate DBH. For the height-based Lambert–Ung equations supply **total** tree height, not height above breast height. Report absolute and relative AGB differences in kg and whether each model increases across representative size gradients; do not require the two models to agree within a fixed percentage. Never substitute diameter at 0.30 m for DBH. `agb_xing2019()` overlaps for three taxa but its calibration DBH classes start at 10 cm or above, outside the Flade sample, so it is not an in-domain comparator. No equivalent shrub or combined model exists in the package; check positivity, monotonicity and scaling within the published sample envelope where available.

The [comparison grid](../tmp/agb_flade2020_comparison_values.csv) contains three constructed trees per species, each evaluated with both Flade variants and the Lambert–Ung DBH–height equations. Both models predict increasing biomass along every size gradient. In the smallest cases, the Flade LLRC fit is 79–151% higher (0.015–0.170 kg); in the largest cases it is 5–28% lower (0.025–0.363 kg). Across the full grid the NLS fit ranges from 3.4% lower to 94.6% higher. Its largest absolute difference is +0.726 kg for the largest black spruce case. These results depend on the constructed pairs of DBH and diameter at 0.30 m and are not estimates of bias on field data.

The tests also check the prediction arithmetic for each predictor pathway and both fits, including the LLRC multiplier, the relationship between the pooled tree diameter and area fits, and the final g-to-kg conversion. Predictions computed from the transcribed coefficients check implementation arithmetic, not independent fidelity.
