# Model spec: `agb_campbell1985()`

Status: approved extraction; implemented as `agb_campbell1985()`.

## Source

- **Citation:** Campbell, J. S., Lieffers, V. J., and Pielou, E. C. (1985).
  Regression equations for estimating single tree biomass of trembling aspen:
  Assessing their applicability to more than one population. *Forest Ecology
  and Management*, 11, 283–295.
- **BibTeX key:** `Campbell1985`
- **Document:** `sources/biomass_equations/Campbell et al. - 1985 - Regression equations for estimating single tree biomass of trembling aspen Assessing their applicab.pdf`
- **Family:** Aboveground biomass (`agb_`).

## Scope and applicability

Trembling aspen (*Populus tremuloides* Michx.; NFI `POPU.TRE`) only. Both
equation sets use the same four study populations (pp. 286–287, Table 2):

| `study_area` | Jurisdiction | Source population |
| --- | --- | --- |
| `fort_mcmurray` | `AB` | Mixedwood boreal sites centred 40 km north of Fort McMurray; sites within a 15 km radius. |
| `yukon` | `YT` | Northern boreal sites centred near Dawson City; up to 150 km between sites. |
| `carbondale_river` | `AB` | Mesic montane sites in the Carbondale River valley, south of Crowsnest Pass; sites within a 7 km radius. |
| `drywood_creek` | `AB` | Drier sites near Carbondale with more isolated, wind-pruned clones; sites within a 7 km radius. |

Require explicit study-area selection; do not interpret the fits as Alberta- or
Yukon-wide defaults. The paper cautions against transfer to dissimilar populations
and extrapolation outside the underlying sample (pp. 288–289, 292–293). It does
not tabulate per-fit DBH, height, or volume-index calibration limits. The
5.2–30.6 cm DBH and 9.5–23.1 m height ranges in Table 1 are for the northern
Alberta comparison sample, not limits for Table 2. Figure 1 shows the spread
of plotted DBH data but does not establish exact cutoffs. Do not infer numerical
cutoffs or automatic extrapolation warnings from these sources.

The response is total dry biomass of living aboveground tissue above the 15 cm
stump left at harvest (p. 287; Table 2). Subsamples were oven-dried at 90 °C
(p. 287). The model does not return component estimates.

## Variables and equations

| Symbol | Meaning | Units | Locator |
| --- | --- | --- | --- |
| `D` | Stem diameter at 1.3 m (`DBH`); positive | cm | p. 287; Table 2 footnote, p. 289 |
| `H` | Total tree height (`height`); positive, used only by set 2 | m | p. 287; Tables 1 and 3 |
| `D²H` | Volume index, not actual volume | cm²·m | p. 287 |
| `B` | Total aboveground dry biomass (`agb_total`) | kg/tree | Table 2 footnote, p. 289 |
| `SEE` | Standard error of estimate on the log scale | log scale | Table 2, p. 289 |

```text
Set 1 (dbh):        ln(B) = b0 + b1 × ln(D)
Set 2 (dbh_height): ln(B) = b0 + b1 × ln(D²H)
```

Both sets predict biomass only; `ln` is the natural logarithm. Set 2 prints the
slope term before the intercept; `b0` is the signed constant in both sets.
Use the local slopes from Table 2, not a pooled ANCOVA comparison slope. The
equations in Table 1 are from other publications and are out of scope.

For the fitted relationship, back-transform with `B = exp(ln(B))`. The authors
refer to using Sprugel's correction when appropriate in their prediction
comparisons (p. 288), but do not identify which Table 2 predictions received it.
The API multiplies by `exp(SEE² / 2)` by default using the corresponding row's
log-scale SEE to estimate mean biomass under normal, constant-variance
log-scale errors. Set `bias_correct = FALSE` to reproduce the direct
back-transformation (the conditional median under those assumptions). The
default is not a claim that the article applies the correction to all eight
fits. The published intercepts in the CSV are unchanged.

## Parameters and provenance

- **Parameter CSV:** `Campbell1985_agb_parameters.csv`, one row per study area
  and equation set, in source order. The locator is Table 2, printed p. 289
  (PDF page 7), keyed by `source_set` and `source_region`. `b0` and `b1` come
  from the Equation column; `see` and `n` come from their eponymous columns.
- **Image verification:** All rows were transcribed from the rendered Table 2
  image rather than the PDF text. In particular, the Carbondale River set 1
  slope is `2.3865` in both the Table 2 image and Figure 1 caption (p. 290);
  the text extraction of Table 2 incorrectly gives `2.8865`. No prediction
  coefficient cells remain illegible or ambiguous.
- The Fort McMurray set 1 fit statistic differs between the table and figure
  caption (0.998 vs. 0.996); it is not used for prediction and is not in the CSV.

## Benchmarks

- **DBH-only, approximate source benchmark:** Read the eight fitted-line
  intersections (not individual harvested trees) in Figure 1, p. 290, at 15 and
  20 cm DBH. The test fixture `tests/testthat/fixtures/campbell1985-figure1.csv`
  uses a 150 dpi page rendering: the 10 and 30 cm ticks were at about x = 311
  and 617 pixels, and the 0 and 400 kg ticks at y = 1049 and 443 pixels.
  Uncorrected predictions are compared to readings rounded to the nearest kg,
  allowing 4 kg for line and tick reading uncertainty. The figure cannot
  reliably distinguish direct from bias-corrected predictions.
- **DBH plus height, no source benchmark:** The paper provides aggregate
  accuracies (p. 289) but not the individual trees needed to reproduce them.
  Check positive, increasing predictions with DBH   and height and compare
  `POPU.TRE` predictions with `agb_lambert_ung()` at plausible paired DBH and
  heights. This is a plausibility check, not fidelity evidence.
- **Cross-model comparison for both forms:** Compare the DBH-only predictions
  with `agb_casehall2008()` (west-central boreal) and the matching DBH-only
  `agb_lambert_ung()` fit (national), and compare DBH-plus-height predictions
  with the corresponding national fit. Report differences in kg and percent
  by study area and tree size rather than assuming the local and generalized
  fits agree. These comparisons do not define calibration limits.

The [comparison grid](../tmp/agb_campbell1985_comparison_values.csv) covers
15–25 cm DBH with illustrative heights based on Table 3 mean DBH/height ratios.
The eight Figure 1 readings differed from uncorrected predictions by at most
2.11 kg. Relative differences below use Campbell's default bias correction and
are expressed as a percentage of the comparator:

| Study area | DBH vs. Lambert–Ung | DBH vs. Case–Hall | DBH + height vs. Lambert–Ung |
| --- | ---: | ---: | ---: |
| Fort McMurray | +5.0% to +5.8% | +17.6% to +23.1% | +1.5% to +3.1% |
| Yukon | −8.0% to −3.3% | +3.0% to +12.6% | −14.0% to −3.1% |
| Carbondale River | −29.2% to −26.9% | −20.7% to −14.9% | −9.1% to −4.8% |
| Drywood Creek | −42.3% to −37.0% | −35.4% to −26.7% | −6.3% to +3.8% |

The largest gap was at 25 cm DBH in Drywood Creek: 103.2 kg below Lambert–Ung
and 77.2 kg below Case–Hall for the DBH-only fits. With height, the largest
gap was 46.4 kg below Lambert–Ung for the 25 cm, 29 m Yukon example.
