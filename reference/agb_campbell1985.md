# Aboveground biomass of trembling aspen in four western Canadian study areas

Predicts total dry biomass from the DBH-only or DBH-plus-height
equations in Table 2 of Campbell et al. (1985).

## Usage

``` r
agb_campbell1985(
  DBH,
  height = NULL,
  species = "POPU.TRE",
  study_area,
  variant = if (is.null(height)) "dbh" else "dbh_height",
  bias_correct = TRUE
)
```

## Arguments

- DBH:

  Numeric vector of stem diameter at 1.3 m (cm), positive and finite.

- height:

  Numeric vector of finite total tree height (m), at least 1.3 m.
  Required for `"dbh_height"`; leave `NULL` for `"dbh"`.

- species:

  Character vector or factor of NFI species codes. Only trembling aspen
  (`"POPU.TRE"`, the default) is supported; compact `"POPUTRE"` is
  accepted.

- study_area:

  Character vector selecting the local fits: `"fort_mcmurray"`,
  `"yukon"` (near Dawson City), `"carbondale_river"`, or
  `"drywood_creek"`. The other three areas are in Alberta.

- variant:

  One of `"dbh"` (Table 2 set 1) or `"dbh_height"` (Table 2 set 2).
  Defaults to `"dbh"` when `height` is `NULL` and to `"dbh_height"`
  otherwise.

- bias_correct:

  Scalar logical. The default (`TRUE`) estimates mean biomass by
  multiplying the back-transformed prediction by `exp(SEE^2 / 2)`,
  assuming normal errors with constant variance on the log scale. `SEE`
  is the fit's log-scale standard error of estimate. Use `FALSE` to
  directly exponentiate the fitted equation, which estimates the median
  under those assumptions.

## Value

A tibble with `agb_total`, in kg of dry biomass per tree, excluding the
15 cm stump left at harvest.

## Details

Length-one tree inputs are recycled to the common length. These are
local fits, not province- or territory-wide equations. The paper does
not tabulate calibration limits for individual fits, so the function
does not warn about extrapolation. The authors cite log-bias correction
for their prediction comparisons but do not identify which Table 2
predictions received it.

## References

Campbell, J. S., Lieffers, V. J., and Pielou, E. C. (1985). Regression
equations for estimating single tree biomass of trembling aspen:
Assessing their applicability to more than one population. Forest
Ecology and Management, 11, 283–295.

## See also

[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_campbell1985(c(15, 20), study_area = "yukon")
#> # A tibble: 2 × 1
#>   agb_total
#>       <dbl>
#> 1      67.5
#> 2     133. 
agb_campbell1985(20, 15, study_area = "drywood_creek", variant = "dbh_height")
#> # A tibble: 1 × 1
#>   agb_total
#>       <dbl>
#> 1      125.
```
