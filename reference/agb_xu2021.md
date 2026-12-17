# Climate-based aboveground biomass from Xu et al. (2021)

Predicts total oven-dry aboveground biomass for trembling aspen and
tamarack using diameter at breast height and a species-specific site
climate predictor. Implements equations 13 and 14 of Xu et al. (2021).

## Usage

``` r
agb_xu2021(DBH, species, FFP = NULL, MAT = NULL)
```

## Arguments

- DBH:

  Numeric stem diameter at breast height (cm), greater than zero.

- species:

  NFI species codes: `POPU.TRE` (trembling aspen) or `LARI.LAR`
  (tamarack). Compact codes such as `POPUTRE` are also accepted.

- FFP:

  Numeric site frost-free period (days). Required and nonnegative for
  trembling aspen rows; ignored for tamarack rows.

- MAT:

  Numeric site mean annual temperature (degrees Celsius), required for
  tamarack rows and ignored for trembling aspen rows.

## Value

A tibble with one column, `agb_total`, giving total oven-dry aboveground
biomass (kg per tree) in input order.

## Details

The model was calibrated using 1961–1990 site normals from ClimateNA
5.1. The observed ranges were 1.5–47.2 cm DBH and 40–122 days FFP for
trembling aspen, and 1.9–44.5 cm DBH and -3.8 to 6.6 degrees Celsius MAT
for tamarack. Predictions outside these ranges are extrapolated with a
warning.

Inputs must have a common length or length one (recycled). A zero-length
climate vector returns zero rows when the other inputs are scalar or
empty. Use `NA` in the climate vector where that predictor is not used.
Height is not required, and biomass components are not estimated.

## References

Xu, K., Jiang, J., and He, F. (2021). Climate-based allometric biomass
equations for five major Canadian timber species. Canadian Journal of
Forest Research, 51, 1633–1642.
[doi:10.1139/cjfr-2020-0485](https://doi.org/10.1139/cjfr-2020-0485) .

## See also

[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for estimates without climate inputs.

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md)

## Examples

``` r
agb_xu2021(20, "POPU.TRE", FFP = 80)
#> # A tibble: 1 × 1
#>   agb_total
#>       <dbl>
#> 1      124.
agb_xu2021(
  DBH = c(20, 30),
  species = c("POPU.TRE", "LARI.LAR"),
  FFP = c(80, NA),
  MAT = c(NA, 2)
)
#> # A tibble: 2 × 1
#>   agb_total
#>       <dbl>
#> 1      124.
#> 2      337.
```
