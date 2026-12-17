# Tree biomass from Xing et al. (2019)

Predicts oven-dry biomass for mature upland trees in the Lower Boreal
Highlands of northwestern Alberta using DBH alone or with total height.

## Usage

``` r
agb_xing2019(
  DBH,
  height = NULL,
  species,
  variant = c("separate", "additive_aboveground", "additive_total")
)
```

## Arguments

- DBH:

  Numeric stem diameter at breast height (cm), greater than zero.

- height:

  Optional numeric total tree height (m), at least 1.3 m when supplied.
  Rows with missing height use the DBH-only equation.

- species:

  NFI species codes: `PICE.GLA` (white spruce), `POPU.TRE` (trembling
  aspen), or `POPU.BAL` (balsam poplar). Compact codes are accepted.
  Balsam poplar is supported only by `variant = "separate"`.

- variant:

  One of `"separate"` (default; main Tables 1–2),
  `"additive_aboveground"` (Supplement B, Tables S2.1–S2.2), or
  `"additive_total"` (Supplement B, Tables S2.3–S2.4).

## Value

A tibble with `agb_stem`, `agb_branches`, `agb_foliage`, `agb_total`,
`belowground_biomass`, and `total_biomass` in kg per tree. `agb_total`
sums the three aboveground components. `total_biomass` adds belowground
biomass (stump and roots as sampled by the authors). The last two
columns are `NA` for `"additive_aboveground"`.

## Details

Inputs must have a common length or length one (recycled). A zero-length
height vector returns zero rows when the other inputs are scalar or
empty. Each component is back-transformed without a log-bias correction,
as in the source. The calibration samples occupied DBH classes spanning
10–40 cm for white spruce, 15–40 cm for trembling aspen, and 20–45 cm
for balsam poplar. These are class bounds, not exact observed limits.
Roots were sampled within 1 m of the stem pith.

## References

Xing, D., Bergeron, J. A. C., Solarik, K. A., Tomm, B., Macdonald, S.
E., Spence, J. R., and He, F. (2019). Challenges in estimating forest
biomass: use of allometric equations for three boreal tree species.
Canadian Journal of Forest Research, 49(12), 1613–1622.
[doi:10.1139/cjfr-2019-0258](https://doi.org/10.1139/cjfr-2019-0258) .

## See also

[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for national aboveground biomass equations.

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
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_xing2019(
  DBH = c(25, 30),
  height = c(22, NA),
  species = c("PICE.GLA", "POPU.BAL")
)
#> # A tibble: 2 × 6
#>   agb_stem agb_branches agb_foliage agb_total belowground_biomass total_biomass
#>      <dbl>        <dbl>       <dbl>     <dbl>               <dbl>         <dbl>
#> 1     192.         26.5       18.8       238.                53.1          291.
#> 2     261.         23.9        3.58      289.                46.5          335.
agb_xing2019(25, 24, "POPU.TRE", variant = "additive_total")
#> # A tibble: 1 × 6
#>   agb_stem agb_branches agb_foliage agb_total belowground_biomass total_biomass
#>      <dbl>        <dbl>       <dbl>     <dbl>               <dbl>         <dbl>
#> 1     232.         19.9        2.34      255.                45.1          300.
```
