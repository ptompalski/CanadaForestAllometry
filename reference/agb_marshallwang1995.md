# Aboveground biomass of interior Douglas-fir

Predicts individual-tree oven-dry biomass from the four equation sets in
sections 3.2–3.5 of Marshall and Wang (1995), fitted to uneven-aged
interior Douglas-fir near Williams Lake, British Columbia.

## Usage

``` r
agb_marshallwang1995(
  DBH,
  height,
  species = "PSEU.MEN.GLA",
  crown_width = NULL,
  variant = c("dbh_height", "psp", "additive", "no_intercept")
)
```

## Arguments

- DBH:

  Numeric vector of outside-bark diameter at breast height (cm). Values
  must be positive and finite.

- height:

  Numeric vector of total tree height (m), at least 1.3 m.

- species:

  Character vector or factor of NFI species codes. Only interior
  Douglas-fir (`"PSEU.MEN.GLA"`, the default) is supported; compact
  `"PSEUMENGLA"` is also accepted.

- crown_width:

  Numeric vector of mean crown width (m), positive and finite. Required
  for the `"psp"` variant; otherwise leave `NULL`.

- variant:

  One of `"dbh_height"` (default; section 3.3), `"psp"` (permanent
  sample plot predictors; section 3.2), `"additive"` (section 3.4), or
  `"no_intercept"` (small-tree equations; section 3.5).

## Value

A tibble with `agb_stem_wood`, `agb_stem_bark`, `agb_branches` (living
branches), `agb_foliage` (living needles), `agb_stump_wood`,
`agb_stump_bark`, `agb_crown`, and `agb_total` (including the stump),
all in kg of oven-dry biomass per tree.

## Details

Length-one tree inputs are recycled to the common length. The
`"additive"` fit sums component estimates for crown and total; the other
variants use separate crown and total equations. These are standalone
fits: the component-specific switching rules in the report's plot
analysis are not applied.

Predictions outside the observed ranges (DBH 5.4–53.7 cm, height
5.7–31.1 m, or crown width 1.55–7.95 m for `"psp"`) are extrapolated
with a warning. The authors recommend the `"no_intercept"` fit for small
trees, but did not sample trees below 5.4 cm DBH. Negative predictions
from the published equations are returned unchanged with a warning.

## References

Marshall, P. L., and Wang, Y. (1995). Above Ground Tree Biomass of
Interior Uneven-Aged Douglas-Fir Stands. Working Paper WP-1.5-003.
Canada–British Columbia Partnership Agreement on Forest Resource
Development (FRDA II).

## See also

[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for national biomass equations.

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_marshallwang1995(c(20, 35), c(15, 25))
#> # A tibble: 2 × 8
#>   agb_stem_wood agb_stem_bark agb_branches agb_foliage agb_stump_wood
#>           <dbl>         <dbl>        <dbl>       <dbl>          <dbl>
#> 1          85.9          22.8         9.43        11.6           4.29
#> 2         464.           96.2       115.          33.8          12.9 
#> # ℹ 3 more variables: agb_stump_bark <dbl>, agb_crown <dbl>, agb_total <dbl>
agb_marshallwang1995(20, 15, crown_width = 3, variant = "psp")
#> # A tibble: 1 × 8
#>   agb_stem_wood agb_stem_bark agb_branches agb_foliage agb_stump_wood
#>           <dbl>         <dbl>        <dbl>       <dbl>          <dbl>
#> 1          85.7          22.4         2.96        10.1           4.31
#> # ℹ 3 more variables: agb_stump_bark <dbl>, agb_crown <dbl>, agb_total <dbl>
```
