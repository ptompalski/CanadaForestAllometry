# Aboveground tree biomass in New Brunswick and Nova Scotia

Predicts fresh or oven-dry live aboveground biomass using the additive
system in Ker (1984), Table 2 and Appendix I.

## Usage

``` r
agb_ker1984(
  DBH,
  height = NULL,
  species,
  variant = if (is.null(height)) "dbh" else "dbh_height",
  weight_basis = c("oven_dry", "fresh")
)
```

## Arguments

- DBH:

  Numeric vector of diameters outside bark at 1.30 m above ground,
  in cm. Values must be positive and finite.

- height:

  Numeric vector of finite total tree heights of at least 1.30 m.
  Required for `"dbh_height"`; leave `NULL` for `"dbh"`.

- species:

  Character vector or factor of NFI species codes: `ABIE.BAL`,
  `PICE.GLA`, `PICE.RUB`, `PICE.MAR`, `PINU.BAN`, `ACER.RUB`,
  `BETU.PAP`, or `POPU.TRE`. Compact codes are accepted. Red and black
  spruce use the same fit.

- variant:

  One of `"dbh"` or `"dbh_height"`. Defaults to `"dbh"` when `height` is
  `NULL` and to `"dbh_height"` otherwise.

- weight_basis:

  One of `"oven_dry"` (default) or `"fresh"`.

## Value

A tibble with `agb_stem_wood`, `agb_stem_bark`, `agb_stem`,
`agb_branches`, `agb_foliage`, `agb_crown`, and `agb_total`, in kg per
tree. Stem estimates include the stump and top.

## Details

Tree inputs must have a common length or length one (recycled). For
crown components without a DBH-and-height fit, the source uses the
DBH-only coefficients. Fresh crown weight is apportioned using the
predicted oven-dry branch and foliage proportions. Oven-dry total is the
sum of bole and crown, not the independently fitted total in Tables
10–16.

Exact species-specific sample minima and maxima are not reported. The
function warns if a predicted component is negative or if its fresh
weight is below its oven-dry weight, and returns the predictions
unchanged.

## References

Ker, M. F. (1984). Biomass equations for seven major Maritimes tree
species. Information Report M-X-148. Canadian Forestry Service,
Maritimes Forest Research Centre, Fredericton, NB.

## See also

[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md)
for Cumberland County, Nova Scotia, and
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for national biomass equations.

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_ker1984(c(12, 24), species = "ABIE.BAL")
#> # A tibble: 2 × 7
#>   agb_stem_wood agb_stem_bark agb_stem agb_branches agb_foliage agb_crown
#>           <dbl>         <dbl>    <dbl>        <dbl>       <dbl>     <dbl>
#> 1          19.4          3.00     22.4         8.81        5.91      14.7
#> 2          95.2         18.0     113.         31.5        18.4       50.0
#> # ℹ 1 more variable: agb_total <dbl>
agb_ker1984(20, 13, c("PICE.GLA", "ACER.RUB"), weight_basis = "fresh")
#> # A tibble: 2 × 7
#>   agb_stem_wood agb_stem_bark agb_stem agb_branches agb_foliage agb_crown
#>           <dbl>         <dbl>    <dbl>        <dbl>       <dbl>     <dbl>
#> 1          152.          20.6     173.         47.0       27.8       74.8
#> 2          137.          21.8     159.         58.7        7.98      66.6
#> # ℹ 1 more variable: agb_total <dbl>
```
