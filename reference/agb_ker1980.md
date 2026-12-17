# Aboveground tree biomass in Cumberland County, Nova Scotia

Predicts oven-dry or fresh aboveground weight using the corrected
DBH-only equations for ten tree species in Ker (1980), Tables 1–10.

## Usage

``` r
agb_ker1980(DBH, species, weight_basis = c("oven_dry", "fresh"))
```

## Arguments

- DBH:

  Numeric vector of diameters outside bark at 1.3 m above ground, in cm.
  Values must be positive and finite.

- species:

  Character vector of NFI species codes. Supported codes are `ABIE.BAL`,
  `PICE.GLA`, `PICE.MAR`, `PINU.BAN`, `PINU.RES`, `LARI.LAR`,
  `ACER.RUB`, `BETU.PAP`, `POPU.TRE`, and `BETU.POP`. Compact codes such
  as `"ABIEBAL"` are also accepted.

- weight_basis:

  One of `"oven_dry"` (default) or `"fresh"`.

## Value

A tibble with `agb_stem_wood`, `agb_stem_bark`, `agb_stem`,
`agb_branches`, `agb_foliage`, `agb_crown`, and `agb_total`, in kg per
tree on the requested weight basis. Fresh branch and foliage weights are
`NA` because separate equations were not published for them.

## Details

The source's correction factor is applied after exponentiating the
fitted log weight. Whole-stem, whole-crown, and total weights are
independently fitted, so they need not equal sums of their components.
Predictions outside the species-specific DBH ranges reported in Tables
1–10 are returned with an extrapolation warning. `DBH` and `species`
must have a common length or length one (recycled).

## References

Ker, M. F. (1980). Tree biomass equations for ten major species in
Cumberland County, Nova Scotia. Information Report M-X-108. Canadian
Forestry Service, Maritimes Forest Research Centre, Fredericton, NB.

## See also

[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for national biomass equations.

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_ker1980(c(10, 20), "ABIE.BAL")
#> # A tibble: 2 × 7
#>   agb_stem_wood agb_stem_bark agb_stem agb_branches agb_foliage agb_crown
#>           <dbl>         <dbl>    <dbl>        <dbl>       <dbl>     <dbl>
#> 1          11.0          2.21     13.2         4.56        3.06      7.67
#> 2          58.9         10.4      69.5        15.6         9.75     25.7 
#> # ℹ 1 more variable: agb_total <dbl>
agb_ker1980(15, c("PICE.GLA", "BETU.PAP"), weight_basis = "fresh")
#> # A tibble: 2 × 7
#>   agb_stem_wood agb_stem_bark agb_stem agb_branches agb_foliage agb_crown
#>           <dbl>         <dbl>    <dbl>        <dbl>       <dbl>     <dbl>
#> 1          64.7          9.37     74.3           NA          NA      39.1
#> 2          93.7         16.0     110.            NA          NA      28.1
#> # ℹ 1 more variable: agb_total <dbl>
```
