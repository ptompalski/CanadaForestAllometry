# Aboveground tree biomass in central Nova Scotia

Predicts oven-dry or fresh aboveground weight using the corrected
DBH-only equations for ten tree species in Freedman et al. (1982),
Tables 6a-15a.

## Usage

``` r
agb_freedman1982(DBH, species, weight_basis = c("oven_dry", "fresh"))
```

## Arguments

- DBH:

  Numeric vector of diameters at breast height in cm. Values must be
  positive and finite.

- species:

  Character vector of NFI species codes. Supported codes are `ABIE.BAL`,
  `PICE.GLA`, `PICE.MAR`, `PICE.RUB`, `ACER.RUB`, `ACER.SAH`,
  `BETU.ALL`, `BETU.PAP`, `POPU.GRA`, and `POPU.TRE`. Compact codes such
  as `"ABIEBAL"` are also accepted.

- weight_basis:

  One of `"oven_dry"` (default) or `"fresh"`.

## Value

A tibble with weights in kg per tree: `agb_merch_stem_wood`,
`agb_merch_stem_bark`, `agb_merch_stem`, `agb_stem_wood`,
`agb_stem_bark`, `agb_stem`, `agb_dead_branches`, `agb_live_branches`,
`agb_foliage`, `agb_crown_1`, `agb_crown_2`, and `agb_total`. Components
without a published fit are `NA`. Fresh fits are available only for
merchantable stem, unmerchantable crown, and total aboveground weight.
Oven-dry whole-stem, dead-branch, and crown 2 fits are published only
for softwoods.

## Details

The source's printed correction factor multiplies the exponentiated log
weight. Total biomass and components are fitted independently and are
not forced to add up.

Softwood crown 1 is foliage plus all branches; softwood crown 2 also
includes the unmerchantable stem. Hardwood crown 1 is the unmerchantable
crown, and hardwood live-branch and crown estimates include
unmerchantable wood under 8 cm diameter. The source used an 8 cm
merchantable diameter limit; the function evaluates the published fits
without imposing a DBH cutoff or determining merchantability.

Values outside the species-specific overall sample DBH ranges (Table 2)
return extrapolated predictions with a warning. Those ranges do not
describe the smaller merchantable-stem calibration subsets. `DBH` and
`species` must have a common length or length one (recycled).

## References

Freedman, B., Duinker, P. N., Barclay, H., Morash, R., and Prager, U.
(1982). Forest Biomass and Nutrient Studies in Central Nova Scotia,
Part 1. Information Report M-X-134. Maritimes Forest Research Centre,
Canadian Forestry Service, Fredericton, New Brunswick.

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
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_freedman1982(c(10, 20), "ACER.RUB")
#> # A tibble: 2 × 12
#>   agb_merch_stem_wood agb_merch_stem_bark agb_merch_stem agb_stem_wood
#>                 <dbl>               <dbl>          <dbl>         <dbl>
#> 1                16.9                2.71           19.6            NA
#> 2               104.                14.0           118.             NA
#> # ℹ 8 more variables: agb_stem_bark <dbl>, agb_stem <dbl>,
#> #   agb_dead_branches <dbl>, agb_live_branches <dbl>, agb_foliage <dbl>,
#> #   agb_crown_1 <dbl>, agb_crown_2 <dbl>, agb_total <dbl>
agb_freedman1982(15, c("PICE.GLA", "BETU.PAP"), weight_basis = "fresh")
#> # A tibble: 2 × 12
#>   agb_merch_stem_wood agb_merch_stem_bark agb_merch_stem agb_stem_wood
#>                 <dbl>               <dbl>          <dbl>         <dbl>
#> 1                  NA                  NA           82.8            NA
#> 2                  NA                  NA           92.6            NA
#> # ℹ 8 more variables: agb_stem_bark <dbl>, agb_stem <dbl>,
#> #   agb_dead_branches <dbl>, agb_live_branches <dbl>, agb_foliage <dbl>,
#> #   agb_crown_1 <dbl>, agb_crown_2 <dbl>, agb_total <dbl>
```
