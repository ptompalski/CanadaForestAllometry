# Regional aboveground biomass of west-central Canadian boreal trees

Predicts total aboveground dry biomass using the pooled regional
equations in Table 2 of Case and Hall (2008).

## Usage

``` r
agb_casehall2008(DBH, species)
```

## Arguments

- DBH:

  Numeric vector of diameter at breast height (cm). Values must be
  positive and finite.

- species:

  Character vector or factor of NFI species codes: `PICE.GLA`,
  `PICE.MAR`, `PINU.CON.LAT` (interior lodgepole pine), `PINU.BAN`,
  `LARI.LAR`, `ABIE.LAS`, `ABIE.BAL`, `POPU.TRE`, `POPU.BAL`, or
  `BETU.PAP`. Compact codes such as `PICEMAR` are accepted.

## Value

A tibble with `agb_total`, in kg of dry biomass per tree.

## Details

Length-one inputs are recycled to the common length. DBH values outside
the species' observed range in Table 1 return extrapolated predictions
with a warning. The tabulated bias correction factor is applied once as
a multiplier after transforming predictions back to kg.

## References

Case, B. S., and Hall, R. J. (2008). Assessing prediction errors of
generalized tree biomass and volume equations for the boreal forest
region of west-central Canada. Canadian Journal of Forest Research, 38,
878–889. [doi:10.1139/X07-212](https://doi.org/10.1139/X07-212) .
Erratum (Figure 2 only):
[doi:10.1139/X08-906](https://doi.org/10.1139/X08-906) .

## See also

[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for national biomass equations.

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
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
agb_casehall2008(c(15, 25), c("PICE.MAR", "PINU.CON.LAT"))
#> # A tibble: 2 × 1
#>   agb_total
#>       <dbl>
#> 1      64.6
#> 2     204. 
```
