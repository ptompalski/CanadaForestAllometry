# Scott and Voorhis (1986) site index model

Unified, vectorized implementation of the Scott and Voorhis (1986)
site-index equation for northeastern species.

## Usage

``` r
si_scottvoorhis1986(
  age,
  height = NULL,
  si = NULL,
  species,
  convert_to_total_age = FALSE
)
```

## Arguments

- age:

  Numeric vector. Total age (years) when `convert_to_total_age` is
  `FALSE`; breast-height age when it is `TRUE`.

- height:

  Optional numeric vector. Total tree height (m). If provided, `si` is
  predicted.

- si:

  Optional numeric vector. Site index (m, total height at 50 years total
  age). If provided, `height` is predicted.

- species:

  Character vector of species codes (e.g., `"ABIE.BAL"`).

- convert_to_total_age:

  Logical scalar. If `TRUE`, converts breast-height age to total age
  internally using the Scott and Voorhis age-to-breast-height relation
  (source-consistent behavior). If `FALSE` (default), takes total `age`
  directly in the height equation.

## Value

A tibble with columns:

- height:

  Predicted height (m), returned when input `si` is provided.

- si:

  Predicted site index (m), returned when input `height` is provided.

## Details

**Model scope (species coverage):** this implementation includes
parameter sets for 19 species:
`ABIE.BAL, PICE.GLA, PICE.MAR, PICE.RUB, PINU.BAN, PINU.ECH, PINU.RES, PINU.STR, PINU.TAE, PINU.VIR, THUJ.OCC, ACER.SAH, BETU.ALL, BETU.PAP, FRAX.AME, LIQU.STY, LIRI.TUL, POPU.GRA, QUER.ALB`.

**Geographic use (Canada):** the model is intended for northeastern U.S.
forest conditions. The white pine curve uses the same Frothingham (1914)
New Hampshire data as Parresol and Vissage (1998); it does not provide
independent geographic validation for Canada. Canadian model discovery
and
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
omit shortleaf pine, loblolly pine, Virginia pine and sweetgum, and list
yellow-poplar only for Ontario. Direct calls retain all 19 parameter
sets.

**Age definition note:** `age` is total age by default
(`convert_to_total_age = FALSE`). With `convert_to_total_age = TRUE`,
supply breast-height age; the model adds its source-specific estimated
years to breast height internally. Both modes use SI50 at total age.

**Base-age note:** site index in this model is referenced to base age 50
total years, but the fitted equations were not constrained to pass
exactly through SI at base age for every species.

Provide exactly one of `height` or `si`:

- If `height` is provided, the function predicts `si`.

- If `si` is provided, the function predicts `height`.

In the conversion mode, total age is breast-height age plus the
estimated years needed to reach breast height. The function calculates
site index by finding the value that reproduces the supplied height.

Inputs/outputs are metric; the original equations are in imperial units,
so the function converts internally.

When using
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md),
note that the existing model IDs do not describe the required input age
type: `scottvoorhis1986_bh_age` takes total age, while
`scottvoorhis1986_total_age` takes breast-height age.

Table 4 (p. 146) gives species-specific total-age and site-index limits.
Predictions outside them warn, even if the equations are mathematically
defined. With breast-height age inputs, the limits apply to the
calculated total age. When the total-age height curve turns with respect
to site index, inversion uses the increasing branch.

## References

Scott, C. T., & Voorhis, N. G. (1986). Northeastern forest survey site
index equations and site productivity classes. *Northern Journal of
Applied Forestry*, 3(4), 144-148.

## Examples

``` r
# Predict site index from age + height
si_scottvoorhis1986(
  age = c(25, 40, 60),
  height = c(5, 8, 20),
  species = c("ABIE.BAL", "PICE.MAR", "PINU.BAN")
)
#> # A tibble: 3 × 1
#>      si
#>   <dbl>
#> 1  13.2
#> 2  10.0
#> 3  18.2

# Predict height from age + site index
si_scottvoorhis1986(
  age = c(25, 40, 60),
  si = c(11, 10, 16),
  species = c("ABIE.BAL", "PICE.MAR", "PINU.BAN"),
  convert_to_total_age = TRUE
)
#> # A tibble: 3 × 1
#>   height
#>    <dbl>
#> 1   8.85
#> 2   9.97
#> 3  18.3 
```
