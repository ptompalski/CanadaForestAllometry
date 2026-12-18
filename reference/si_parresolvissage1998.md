# Parresol and Vissage (1998) site index model for eastern white pine

Implementation of the site-index equations published by Parresol and
Vissage (1998) for eastern white pine (`PINU.STR`).

## Usage

``` r
si_parresolvissage1998(age, height = NULL, si = NULL, base_age = 50)
```

## Arguments

- age:

  Numeric vector. Total age (years), with `age >= 10`.

- height:

  Optional numeric vector. Dominant/codominant height (m). If provided,
  `si` is predicted.

- si:

  Optional numeric vector. Site index (m) at `base_age` years total age.
  If provided, `height` is predicted.

- base_age:

  Positive numeric scalar. Site-index base age (total years), with
  `base_age >= 10`. Defaults to `50`.

## Value

A tibble with columns:

- height:

  Predicted dominant/codominant height (m), returned when input `si` is
  provided.

- si:

  Predicted site index (m), returned when input `height` is provided.

## Details

**Species coverage:** `PINU.STR`.

**Geographic use (Canada):** the model uses Frothingham's (1914)
site-quality averages from 196 fully stocked second-growth eastern white
pine stands in New Hampshire. The Southern Forest Survey adopted those
data as its standard; the stands were not sampled in the southern U.S.
The model is an unvalidated proxy for Canadian stands and requires an
explicit `model_id = "parresolvissage1998"` in
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md).

**Age definition note:** `age` is total age (years), not breast-height
age. The antecedent Frothingham (1914) data include growth from
germination.

**Base-age note:** the default reference age is 50 years total age.
Other `base_age` values of at least 10 years can be supplied.

**Domain note:** although the algebraic form can be evaluated below age
10, the source data and paper discussion indicate reliable behavior for
ages 10 years and greater. This implementation therefore enforces
`age >= 10` and `base_age >= 10`.

Provide exactly one of `height` or `si`:

- If `height` is provided, the function predicts `si`.

- If `si` is provided, the function predicts `height`.

Inputs/outputs are metric; the original equations are in imperial units,
so the function converts internally.

Height and site index are calculated directly from the published
equations.

## References

Parresol, B. R., & Vissage, J. S. (1998). White pine site index for the
southern forest survey. U.S. Department of Agriculture, Forest Service,
Southern Research Station, Research Paper SRS-10.

## Examples

``` r
# Predict site index from age + height
si_parresolvissage1998(
  age = c(25, 50, 70),
  height = c(10, 18, 24)
)
#> # A tibble: 3 × 1
#>      si
#>   <dbl>
#> 1  22.2
#> 2  18  
#> 3  18.5

# Predict height from age + site index at a base age of 50 years
si_parresolvissage1998(
  age = c(25, 50, 70),
  si = c(12, 18, 24)
)
#> # A tibble: 3 × 1
#>   height
#>    <dbl>
#> 1   4.81
#> 2  18   
#> 3  30.7 

# Predict height using an alternative base age
si_parresolvissage1998(
  age = 35,
  si = 30 / 3.28084,
  base_age = 25
)
#> # A tibble: 1 × 1
#>   height
#>    <dbl>
#> 1   14.3
```
