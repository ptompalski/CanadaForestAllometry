# Sharma (2022) site index model for black spruce and trembling aspen

Implementation of the McDill-Amateis stand-height model published by
Sharma (2022) for black spruce (`PICE.MAR`) and trembling aspen
(`POPU.TRE`) growing in natural-origin mixed stands in Ontario.

## Usage

``` r
si_sharma2022(age, height = NULL, si = NULL, species, base_age = 50)
```

## Arguments

- age:

  Numeric vector. Breast-height age (years), with `age > 0`.

- height:

  Optional numeric vector. Stand height (m above breast height). If
  provided, `si` is predicted.

- si:

  Optional numeric vector. Site index (m above breast height) at
  `base_age` years breast-height age. If provided, `height` is
  predicted.

- species:

  Character vector of species codes (e.g., `"PICE.MAR"` or
  `"POPU.TRE"`).

- base_age:

  Positive numeric scalar. Site-index base age (years at breast height).
  Defaults to `50`.

## Value

A tibble with columns:

- height:

  Predicted stand height (m above breast height), returned when input
  `si` is provided.

- si:

  Predicted site index (m above breast height), returned when input
  `height` is provided.

## Details

**Species coverage:** `PICE.MAR`, `POPU.TRE`.

**Geographic use:** Ontario natural-origin mixed stands.

**Age definition note:** `age` is breast-height age (years).

**Height definition note:** both stand height and site index are metres
above breast height (1.3 m), as defined in the Methods (p. 3). Subtract
1.3 m from total heights before calling this function; add it back to
predictions if total height is needed. No offset is applied internally.

**Base-age note:** the paper defines site index as stand height at 50
years breast-height age, which is the function's default. Other positive
reference ages can be supplied through `base_age`.

Provide exactly one of `height` or `si`:

- If `height` is provided, the function predicts `si`.

- If `si` is provided, the function predicts `height`.

The function uses Equation 2 without climate inputs or adjustments based
on repeated measurements from an individual stand.

## References

Sharma, M. (2022). Climate effects on black spruce and trembling aspen
productivity in natural origin mixed stands. Forests, 13(3), 430.
https://doi.org/10.3390/f13030430

## Examples

``` r
# Predict site index from a total height of 15 m at breast-height age 40
si_sharma2022(age = 40, height = 15 - 1.3, species = "PICE.MAR")
#> # A tibble: 1 × 1
#>      si
#>   <dbl>
#> 1  16.3

# Predict site index from age + height above breast height
si_sharma2022(
  age = c(40, 60),
  height = c(13, 18),
  species = c("PICE.MAR", "POPU.TRE")
)
#> # A tibble: 2 × 1
#>      si
#>   <dbl>
#> 1  15.6
#> 2  16.2

# Predict height from age + site index
si_sharma2022(
  age = c(40, 60),
  si = c(15, 18),
  species = c("PICE.MAR", "POPU.TRE")
)
#> # A tibble: 2 × 1
#>   height
#>    <dbl>
#> 1   12.5
#> 2   19.8
```
