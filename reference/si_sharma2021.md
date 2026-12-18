# Sharma (2021) site index model for jack pine and black spruce in mixed natural stands

Implementation of the McDill-Amateis height-age equation reported by
Sharma (2021) for jack pine (`PINU.BAN`) and black spruce (`PICE.MAR`)
growing in natural-origin mixed stands in Ontario.

## Usage

``` r
si_sharma2021(
  age,
  height = NULL,
  si = NULL,
  species,
  base_age = 50,
  total_height = TRUE
)
```

## Arguments

- age:

  Numeric vector. Breast-height age (years), with `age > 0`.

- height:

  Optional numeric vector. Stand height (m). If `total_height = TRUE`
  (default), this is total height; otherwise it is height above breast
  height. If provided, `si` is predicted.

- si:

  Optional numeric vector. Site index (m above breast height) at
  `base_age` years breast-height age. If provided, `height` is
  predicted.

- species:

  Character vector of species codes (e.g., `"PINU.BAN"` or
  `"PICE.MAR"`).

- base_age:

  Positive numeric scalar. Site-index base age (years at breast height).
  Defaults to `50`.

- total_height:

  Logical scalar. If `TRUE` (default), interpret input `height` as total
  height and return predicted `height` as total height. If `FALSE`, use
  the source-paper scale of height above breast height.

## Value

A tibble with columns:

- height:

  Predicted stand height (m), returned when input `si` is provided. This
  is total height when `total_height = TRUE`, otherwise height above
  breast height.

- si:

  Predicted site index (m above breast height), returned when input
  `height` is provided.

## Details

**Species coverage:** `PINU.BAN`, `PICE.MAR`.

**Geographic use:** northern Ontario natural-origin mixed stands.

**Age definition note:** `age` is breast-height age (years).

**Height definition note:** height is measured from the ground by
default (`total_height = TRUE`). Set `total_height = FALSE` to supply
and predict height above 1.3 m instead. Site index is always height
above 1.3 m. In the above-breast-height datum, both inputs must be
strictly below the model's species-specific upper asymptote.

**Base-age note:** site index is defined at 50 years breast-height age.
Other positive reference ages can be supplied through `base_age`.

Provide exactly one of `height` or `si`:

- If `height` is provided, the function predicts `si`.

- If `si` is provided, the function predicts `height`.

The function uses Equation 8 without climate inputs or adjustments based
on repeated measurements from an individual stand.

## References

Sharma, M. (2021). Climate effects on jack pine and black spruce
productivity in natural origin mixed stands and site index conversion
equations. Trees, Forests and People, 5, 100089.
https://doi.org/10.1016/j.tfp.2021.100089

## Examples

``` r
# Predict site index from age + height
si_sharma2021(
  age = c(60, 80),
  height = c(16, 18),
  species = c("PINU.BAN", "PICE.MAR")
)
#> # A tibble: 2 × 1
#>      si
#>   <dbl>
#> 1  13.3
#> 2  12.6

# Predict height from age + site index
si_sharma2021(
  age = c(60, 80),
  si = c(14, 13),
  species = c("PINU.BAN", "PICE.MAR")
)
#> # A tibble: 2 × 1
#>   height
#>    <dbl>
#> 1   16.7
#> 2   18.4
```
