# Nigh, Thomas, Yearsley and Wang (2009) paper birch height-age (site index) model for British Columbia

Unified, vectorized implementation of the log-logistic height-age (site
index) model in Nigh, Thomas, Yearsley and Wang (2009) for paper birch
(*Betula papyrifera*) in British Columbia.

## Usage

``` r
si_nigh2009(age, height = NULL, si = NULL, variant = 1, bec_zone = NULL)
```

## Arguments

- age:

  Numeric vector. Breast-height age (years).

- height:

  Optional numeric vector. Site height (m). If provided, `si` is
  predicted.

- si:

  Optional numeric vector. Site index (m, base age 50 years at breast
  height). If provided, `height` is predicted.

- variant:

  Model version: `1` (basic, default), `2` (general), or `3`
  (zone-specific). See Details.

- bec_zone:

  Optional character vector selecting the zonal (`variant = 3`)
  coefficients. One of `"ICH"`, `"IDF"`, `"SBS"`. Required when
  `variant = 3` and ignored otherwise.

## Value

A tibble with a single column:

- height:

  Predicted site height (m), returned when `si` is provided.

- si:

  Predicted site index (m), returned when `height` is provided.

## Details

**Model scope (species coverage):** paper birch, NFI code `BETU.PAP`.

**Age definition note:** `age` is breast-height age (BHA, years). The
model returns `height = si` exactly at breast-height age 50.

**Base-age note:** site index is site height at breast-height age 50.

**Model variants:** the paper fits three variants of one log-logistic
form (eq. 1) \$\$HT = 1.3 + (SI - 1.3) \times \frac{1 + e^{a_0 + a_1
\ln(49.5) + a_2 \ln(SI - 1.3)}} {1 + e^{a_0 + a_1 \ln(BHA - 0.5) + a_2
\ln(SI - 1.3)}}\$\$ differing only in their coefficients:

- `variant = 1`:

  The basic version, used by default.

- `variant = 2`:

  A general version recommended when the biogeoclimatic zone is unknown
  or is not ICH, IDF or SBS.

- `variant = 3`:

  A zone-specific version. Supply `bec_zone` as `"ICH"`, `"IDF"` or
  `"SBS"`; recommended for those zones.

[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
selects variants 2 and 3 according to these recommendations while still
screening the observation for geographic applicability.

To estimate site index, the function finds the \\SI\\ value that
reproduces the supplied height at the given age.

Provide exactly one of `height` or `si`:

- If `si` is provided, the function predicts `height`.

- If `height` is provided, the function predicts `si`.

## References

Nigh, G.D., Thomas, K.D., Yearsley, K., and Wang, J. (2009).
Site-dependent height-age models for paper birch in British Columbia.
Northwest Science 83(3): 253–261.
[doi:10.3955/046.083.0308](https://doi.org/10.3955/046.083.0308)

## Examples

``` r
# Base model: predict height from age + site index
si_nigh2009(age = c(25, 50, 80), si = c(12, 18, 24))
#> # A tibble: 3 × 1
#>   height
#>    <dbl>
#> 1   7.18
#> 2  18   
#> 3  28.5 

# Base model: predict site index from age + height
si_nigh2009(age = c(25, 50, 80), height = c(8, 18, 26))
#> # A tibble: 3 × 1
#>      si
#>   <dbl>
#> 1  13.2
#> 2  18  
#> 3  21.5

# Operational model (recommended when zone is unknown)
si_nigh2009(age = 60, si = 18, variant = 2)
#> # A tibble: 1 × 1
#>   height
#>    <dbl>
#> 1   19.8

# Zonal model
si_nigh2009(age = 60, si = 18, variant = 3, bec_zone = "SBS")
#> # A tibble: 1 × 1
#>   height
#>    <dbl>
#> 1   19.7
```
