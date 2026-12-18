# Estimate tree volume using Zakrzewski (2013) taper model (Ontario)

Estimate tree volume using Zakrzewski (2013) taper model (Ontario)

## Usage

``` r
vol_zakrzewski2013(DBH, height, species)
```

## Source

Zakrzewski, W. T., Penner, M. (2013). *A Comparison of Tree Stem Taper
Models for Use in Ontario*. Ontario Forest Research Institute, Report
176.

## Arguments

- DBH:

  Numeric vector of diameter at breast height (cm).

- height:

  Numeric vector of total tree height (m), greater than 1.37 m.

- species:

  Character vector of species codes

## Value

A tibble with volumes (m^3): total and merchantable.

## Note

Implementation is based on an original R script provided by Margaret
Penner, refactored for CanadaForestAllometry (vectorized inputs,
standardized species codes, and merchantability criteria via
[`get_merch_criteria`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_merch_criteria.md)).
The reference height for the fitted coefficients is 1.37 m (Report 176,
Table 2). Balsam poplar uses the pooled *Populus* fit from that table.

## Vector inputs

Scalars are recycled; non-scalar inputs must share a length. Zero-length
inputs combined with scalars produce a zero-row tibble. Rows missing a
required input return missing volumes. Non-missing DBH must be finite
and positive, and measured height must be finite and at least 1.3 m
unless a stricter model-specific limit is documented.

## Examples

``` r
# Single tree
vol_zakrzewski2013(
  DBH = 20,
  height = 22,
  species = "PICE.MAR"
)
#> # A tibble: 1 × 2
#>   vol_total vol_merchantable
#>       <dbl>            <dbl>
#> 1     0.307            0.281

# Vectorized input (multiple trees)
vol_zakrzewski2013(
  DBH = c(20, 30, 40),
  height = c(18, 22, 28),
  species = c("PICE.MAR", "PINU.STR", "THUJ.OCC")
)
#> # A tibble: 3 × 2
#>   vol_total vol_merchantable
#>       <dbl>            <dbl>
#> 1     0.255            0.231
#> 2     0.677            0.621
#> 3     1.23             1.17 
```
