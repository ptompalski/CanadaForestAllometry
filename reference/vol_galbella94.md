# Estimate tree volume in Saskatchewan using Kozak (1988) form with Gal & Bella (1994) parameters

Estimate tree volume in Saskatchewan using Kozak (1988) form with Gal &
Bella (1994) parameters

## Usage

``` r
vol_galbella94(DBH, height, species)
```

## Arguments

- DBH:

  Numeric vector. Diameter at breast height (cm).

- height:

  Numeric vector. Total height (m).

- species:

  Character vector. Species code (e.g., "PICE.MAR").

## Vector inputs

Scalars are recycled; non-scalar inputs must share a length. Zero-length
inputs combined with scalars produce a zero-row tibble. Rows missing a
required input return missing volumes. Non-missing DBH must be finite
and positive, and measured height must be finite and at least 1.3 m
unless a stricter model-specific limit is documented.

## Merchantable-height solver

If the iteration does not converge, the engine warns and uses the final
iterate when it is in range, or 90% of total height otherwise.

## References

Gal, J., & Bella, I.E. (1994). *New stem taper functions for 12
Saskatchewan timber species*. Natural Resources Canada, Canadian Forest
Service, Northwest Region, Information Report NOR-X-338. Table 5. Kozak,
A. (1988). A variable-exponent taper equation.*Canadian Journal of
Forest Research*, 18, 1363–1368.
