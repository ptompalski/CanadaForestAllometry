# Estimate tree volume in Manitoba using Kozak (1988) form with Klos (2004) parameters

Estimate tree volume in Manitoba using Kozak (1988) form with Klos
(2004) parameters

## Usage

``` r
vol_klos2007(DBH, height, species, ecozone = "Province")
```

## Arguments

- DBH:

  Numeric vector. Diameter at breast height (cm).

- height:

  Numeric vector. Total height (m).

- species:

  Character vector. Species code (e.g., "PICE.MAR").

- ecozone:

  Manitoba ecozone (Boreal Shield, 6, or Boreal Plains, 9). Accepts a
  code (number or string), English or French name, or the abbreviations
  `"BS"` and `"BP"`, respectively. Defaults to `"Province"`
  (province-wide parameters). If a valid ecozone lacks a fit for the
  species, the province-wide fit is used with a warning.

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

Klos, R. J., Wang, G. G., Dang, Q.-L., & East, E. W. (2007). *Taper
equations for five major commercial tree species in Manitoba, Canada*.
Western Journal of Applied Forestry, 22(3), 163–170.

Kozak, A. (1988). A variable-exponent taper equation. *Canadian Journal
of Forest Research*, 18, 1363–1368.
