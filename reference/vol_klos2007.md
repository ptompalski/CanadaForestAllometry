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

## References

Klos, R. J., Wang, G. G., Dang, Q.-L., & East, E. W. (2007). *Taper
equations for five major commercial tree species in Manitoba, Canada*.
Western Journal of Applied Forestry, 22(3), 163–170.

Kozak, A. (1988). A variable-exponent taper equation. *Canadian Journal
of Forest Research*, 18, 1363–1368.
