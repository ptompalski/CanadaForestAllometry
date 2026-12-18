# Estimate tree volume in Alberta using Kozak (1988) model form with Huang (1994) parameters

Estimate tree volume in Alberta using Kozak (1988) model form with Huang
(1994) parameters

## Usage

``` r
vol_huang94(DBH, height, species, natural_subregion = "Province")
```

## Arguments

- DBH:

  Numeric vector. Diameter at breast height (cm).

- height:

  Numeric vector. Total height (m).

- species:

  Character vector. Species code (e.g., "PICE.MAR").

- natural_subregion:

  Character vector. Alberta natural subregion code (e.g. `"CM"`, `"LF"`,
  `"UF"`); defaults to `"Province"` (province-wide parameters). `"UB"`
  is treated as `"LBH"`.

## Value

A tibble with volumes (m^3): total and merchantable.

## Merchantable-height solver

If the iteration does not converge, the engine warns and uses the final
iterate when it is in range, or 90% of total height otherwise.

## Vector inputs

Scalars are recycled; non-scalar inputs must share a length. Zero-length
inputs combined with scalars produce a zero-row tibble. Rows missing a
required input return missing volumes. Non-missing DBH must be finite
and positive, and measured height must be finite and at least 1.3 m
unless a stricter model-specific limit is documented.

## References

Huang, S. (1994). Ecologically Based Individual Tree Volume Estimation
for Major Alberta Tree Species. Report 1 - Individual tree volume
estimation procedures for Alberta: Methods of Formulation and
Statistical Foundations. Alberta Environmental Protection, Land and
Forest Service, Forest Management Division, Edmonton, AB.

Kozak, A. (1988). A variable-exponent taper equation. *Canadian Journal
of Forest Research*, 18, 1363–1368.
