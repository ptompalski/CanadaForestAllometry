# Aboveground biomass of boreal shrubs and short-stature trees

Predicts total oven-dry aboveground biomass per plant using the Flade et
al. (2020) equations for the Northwest Territories.

## Usage

``` r
agb_flade2020(
  measurement,
  species = NULL,
  plant_group,
  ecozone = NULL,
  predictor = NULL,
  variant = c("llrc", "nls")
)
```

## Arguments

- measurement:

  Positive, finite numeric vector of measurements in the units given for
  `predictor`.

- species:

  Optional character vector or factor selecting a taxon or species pool.
  For shrubs: `ALNU.SPP`, `BETU.SPP`, `SALI.SPP`,
  `"Dasiphora fruticosa"`, or `"Shepherdia canadensis"`. For trees:
  `BETU.PAP`, `PICE.GLA`, `PICE.MAR`, `POPU.BAL`, `POPU.TRE`, `PICE.SPP`
  (pooled white and black spruce), or `"hardwood"` (pooled paper birch
  and the two poplars). Compact NFI codes are accepted. `NULL` selects
  the multispecies fit for `plant_group`, unless `ecozone` selects a
  regional shrub pool. Species not covered by a fit are not
  automatically assigned to another taxon or pool.

- plant_group:

  One of `"shrub"`, `"tree"`, or `"combined"` for the general
  shrub-and-tree fit. The combined fit does not accept `species`.

- ecozone:

  Optional vector selecting regional shrub-volume fits: Taiga Plains (4)
  or Taiga Shield (5). Accepts codes (numbers or strings), English or
  French names, or `"TP"` and `"TS"`, respectively. Must not be supplied
  with `species`.

- predictor:

  Scalar character selecting the measurement. Defaults to
  `"shrub_volume"` for shrubs, `"area_at_0_3m"` for trees, and
  `"cross_sectional_area"` for the combined fit.

  `"shrub_volume"`

  :   Shrub volume in m³: maximum height times line-intercept cover
      times width, all in metres. Not stem volume.

  `"area_at_0_3m"`

  :   Tree stem cross-sectional area in cm² at 0.30 m along the stem
      from the average ground surface. Use `pi * (d / 2)^2` with stem
      diameter `d` in cm at that position, not DBH.

  `"cross_sectional_area"`

  :   For the combined fit, use summed shrub stem basal cross-sectional
      area or tree area at 0.30 m, in cm².

  `"max_basal_diameter"`

  :   Basal diameter in cm of the thickest shrub stem. Pooled shrub NLS
      fit only.

  `"basal_area"`

  :   Sum of cross-sectional areas of all stems at the base of one
      shrub, in cm². Pooled shrub NLS fit only.

  `"diameter_at_0_3m"`

  :   Tree stem diameter in cm at 0.30 m along the stem, not DBH. Pooled
      tree NLS fit only.

  `"stem_length"`

  :   Stem length in m: longest stem for shrubs and stem length for
      trees. Pooled NLS fits only.

- variant:

  One of `"llrc"` (default; log-linear fit with bias correction) or
  `"nls"` (nonlinear least squares).

## Value

A tibble with `agb_total`, total oven-dry aboveground biomass in kg per
plant. Measurements and species or ecozone selections must have a common
length or length one (recycled).

## Details

Shrub fits were calibrated in the Taiga Plains and Taiga Shield. The
tree sample came from near Fort Liard in the Taiga Plains and was
limited to short-stature trees (sampling height at most 4.5 m). The
combined fit estimates one plant at a time, not total biomass for a
plot. For use outside the sampled sites the authors recommend the
corrected log-linear fits, where published. The alternative predictors
have pooled NLS coefficients only here; the paper does not tabulate
their LLRC correction factors.

## References

Flade, L., Hopkinson, C., and Chasmer, L. (2020). Allometric equations
for shrub and short-stature tree aboveground biomass within boreal
ecosystems of northwestern Canada. Forests, 11(11), 1207.
[doi:10.3390/f11111207](https://doi.org/10.3390/f11111207) .

## See also

[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md)
for small black spruce on treed peatlands.

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_flade2020(0.7, "SALI.SPP", plant_group = "shrub")
#> # A tibble: 1 × 1
#>   agb_total
#>       <dbl>
#> 1     0.180
agb_flade2020(pi * (c(2, 3) / 2)^2, "PICE.MAR", plant_group = "tree")
#> # A tibble: 2 × 1
#>   agb_total
#>       <dbl>
#> 1     0.434
#> 2     0.900
agb_flade2020(c(3, 5), plant_group = "combined", variant = "nls")
#> # A tibble: 2 × 1
#>   agb_total
#>       <dbl>
#> 1     0.378
#> 2     0.623
```
