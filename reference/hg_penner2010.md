# Penner (2010) small-tree height increment

Predicts annual height increment (m/year) for individual small trees in
Ontario from current total height, species site index, stand origin and
the basal area of trees larger in DBH than the target tree.

## Usage

``` r
hg_penner2010(height, si, species, BAL, variant)
```

## Arguments

- height:

  Numeric vector. Tree level. Current total height (m). Must be finite
  and `>= 0`; values below 0.05 m use 0.05 m.

- si:

  Numeric vector. Plot/species level. Species site index (m). Must be
  finite and `>= 0`; see Details for guidance on choosing SI.

- species:

  Character vector. Tree level. Supported NFI/model codes (e.g.
  `"PINU.STR"`; compact `"PINUSTR"` is accepted). Use `"CARY.GLA"` for
  pignut hickory.

- BAL:

  Numeric vector. Tree level. Stand basal area of trees larger in DBH
  than the target tree (m2/ha). Must be finite and `>= 0`.

- variant:

  Character vector. Plot level. Required stand origin: `"natural"` for
  naturally regenerated stands or `"plantation"` for planted stands.

## Value

A tibble with one row per tree and column `height_increment`: predicted
annual height increment (m/year).

## Details

This implementation follows the [FVS-ON
implementation](https://github.com/USDAForestService/ForestVegetationSimulator),
including its species equations, planting effects and growth limits.

**Model scope:** use for Ontario small trees with DBH \<12 cm. The
fitting data used a 10 cm DBH threshold. Each result is the predicted
height increase over one year.

**Species coverage and stand origin:** supports 65 species and group
codes. Jack pine, red pine, eastern white pine, white spruce and black
spruce have separate coefficients for natural stands and plantations.
The remaining codes use the same equation for both origins. Some minor
species use the equation of another species: Scots pine uses the natural
jack-pine equation; Norway spruce uses the plantation white-spruce
equation.

The group codes `GENC.SPP` (unidentified softwood) and `GENH.SPP`
(unidentified hardwood) are supported. Commercial and non-commercial
hardwood groups share the same equation. Choose the appropriate
supported species or group code.

**Model form:** \$\$\eta = b_0 + b_1 \log(h) + b_2 h + b\_{SI} SI +
b\_{BAL} BAL,\$\$ where \\h = \max(0.05, height)\\ and coefficients
depend on species and stand origin. Values of \\\eta\\ are limited to
`[-5, 5]`. Annual height increment is \\\exp(\eta)\\, limited to
`[0.0001, ht95]`, where `ht95` is the maximum annual increment for the
species (m/year).

**Site index:** supply species-specific SI on the scale of the source
model. The function uses `si` as supplied, without converting reference
ages or height definitions. Check both for each species before use.

Supply input vectors of matching lengths, or a single value to share
across trees. Inputs are validated before prediction: unsupported
species and other invalid values raise an error even in rows with
missing inputs. After validation, rows with `NA` in any input return an
`NA` increment.

## References

Penner, M. (2010). Small-tree model report prepared for the Ontario
Ministry of Natural Resources. Forest Analysis Ltd. Table 2 corrected
March 2025.

## Examples

``` r
# Annual height increment for a naturally regenerated black spruce
hg_penner2010(
  height = 5, si = 10, species = "PICE.MAR", BAL = 10,
  variant = "natural"
)
#> # A tibble: 1 × 1
#>   height_increment
#>              <dbl>
#> 1            0.188

# Compare natural and plantation trees with the same height, SI and BAL
hg_penner2010(
  height = 5, si = 10, species = "PINU.RES", BAL = 10,
  variant = c("natural", "plantation")
)
#> # A tibble: 2 × 1
#>   height_increment
#>              <dbl>
#> 1            0.225
#> 2            0.447

# Inside dplyr::mutate() with tree and plot data
trees <- tibble::tibble(
  height = c(3, 5, 8),
  si = c(10, 10, 12),
  species = c("PINU.BAN", "PICE.MAR", "GENH.SPP"),
  BAL = c(0, 10, 20),
  origin = c("plantation", "natural", "natural")
)
trees |>
  dplyr::mutate(hg_penner2010(height, si, species, BAL, origin))
#> # A tibble: 3 × 6
#>   height    si species    BAL origin     height_increment
#>    <dbl> <dbl> <chr>    <dbl> <chr>                 <dbl>
#> 1      3    10 PINU.BAN     0 plantation            0.367
#> 2      5    10 PICE.MAR    10 natural               0.188
#> 3      8    12 GENH.SPP    20 natural               0.170
```
