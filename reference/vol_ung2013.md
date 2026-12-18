# Canadian national taper volume model (Ung et al. 2013)

Uses the national Ung et al. (2013) taper model to estimate total and
merchantable volume. The DBH+height variant is used where height is
available; other rows use the DBH-only variant.

## Usage

``` r
vol_ung2013(DBH, height = NULL, species, jurisdiction)
```

## Arguments

- DBH:

  Numeric vector of diameter at breast height (cm). Non-missing values
  must be finite and positive.

- height:

  Optional numeric vector of total height (m). Non-missing values must
  be finite and at least 1.3 m. If `NULL` (default), the DBH-only
  variant is used for all rows. At exactly 1.3 m the taper is undefined
  and both volumes are returned as zero.

- species:

  Character vector of species codes (e.g., "PICE.GLA").

- jurisdiction:

  Character vector of jurisdiction codes (e.g., "BC", "ON"). Used to
  select merchantability criteria.

## Value

A tibble with columns `vol_total` and `vol_merchantable` (m^3).

## Details

Total volume includes a cylindrical 0.3 m base and Smalian sections to
the exact tip, independent of local merchantability rules. Merchantable
volume excludes wood below the local stump height and only includes
sections whose upper-end diameter meets the local top limit.

## Vector inputs

Scalars are recycled; non-scalar inputs must share a length. Zero-length
inputs combined with scalars produce a zero-row tibble. Rows missing a
required input return missing volumes. Non-missing DBH must be finite
and positive, and measured height must be finite and at least 1.3 m
unless a stricter model-specific limit is documented.

## References

Ung, C.H., Guo, X.J., Fortin, M. (2013). Canadian national taper models.
Forestry Chronicle 89, 211–224. https://doi.org/10.5558/tfc2013-040

## Examples

``` r
# --- DBH-only model (height not provided) ---
vol_ung2013(
  DBH = c(20, 30, 40),
  species = c("PICE.GLA", "ABIE.BAL", "PICE.GLA"),
  jurisdiction = "ON"
)
#> # A tibble: 3 × 2
#>   vol_total vol_merchantable
#>       <dbl>            <dbl>
#> 1     0.270            0.241
#> 2     0.658            0.617
#> 3     1.34             1.29 

# --- DBH + height model ---
vol_ung2013(
  DBH = c(20, 30, 40),
  height = c(18, 24, 30),
  species = c("PICE.GLA", "ABIE.BAL", "PICE.GLA"),
  jurisdiction = "ON"
)
#> # A tibble: 3 × 2
#>   vol_total vol_merchantable
#>       <dbl>            <dbl>
#> 1     0.262            0.234
#> 2     0.766            0.729
#> 3     1.58             1.53 

# --- Vector recycling (common in dplyr pipelines) ---
vol_ung2013(
  DBH = c(25, 35),
  height = 22,
  species = "PICE.GLA",
  jurisdiction = "QC"
)
#> # A tibble: 2 × 2
#>   vol_total vol_merchantable
#>       <dbl>            <dbl>
#> 1     0.480            0.458
#> 2     0.941            0.916

# --- Using inside mutate(): DBH-only fallback ---
trees <- tibble::tibble(
  DBH = c(22, 30, 18),
  species = c("PICE.GLA", "PICE.GLA", "ABIE.BAL")
)

trees |>
  dplyr::mutate(
    vol = vol_ung2013(DBH, species = species, jurisdiction = "NB")
  ) |>
tidyr::unnest(vol)
#> # A tibble: 3 × 4
#>     DBH species  vol_total vol_merchantable
#>   <dbl> <chr>        <dbl>            <dbl>
#> 1    22 PICE.GLA     0.337            0.320
#> 2    30 PICE.GLA     0.691            0.671
#> 3    18 ABIE.BAL     0.218            0.198
```
