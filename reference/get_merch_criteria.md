# Get merchantability criteria for a jurisdiction/species (BEC-aware for BC)

Convenience helper to fetch CBM-style merchantability criteria (stump
height, top diameter, and minimum DBH) from the internal `merchcrit`
lookup table.

## Usage

``` r
get_merch_criteria(
  jurisdiction,
  species = NA_character_,
  bec_zone = NA_character_,
  verbose = TRUE
)
```

## Arguments

- jurisdiction:

  Single Province/Territory code (e.g., `"BC"`, `"AB"`).

- species:

  Single species code or `NA`. If missing in `"BC"`, falls back to
  `"ALL"` with a warning.

- bec_zone:

  Single optional BEC zone code (e.g., `"CWH"`, `"ICH"`). If missing for
  `"BC"`, conservative criteria are taken from `BEC_group == "UNKNOWN"`.

- verbose:

  If TRUE, warns about fallback to conservative BC BEC criteria or
  fallback to `"ALL"` where species-specific rules are available.

## Value

A one-row tibble with columns: `jurisdiction`, `species`, `stumpht_m`,
`topdbh_cm`, `mindbh_cm`.

## Details

Before lookup, inputs are standardized using internal helpers:

- [`standardize_jurisdiction_code()`](https://ptompalski.github.io/CanadaForestAllometry/reference/standardize_jurisdiction_code.md)
  for `jurisdiction`

- [`standardize_species_code()`](https://ptompalski.github.io/CanadaForestAllometry/reference/standardize_species_code.md)
  for `species` (keeps `"ALL"` as-is)

Rules:

- For British Columbia (`"BC"`), `species` is OPTIONAL:

  - If `species` is missing, the function falls back to
    `Species == "ALL"` and warns.

  - If `bec_zone` is provided and can be mapped, criteria are looked up
    using (Province + Species + BEC_group).

  - BWBS uses the interior-wet utilization group, SBPS uses
    interior-dry, and BAFA uses the high-elevation group. If the group
    has no matching rule, the lookup falls back to the conservative BC
    layer.

  - If `bec_zone` is missing/unknown, criteria fall back to a
    conservative BC BEC-independent layer using `BEC_group == "UNKNOWN"`
    (species-specific if present, otherwise `Species == "ALL"`).

- For Ontario, species rules take precedence over the jurisdiction
  default.

- Within a lookup group, an exact variety can fall back to its parent
  species, then to a genus rule (e.g., `PICE.SPP`), then to
  `Species == "ALL"`.

- Other jurisdictions with criteria use jurisdiction-wide rules. No
  default merchantability criteria are available for Nunavut (`"NU"`).

Stump height is returned in metres (converted from centimetres).

## Examples

``` r
get_merch_criteria("ON")
#> # A tibble: 1 × 5
#>   jurisdiction species stumpht_m topdbh_cm mindbh_cm
#>   <chr>        <chr>       <dbl>     <dbl>     <dbl>
#> 1 ON           ALL           0.3      13.1         9
get_merch_criteria("PEI")                        # standardized to "PE"
#> # A tibble: 1 × 5
#>   jurisdiction species stumpht_m topdbh_cm mindbh_cm
#>   <chr>        <chr>       <dbl>     <dbl>     <dbl>
#> 1 PE           ALL          0.15         8         9
get_merch_criteria("BC", "PSEU.MEN", "CWH")       # BEC-aware
#> # A tibble: 1 × 5
#>   jurisdiction species  stumpht_m topdbh_cm mindbh_cm
#>   <chr>        <chr>        <dbl>     <dbl>     <dbl>
#> 1 BC           PSEU.MEN       0.3        15      17.5
get_merch_criteria("BC", "PICE.GLA", "CWH")       # genus fallback to PICE.SPP if present
#> # A tibble: 1 × 5
#>   jurisdiction species  stumpht_m topdbh_cm mindbh_cm
#>   <chr>        <chr>        <dbl>     <dbl>     <dbl>
#> 1 BC           PICE.GLA       0.3        15      17.5
get_merch_criteria("BC")                          # falls back to BC ALL + UNKNOWN (warns)
#> Warning: For jurisdiction 'BC', `species` was not provided; using BC fallback
#> Species='ALL'.
#> Warning: bec_zone missing; using conservative BC 'UNKNOWN' utilization.
#> # A tibble: 1 × 5
#>   jurisdiction species stumpht_m topdbh_cm mindbh_cm
#>   <chr>        <chr>       <dbl>     <dbl>     <dbl>
#> 1 BC           ALL           0.3        15      17.5
```
