# Run from the package root. This is a plausibility comparison, not a
# benchmark against tree-level predictions from the publication.
pkgload::load_all(quiet = TRUE)

trees <- tibble::tribble(
  ~species, ~DBH, ~height,
  "PICE.GLA", 12.5, 12,
  "PICE.GLA", 22.5, 20,
  "PICE.GLA", 27.5, 23,
  "PICE.GLA", 37.5, 28,
  "POPU.TRE", 17.5, 18,
  "POPU.TRE", 22.5, 21,
  "POPU.TRE", 27.5, 24,
  "POPU.TRE", 37.5, 28,
  "POPU.BAL", 22.5, 21,
  "POPU.BAL", 27.5, 24,
  "POPU.BAL", 32.5, 26,
  "POPU.BAL", 42.5, 29
)

compare <- function(variant, predictors) {
  x <- trees
  if (variant != "separate") {
    x <- dplyr::filter(x, species != "POPU.BAL")
  }
  if (predictors == "dbh") {
    x$height <- NA_real_
  }
  xing <- agb_xing2019(x$DBH, x$height, x$species, variant)
  national <- agb_lambert_ung(x$DBH, x$height, x$species, variant = predictors)

  dplyr::mutate(
    x,
    variant = variant,
    predictors = predictors,
    xing_agb_kg = xing$agb_total,
    national_agb_kg = national$Btotal,
    difference_kg = xing_agb_kg - national_agb_kg,
    difference_pct = 100 * difference_kg / national_agb_kg,
    stem_difference_kg = xing$agb_stem - national$Bstem,
    branch_difference_kg = xing$agb_branches - national$Bbranches,
    foliage_difference_kg = xing$agb_foliage - national$Bfoliage,
    xing_belowground_kg = xing$belowground_biomass
  )
}

variants <- c("separate", "additive_aboveground", "additive_total")
grid <- purrr::map(variants, function(variant) {
  dplyr::bind_rows(compare(variant, "dbh"), compare(variant, "dbh_height"))
}) |>
  dplyr::bind_rows() |>
  dplyr::mutate(dplyr::across(xing_agb_kg:xing_belowground_kg, \(x) round(x, 4)))

utils::write.csv(grid, "tmp/agb_xing2019_comparison_values.csv", row.names = FALSE, na = "")
