# Run from the package root. The inputs are from Appendix I; the Lambert-Ung
# predictions are a plausibility comparison, not reference predictions.
pkgload::load_all(quiet = TRUE)

grid <- data.frame(
  tree = c(1L, 15L, 5L, 9L, 7L),
  DBH = c(6.7, 12.5, 22.4, 35.1, 53.7),
  height = c(5.8, 11, 17.4, 25.3, 31.1),
  crown_width = c(2.325, 3.675, 4.35, 4.65, 7.95),
  observed_agb_kg = c(9.22, 26.25, 220.40, 655.26, 2350.03)
)
national <- agb_lambert_ung(grid$DBH, grid$height, "PSEU.MEN", variant = "dbh_height")

comparison <- lapply(c("dbh_height", "psp", "additive", "no_intercept"), function(variant) {
  result <- withCallingHandlers(
    agb_marshallwang1995(
      grid$DBH, grid$height, variant = variant,
      crown_width = if (variant == "psp") grid$crown_width
    ),
    CanadaForestAllometry_agb_negative_prediction = function(w) invokeRestart("muffleWarning")
  )
  dplyr::bind_cols(
    grid,
    variant = variant,
    result,
    lambert_ung_total = national$Btotal,
    lambert_ung_branches = national$Bbranches,
    lambert_ung_foliage = national$Bfoliage,
    difference_kg = result$agb_total - national$Btotal,
    difference_percent = 100 * (result$agb_total / national$Btotal - 1)
  )
})

utils::write.csv(
  dplyr::bind_rows(comparison), "tmp/agb_marshallwang1995_comparison_values.csv",
  row.names = FALSE
)
