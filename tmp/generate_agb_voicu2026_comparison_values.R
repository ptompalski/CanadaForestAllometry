# Run from the package root. Figure 2B values are graphical benchmarks;
# Lambert-Ung predictions are a separate cross-model plausibility check.
pkgload::load_all(quiet = TRUE)

dbh <- c(2, 4, 6, 7.5)
dbh_grid <- expand.grid(
  DBH = dbh, ecozone = c("BP", "TP", "BP+TP"), stringsAsFactors = FALSE
)
dbh_grid <- rbind(dbh_grid, data.frame(DBH = 9.5, ecozone = "TP"))
height_grid <- data.frame(DBH = dbh, height = c(2.5, 4, 5.5, 6.5), ecozone = "BP+TP")

graph <- data.frame(
  DBH = c(7.5, 7.5, 9.5),
  ecozone = c("BP", "BP+TP", "TP"),
  figure2b_kg = c(11.4, 10.5, 16.9),
  figure2b_tolerance_kg = 0.3
)

compare <- function(grid, variant) {
  voicu <- agb_voicu2026(
    grid$DBH, height = grid$height, ecozone = grid$ecozone, variant = variant
  )
  national <- agb_lambert_ung(
    grid$DBH, height = if (is.null(grid$height)) NA_real_ else grid$height,
    species = "PICE.MAR", variant = variant
  )
  dplyr::bind_cols(
    grid, variant = variant, voicu_kg = voicu$agb_total, lambert_ung_kg = national$Btotal,
    difference_kg = voicu$agb_total - national$Btotal,
    difference_percent = 100 * (voicu$agb_total / national$Btotal - 1)
  )
}

comparison <- dplyr::bind_rows(
  dplyr::left_join(compare(dbh_grid, "dbh"), graph, by = c("DBH", "ecozone")),
  compare(height_grid, "dbh_height")
)
utils::write.csv(
  comparison, "tmp/agb_voicu2026_comparison_values.csv", row.names = FALSE, na = ""
)
