# Run from the package root. This is a cross-model plausibility comparison,
# not an independent validation against the source.
pkgload::load_all(quiet = TRUE)

comparison_grid <- function(species, FFP = NA_real_, MAT = NA_real_) {
  expand.grid(DBH = c(10, 20, 35), species = species, FFP = FFP, MAT = MAT)
}

grid <- rbind(
  comparison_grid("POPU.TRE", FFP = c(40, 81, 122)),
  comparison_grid("LARI.LAR", MAT = c(-3.8, 1.4, 6.6))
)
grid$xu_kg <- with(grid, agb_xu2021(DBH, species, FFP, MAT)$agb_total)
grid$lambert_ung_kg <- with(
  grid,
  agb_lambert_ung(DBH, species = species, variant = "dbh")$Btotal
)
grid$difference_kg <- grid$xu_kg - grid$lambert_ung_kg
grid$difference_percent <- 100 * grid$difference_kg / grid$lambert_ung_kg
utils::write.csv(
  grid, "tmp/agb_xu2021_comparison_values.csv", row.names = FALSE, na = ""
)
