# Run from the package root. Comparisons are not source benchmarks.
pkgload::load_all(quiet = TRUE)

params <- utils::read.csv("data-raw/CaseHall2008_parameters.csv")
grid <- do.call(rbind, lapply(seq_len(nrow(params)), function(i) {
  data.frame(
    species = params$nfi_species[i],
    DBH = seq(params$DBH_min[i], params$DBH_max[i], length.out = 5)
  )
}))
grid$lambert_species <- ifelse(
  grid$species == "PINU.CON.LAT", "PINU.CON", grid$species
)
grid$case_hall_kg <- agb_casehall2008(grid$DBH, grid$species)$agb_total
grid$lambert_ung_kg <- agb_lambert_ung(
  grid$DBH, species = grid$lambert_species, variant = "dbh"
)$Btotal
grid$difference_kg <- grid$case_hall_kg - grid$lambert_ung_kg
grid$difference_percent <- 100 * (grid$case_hall_kg / grid$lambert_ung_kg - 1)

utils::write.csv(grid, "tmp/agb_casehall2008_comparison_values.csv", row.names = FALSE)
