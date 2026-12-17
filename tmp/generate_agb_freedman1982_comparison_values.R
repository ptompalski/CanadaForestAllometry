# Run from the package root. Compare total weights only, not mismatched components.
pkgload::load_all(quiet = TRUE)

freedman_limits <- utils::read.csv("data-raw/Freedman1982_agb_dbh_limits.csv") |>
  dplyr::transmute(species = nfi_species, dbh_min, dbh_max)
ker_limits <- utils::read.csv("data-raw/Ker1980b_agb_parameters.csv") |>
  dplyr::filter(weight_basis == "oven_dry", component == "total") |>
  dplyr::transmute(species = nfi_species, ker_min = dbh_min, ker_max = dbh_max)

grid <- tidyr::crossing(freedman_limits, DBH = c(5, 10, 15, 20, 25, 30)) |>
  dplyr::filter(DBH >= dbh_min, DBH <= dbh_max) |>
  dplyr::select(species, DBH) |>
  dplyr::left_join(ker_limits, by = "species")
in_ker <- with(grid, which(DBH >= ker_min & DBH <= ker_max))
lambert_species <- names(.lu_coef_map()$DBH)
in_lambert <- which(grid$species %in% lambert_species)

comparison <- lapply(c("oven_dry", "fresh"), function(basis) {
  freedman <- agb_freedman1982(grid$DBH, grid$species, weight_basis = basis)
  ker <- national <- rep(NA_real_, nrow(grid))
  ker[in_ker] <- agb_ker1980(
    grid$DBH[in_ker], grid$species[in_ker], weight_basis = basis
  )$agb_total
  if (basis == "oven_dry") {
    national[in_lambert] <- agb_lambert_ung(
      grid$DBH[in_lambert], species = grid$species[in_lambert], variant = "dbh"
    )$Btotal
  }
  dplyr::transmute(
    grid, species, DBH, weight_basis = basis,
    freedman_total_kg = freedman$agb_total, ker_total_kg = ker,
    lambert_ung_total_kg = national,
    freedman_vs_ker_percent = 100 * (freedman_total_kg / ker_total_kg - 1),
    freedman_vs_lambert_ung_percent = 100 * (freedman_total_kg / lambert_ung_total_kg - 1)
  )
}) |>
  dplyr::bind_rows()

utils::write.csv(
  comparison, "tmp/agb_freedman1982_comparison_values.csv", row.names = FALSE, na = ""
)
