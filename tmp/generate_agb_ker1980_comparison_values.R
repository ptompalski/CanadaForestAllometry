# Run from the package root. The source crown shares are separate from the
# cross-model comparison of oven-dry weights.
pkgload::load_all(quiet = TRUE)

limits <- utils::read.csv("data-raw/Ker1980b_agb_parameters.csv") |>
  dplyr::filter(weight_basis == "oven_dry", component == "total") |>
  dplyr::transmute(species = nfi_species, dbh_min, dbh_max)
grid <- tidyr::crossing(limits, DBH = c(5, 10, 20, 25, 30)) |>
  dplyr::filter(DBH >= dbh_min, DBH <= dbh_max) |>
  dplyr::select(species, DBH)
source_shares <- tibble::tibble(
  species = "ABIE.BAL",
  DBH = c(5, 25),
  source_crown_share_percent = c(45, 24)
)

ker <- agb_ker1980(grid$DBH, grid$species)
national <- agb_lambert_ung(grid$DBH, species = grid$species, variant = "dbh")
names(national) <- c(
  "agb_stem_wood", "agb_stem_bark", "agb_stem", "agb_foliage",
  "agb_branches", "agb_crown", "agb_total"
)
differences <- 100 * (ker / national[names(ker)] - 1)
names(differences) <- paste0(sub("^agb_", "", names(differences)), "_difference_percent")

comparison <- dplyr::bind_cols(
  grid,
  ker_total_kg = ker$agb_total,
  lambert_ung_total_kg = national$agb_total,
  ker_crown_share_percent = 100 * ker$agb_crown / ker$agb_total,
  differences
) |>
  dplyr::left_join(source_shares, by = c("species", "DBH"))

utils::write.csv(
  comparison, "tmp/agb_ker1980_comparison_values.csv", row.names = FALSE, na = ""
)
