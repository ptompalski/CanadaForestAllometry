# Run from the package root. These cross-model comparisons are not source benchmarks.
pkgload::load_all(quiet = TRUE)

grid <- data.frame(
  species = rep(c("POPU.TRE", "PICE.MAR", "PINU.BAN"), each = 3),
  DBH = c(4, 10, 20, 2, 8, 15, 4, 10, 15),
  stand_age = c(18, 53, 53, 18, 69, 69, 32, 63, 63)
)
peatland <- data.frame(species = "PICE.MAR", DBH = c(2, 4, 6), stand_age = c(18, 69, 69))

compare <- function(grid, comparator, estimates) {
  local <- agb_bondlamberty2002(grid$DBH, grid$species, grid$stand_age)
  dplyr::bind_rows(lapply(names(estimates), function(component) {
    data.frame(
      grid,
      comparator = comparator,
      component = component,
      bond_lamberty_kg = local[[component]],
      comparator_kg = estimates[[component]],
      difference_kg = local[[component]] - estimates[[component]],
      difference_percent = 100 * (local[[component]] / estimates[[component]] - 1)
    )
  }))
}

national <- agb_lambert_ung(grid$DBH, species = grid$species, variant = "dbh")
voicu <- agb_voicu2026(peatland$DBH, ecozone = "BP+TP")
comparison <- dplyr::bind_rows(
  compare(grid, "lambert_ung", list(
    agb_total = national$Btotal,
    agb_stem = national$Bstem,
    agb_branches = national$Bbranches,
    agb_foliage = national$Bfoliage
  )),
  compare(peatland, "voicu2026", list(
    agb_total = voicu$agb_total,
    agb_stem = voicu$agb_stemwood + voicu$agb_bark,
    agb_branches = voicu$agb_branches,
    agb_foliage = voicu$agb_foliage
  ))
)
utils::write.csv(
  comparison, "tmp/agb_bondlamberty2002_comparison_values.csv", row.names = FALSE
)
