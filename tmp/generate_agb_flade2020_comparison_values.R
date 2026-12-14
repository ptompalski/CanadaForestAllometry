# Run from the package root. The paired dimensions are constructed examples
# within the Flade Table S2 species ranges, not source benchmark trees.
pkgload::load_all(quiet = TRUE)

trees <- tibble::tribble(
  ~species   , ~DBH , ~height , ~diameter_at_0_3m ,
  "BETU.PAP" , 0.4  , 1.5     , 0.8               ,
  "BETU.PAP" , 1.0  , 2.3     , 1.5               ,
  "BETU.PAP" , 1.8  , 3.3     , 2.4               ,
  "PICE.GLA" , 0.8  , 1.6     , 1.6               ,
  "PICE.GLA" , 2.0  , 2.6     , 3.1               ,
  "PICE.GLA" , 3.8  , 3.7     , 4.8               ,
  "PICE.MAR" , 0.8  , 1.6     , 1.6               ,
  "PICE.MAR" , 2.0  , 2.5     , 3.0               ,
  "PICE.MAR" , 3.3  , 3.5     , 4.9               ,
  "POPU.BAL" , 0.4  , 1.5     , 0.8               ,
  "POPU.BAL" , 1.0  , 2.6     , 1.5               ,
  "POPU.BAL" , 1.8  , 4.0     , 2.3               ,
  "POPU.TRE" , 0.4  , 1.5     , 0.8               ,
  "POPU.TRE" , 1.0  , 2.5     , 1.5               ,
  "POPU.TRE" , 1.8  , 3.8     , 2.2
)
trees$area_at_0_3m <- pi * (trees$diameter_at_0_3m / 2)^2
trees$national_agb_kg <- agb_lambert_ung(
  trees$DBH,
  trees$height,
  trees$species,
  variant = "dbh_height"
)$Btotal

compare <- function(variant) {
  flade <- agb_flade2020(
    trees$area_at_0_3m,
    trees$species,
    plant_group = "tree",
    variant = variant
  )$agb_total
  dplyr::mutate(
    trees,
    variant = variant,
    flade_agb_kg = flade,
    difference_kg = flade_agb_kg - national_agb_kg,
    difference_pct = 100 * difference_kg / national_agb_kg
  )
}

comparison <- dplyr::bind_rows(compare("llrc"), compare("nls"))
utils::write.csv(
  comparison,
  "tmp/agb_flade2020_comparison_values.csv",
  row.names = FALSE
)
