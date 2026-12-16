# Run from the package root. The Figure 1 readings are the only source benchmark.
pkgload::load_all(quiet = TRUE)

# Use Table 3 mean DBH/height ratios to construct illustrative paired inputs,
# not to infer calibration limits or assert agreement between models.
dbh_height_ratio <- c(
  fort_mcmurray = 0.836, yukon = 0.874,
  carbondale_river = 1.187, drywood_creek = 1.687
)
grid <- expand.grid(
  study_area = names(dbh_height_ratio),
  DBH = c(15, 20, 25),
  variant = c("dbh", "dbh_height"),
  stringsAsFactors = FALSE
)
grid$height <- NA_real_
grid$campbell_kg <- grid$lambert_ung_kg <- grid$case_hall_kg <- NA_real_

for (fit in unique(grid$variant)) {
  i <- which(grid$variant == fit)
  height <- NULL
  if (fit == "dbh_height") {
    height <- round(grid$DBH[i] / dbh_height_ratio[grid$study_area[i]])
    grid$height[i] <- height
  } else {
    grid$case_hall_kg[i] <- agb_casehall2008(grid$DBH[i], "POPU.TRE")$agb_total
  }
  grid$campbell_kg[i] <- agb_campbell1985(
    grid$DBH[i], height, study_area = grid$study_area[i], variant = fit
  )$agb_total
  grid$lambert_ung_kg[i] <- agb_lambert_ung(
    grid$DBH[i], grid$height[i], "POPU.TRE", variant = fit
  )$Btotal
}

figure <- utils::read.csv("tests/testthat/fixtures/campbell1985-figure1.csv")
figure$variant <- "dbh"
figure$campbell_uncorrected_kg <- agb_campbell1985(
  figure$DBH, study_area = figure$study_area, bias_correct = FALSE
)$agb_total
grid <- dplyr::left_join(grid, figure, by = c("study_area", "DBH", "variant"))
grid$diff_lambert_ung_kg <- grid$campbell_kg - grid$lambert_ung_kg
grid$diff_lambert_ung_pct <- 100 * grid$diff_lambert_ung_kg / grid$lambert_ung_kg
grid$diff_case_hall_kg <- grid$campbell_kg - grid$case_hall_kg
grid$diff_case_hall_pct <- 100 * grid$diff_case_hall_kg / grid$case_hall_kg

utils::write.csv(
  grid, "tmp/agb_campbell1985_comparison_values.csv", row.names = FALSE, na = ""
)
