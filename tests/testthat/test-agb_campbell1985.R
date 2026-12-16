test_that("uncorrected DBH-only predictions reproduce the fitted curves in Figure 1", {
  ref <- utils::read.csv(testthat::test_path("fixtures", "campbell1985-figure1.csv"))
  agb <- agb_campbell1985(ref$DBH, study_area = ref$study_area, bias_correct = FALSE)
  expect_named(agb, "agb_total")
  expect_s3_class(agb, "tbl_df")
  expect_true(all(abs(agb$agb_total - ref$figure_kg) <= ref$tolerance_kg))
})

test_that("all eight fits apply the published SEE by default and allow opting out", {
  areas <- c("fort_mcmurray", "yukon", "carbondale_river", "drywood_creek")
  dbh <- c(20, 15, 22, 18)
  height <- c(22, 18, 19, 12)

  expected_dbh <- exp(c(-2.2950, -2.1879, -2.5380, -2.3953)) *
    dbh^c(2.4341, 2.3500, 2.3865, 2.2759)
  expect_equal(
    agb_campbell1985(
      dbh, species = "poputre", study_area = areas, bias_correct = FALSE
    )$agb_total,
    expected_dbh
  )
  expect_equal(
    agb_campbell1985(dbh, study_area = areas)$agb_total,
    expected_dbh * exp(c(0.100, 0.270, 0.120, 0.173)^2 / 2)
  )

  expected_dh <- exp(c(-3.4980, -2.9733, -3.2803, -2.6520)) *
    (dbh^2 * height)^c(0.9490, 0.8792, 0.9179, 0.8580)
  expect_equal(
    agb_campbell1985(
      dbh, height, study_area = areas, variant = "dbh_height", bias_correct = FALSE
    )$agb_total,
    expected_dh
  )
  expect_equal(
    agb_campbell1985(dbh, height, study_area = areas, variant = "dbh_height")$agb_total,
    expected_dh * exp(c(0.107, 0.057, 0.127, 0.161)^2 / 2)
  )
})

test_that("tree inputs recycle and unused or invalid inputs fail explicitly", {
  area <- "yukon"
  expect_equal(
    agb_campbell1985(20, c(15, 20), study_area = area, variant = "dbh_height")$agb_total,
    exp(-2.9733 + 0.057^2 / 2) * (20^2 * c(15, 20))^0.8792
  )
  expect_identical(
    agb_campbell1985(numeric(), study_area = area),
    tibble::tibble(agb_total = numeric())
  )
  expect_error(agb_campbell1985(20), "study_area")
  expect_error(agb_campbell1985(20, study_area = "AB"), "Invalid: AB")
  expect_error(agb_campbell1985(20, study_area = NA_character_), "study_area.*NA")
  expect_error(agb_campbell1985(matrix(20), study_area = area), "must be vectors")
  expect_error(agb_campbell1985(0, study_area = area), "DBH.*> 0")
  expect_error(agb_campbell1985(Inf, study_area = area), "DBH.*finite")
  expect_error(agb_campbell1985(20, species = 1, study_area = area), "species.*character")
  expect_error(agb_campbell1985(20, species = "POPU.BAL", study_area = area), "Invalid: POPU.BAL")
  expect_error(agb_campbell1985(20, 15, study_area = area, variant = "dbh"), "does not use.*height")
  expect_error(agb_campbell1985(20, study_area = area, variant = "dbh_height"), "height.*NULL")
  expect_error(agb_campbell1985(20, 1.29, study_area = area), "height.*>= 1.3")
  expect_error(agb_campbell1985(20, study_area = area, variant = "auto"), "variant")
  expect_error(agb_campbell1985(20, study_area = area, bias_correct = NA), "bias_correct.*logical")
  expect_error(
    agb_campbell1985(10:12, study_area = c("yukon", "drywood_creek")),
    "Incompatible input lengths"
  )
  expect_error(agb_campbell1985(1e200, study_area = area), "positive, finite biomass")
})

test_that("Campbell infers the height variant and accepts species factors", {
  expect_identical(
    agb_campbell1985(20, c(1.3, 15), factor("POPU.TRE"), "yukon"),
    agb_campbell1985(20, c(1.3, 15), "POPU.TRE", "yukon", variant = "dbh_height")
  )
})

test_that("DBH-plus-height predictions have plausible magnitudes and trends", {
  areas <- c("fort_mcmurray", "yukon", "carbondale_river", "drywood_creek")
  dbh <- rep(c(15, 20, 20), each = 4)
  height <- rep(c(15, 15, 22), each = 4)
  local <- agb_campbell1985(
    dbh, height, study_area = rep(areas, 3), variant = "dbh_height"
  )$agb_total
  national <- agb_lambert_ung(dbh, height, "POPU.TRE", variant = "dbh_height")$Btotal
  expect_true(all(local[5:8] > local[1:4]))
  expect_true(all(local[9:12] > local[5:8]))
  expect_true(all(local / national > 0.5 & local / national < 2))
})
