test_that("Xu predicts total dry biomass for mixed species in input order", {
  out <- agb_xu2021(
    DBH = 20,
    species = c("poputre", "LARI.LAR"),
    FFP = c(80, NA),
    MAT = c(NA, -2)
  )

  expect_s3_class(out, "tbl_df")
  expect_named(out, "agb_total")
  # Calculated directly from the printed equations, not source benchmark data.
  expect_equal(out$agb_total, c(124.219770714665, 113.423413621631))
  expect_equal(
    agb_xu2021(c(10, 20), "POPU.TRE", FFP = 80)$agb_total[2],
    out$agb_total[1]
  )
  expect_equal(agb_xu2021(20, "LARI.LAR", MAT = -2)$agb_total, out$agb_total[2])
  expect_identical(agb_xu2021(numeric(), character())$agb_total, numeric())
})

test_that("Xu accepts bare NA in unused climate inputs", {
  expect_identical(
    agb_xu2021(20, "POPU.TRE", FFP = 80, MAT = NA),
    agb_xu2021(20, "POPU.TRE", FFP = 80)
  )
  expect_identical(
    agb_xu2021(c(15, 20), "LARI.LAR", FFP = c(NA, NA), MAT = 2),
    agb_xu2021(c(15, 20), "LARI.LAR", MAT = 2)
  )
  expect_error(agb_xu2021(20, "POPU.TRE", FFP = NA), "FFP.*cannot contain NA")
  expect_error(agb_xu2021(20, "LARI.LAR", FFP = FALSE, MAT = 2), "FFP.*numeric")
})

test_that("Xu recycles scalar inputs against empty climate predictors", {
  expect_identical(agb_xu2021(20, "POPU.TRE", FFP = numeric())$agb_total, numeric())
  expect_identical(agb_xu2021(20, "LARI.LAR", MAT = numeric())$agb_total, numeric())
})

test_that("Xu requires valid DBH, supported species, and the relevant climate input", {
  expect_error(agb_xu2021(0, "POPU.TRE", FFP = 80), "DBH.*> 0")
  expect_error(agb_xu2021(matrix(c(20, 25)), "POPU.TRE", FFP = 80), "DBH.*numeric vector")
  expect_error(agb_xu2021(20, "POPU.TRE", FFP = 80, MAT = matrix(NA)), "MAT.*numeric vector")
  expect_error(agb_xu2021(20, NA_character_, FFP = 80), "species.*NA")
  expect_error(agb_xu2021(20, "PICE.MAR", FFP = 80), "Invalid: PICE.MAR")
  expect_error(agb_xu2021(20, "POPU.TRE", FFP = "80"), "FFP.*numeric")
  expect_error(agb_xu2021(20, "LARI.LAR", MAT = "0"), "MAT.*numeric")
  expect_error(agb_xu2021(20, "POPU.TRE"), "FFP.*NA")
  expect_error(agb_xu2021(20, "LARI.LAR"), "MAT.*NA")
  expect_error(agb_xu2021(20, "LARI.LAR", MAT = Inf), "MAT.*finite")
  expect_error(agb_xu2021(20, "POPU.TRE", FFP = -1), "FFP.*>= 0")
  expect_error(
    agb_xu2021(c(10, 15, 20), "POPU.TRE", FFP = c(75, 80)),
    "Incompatible input lengths"
  )
  expect_error(agb_xu2021(20, "LARI.LAR", MAT = -30), "positive, finite biomass")
})

test_that("Xu warns without clamping extrapolations", {
  expect_no_warning(agb_xu2021(
    c(1.5, 44.5), c("POPU.TRE", "LARI.LAR"), FFP = c(40, 999), MAT = c(-99, 6.6)
  ))
  warnings <- character()
  out <- withCallingHandlers(
    agb_xu2021(
      c(48, 20, 30), c("POPU.TRE", "LARI.LAR", "POPU.TRE"),
      FFP = c(80, NA, 130), MAT = c(NA, 8, NA)
    ),
    CanadaForestAllometry_agb_out_of_range = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  expect_match(warnings, "3 rows outside")
  expect_match(warnings, "DBH.*\\(1\\)")
  expect_match(warnings, "FFP.*\\(3\\)")
  expect_match(warnings, "MAT.*\\(2\\)")
  expect_gt(out$agb_total[1], agb_xu2021(47.2, "POPU.TRE", FFP = 80)$agb_total)
  expect_gt(out$agb_total[2], agb_xu2021(20, "LARI.LAR", MAT = 6.6)$agb_total)
  expect_gt(out$agb_total[3], agb_xu2021(30, "POPU.TRE", FFP = 122)$agb_total)
})

test_that("Xu predictions are plausible relative to Lambert-Ung DBH-only biomass", {
  DBH <- c(10, 20, 35)
  for (species in c("POPU.TRE", "LARI.LAR")) {
    xu <- if (species == "POPU.TRE") {
      agb_xu2021(DBH, species, FFP = 81)$agb_total
    } else {
      agb_xu2021(DBH, species, MAT = 1.4)$agb_total
    }
    lambert_ung <- agb_lambert_ung(DBH, species = species, variant = "dbh")$Btotal
    expect_true(all(diff(xu) > 0))
    expect_true(all(xu / lambert_ung > 0.5 & xu / lambert_ung < 2))
  }
})
