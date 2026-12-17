test_that("published pooled equations use log10, stand age, and the printed CF", {
  dbh <- agb_bondlamberty2002(10, "picemar", 69)
  expect_equal(dbh$agb_total, 1.057 * 10^(3.011 + 1.202 - 0.010 * 69 + 0.011 * 69) / 1000)
  expect_equal(dbh$agb_foliage_new, 1.163 * 10^(2.191 + 0.396 - 0.023 * 69 + 0.019 * 69) / 1000)
  expect_false(isTRUE(all.equal(
    dbh$agb_total, dbh$agb_stem + dbh$agb_branches + dbh$agb_foliage
  )))

  d0 <- agb_bondlamberty2002(species = "PINU.BAN", stand_age = 18, D0 = 2, variant = "d0")
  expect_equal(
    d0$agb_total,
    1.021 * 10^(1.515 + (2.577 - 0.016 * 18) * log10(2) + 0.009 * 18) / 1000
  )
  expect_equal(
    agb_bondlamberty2002(1, "LARI.LAR", 18)$agb_foliage,
    1.027 * 10^1.727 / 1000
  )
})

test_that("both variants cover six groups and recycle row-level inputs", {
  species <- c("POPU.TRE", "BETU.PAP", "PICE.MAR", "PINU.BAN", "LARI.LAR", "SALI.SPP")
  dbh <- agb_bondlamberty2002(0.6, species, c(18, 10, 18, 18, 18, 10))
  d0 <- agb_bondlamberty2002(species = species, stand_age = 18, D0 = 1, variant = "d0")
  expect_s3_class(dbh, "tbl_df")
  for (out in list(dbh, d0)) {
    expect_equal(nrow(out), 6L)
    expect_true(all(out$agb_total > 0))
    expect_identical(which(!is.na(out$agb_foliage_new)), c(3L, 4L))
    expect_identical(which(!is.na(out$agb_foliage_old)), c(3L, 4L))
  }
  expect_equal(agb_bondlamberty2002(numeric(), "POPU.TRE", 18), dbh[0, ])
  expect_equal(agb_bondlamberty2002(1, character(), 18), dbh[0, ])
})

test_that("invalid predictor combinations and unusable results fail explicitly", {
  expect_error(agb_bondlamberty2002(1, "POPU.TRE", 18, D0 = 1), "does not use.*D0")
  expect_error(agb_bondlamberty2002(1, "POPU.TRE", 18, variant = "d0"), "does not use.*DBH")
  expect_error(agb_bondlamberty2002(species = "POPU.TRE", stand_age = 18), "DBH.*NULL")
  expect_error(agb_bondlamberty2002(0, "POPU.TRE", 18), "DBH.*> 0")
  expect_error(agb_bondlamberty2002(1, "POPU.TRE", NA_real_), "stand_age.*NA")
  expect_error(agb_bondlamberty2002(matrix(1), "POPU.TRE", 18), "must be vectors")
  expect_error(agb_bondlamberty2002(1, "PICE.GLA", 18), "Invalid: PICE.GLA")
  expect_error(agb_bondlamberty2002(1:3, "POPU.TRE", c(18, 35)), "Incompatible input lengths")
  expect_error(agb_bondlamberty2002(10, "POPU.TRE", 1e6), "positive, finite biomass")
})

test_that("extrapolation is flagged per row, not per component", {
  expect_warning(
    out <- agb_bondlamberty2002(c(0.7, 0.8, 0.7), "BETU.PAP", c(10, 10, 131)),
    "2 rows.*extrapolated",
    class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_named(out, paste0("agb_", c(
    "stem", "branches", "branches_new", "branches_old", "foliage", "foliage_new",
    "foliage_old", "wood", "total"
  )))
  expect_true(all(is.finite(out$agb_total)))
})

test_that("DBH totals are of comparable magnitude for boreal tree fits", {
  species <- c("POPU.TRE", "PICE.MAR", "PINU.BAN")
  local <- agb_bondlamberty2002(c(10, 8, 10), species, c(53, 69, 63))$agb_total
  national <- agb_lambert_ung(c(10, 8, 10), species = species, variant = "dbh")$Btotal
  expect_true(all(local / national > 0.3 & local / national < 3))
})
