test_that("separate fits use the published components and select height row by row", {
  out <- agb_xing2019(
    25, height = c(NA, 24, 24),
    species = c("picegla", "POPU.TRE", "POPU.BAL")
  )
  expect_s3_class(out, "tbl_df")
  expect_named(out, c(
    "agb_stem", "agb_branches", "agb_foliage", "agb_total",
    "belowground_biomass", "total_biomass"
  ))
  expect_equal(
    unlist(out[1, ], use.names = FALSE)[c(1:3, 5)],
    exp(c(-3.668, -2.010, -0.902, -3.827)) * 25^c(2.761, 1.671, 1.213, 2.419)
  )
  expect_equal(out$agb_branches[2], exp(-2.480) * 25^3.152 * 24^-1.464)
  expect_equal(out$belowground_biomass[3], exp(-9.342) * 25^1.247 * 24^2.810)
  expect_equal(out$agb_total, out$agb_stem + out$agb_branches + out$agb_foliage)
  expect_equal(out$total_biomass, out$agb_total + out$belowground_biomass)
  expect_identical(out[1, ], agb_xing2019(25, species = "PICE.GLA"))
})

test_that("additive aboveground and total fits use different coefficient sets", {
  above <- agb_xing2019(
    25, c(NA, 24), c("PICE.GLA", "POPU.TRE"), variant = "additive_aboveground"
  )
  total <- agb_xing2019(
    25, c(NA, 24), c("PICE.GLA", "POPU.TRE"), variant = "additive_total"
  )
  expect_equal(above$agb_stem, c(exp(-3.351) * 25^2.670, exp(-3.059) * 25^1.741 * 24^0.911))
  expect_equal(total$agb_stem, c(exp(-3.521) * 25^2.723, exp(-3.109) * 25^1.750 * 24^0.920))
  expect_equal(
    total$belowground_biomass,
    c(exp(-3.959) * 25^2.457, exp(-2.138) * 25^1.814 * 24^0.034)
  )
  expect_identical(above$belowground_biomass, rep(NA_real_, 2))
  expect_identical(above$total_biomass, rep(NA_real_, 2))
  expect_equal(total$total_biomass, total$agb_total + total$belowground_biomass)
})

test_that("input validation preserves vector semantics and never substitutes another fit", {
  empty <- agb_xing2019(numeric(), species = character())
  expect_identical(empty, agb_xing2019(25, species = "PICE.GLA")[0, ])
  expect_identical(agb_xing2019(25, numeric(), "PICE.GLA"), empty)
  expect_identical(
    agb_xing2019(25, NA, "PICE.GLA"),
    agb_xing2019(25, species = "PICE.GLA")
  )
  expect_error(agb_xing2019(0, species = "PICE.GLA"), "DBH.*> 0")
  expect_error(agb_xing2019(25, 1.29, "PICE.GLA"), "height.*>= 1.3")
  expect_no_error(agb_xing2019(25, 1.3, "PICE.GLA"))
  expect_error(agb_xing2019(25, Inf, "PICE.GLA"), "height.*finite")
  expect_error(agb_xing2019(25, "24", "PICE.GLA"), "height.*numeric")
  expect_error(agb_xing2019(matrix(c(20, 25)), species = "PICE.GLA"), "DBH.*numeric vector")
  expect_error(agb_xing2019(25, matrix(NA), "PICE.GLA"), "height.*numeric vector")
  expect_error(agb_xing2019(25, species = NA_character_), "species.*NA")
  expect_error(agb_xing2019(25, species = "PICE.MAR"), "Invalid: PICE.MAR")
  expect_error(agb_xing2019(25, species = "POPU.BAL", variant = "additive_total"), "Invalid: POPU.BAL")
  expect_error(agb_xing2019(25, species = "POPU.BAL", variant = "add"), "variant")
  expect_error(agb_xing2019(20:22, 18:19, "PICE.GLA"), "Incompatible input lengths")
  expect_error(agb_xing2019(1e200, species = "PICE.GLA"), "positive, finite biomass")
})

test_that("regional predictions have comparable magnitudes to national AGB", {
  species <- rep(c("PICE.GLA", "POPU.TRE", "POPU.BAL"), each = 3)
  DBH <- rep(c(22.5, 27.5, 32.5), 3)
  for (height in list(NA_real_, rep(c(20, 23, 26), 3))) {
    xing <- agb_xing2019(DBH, height, species)
    national <- agb_lambert_ung(DBH, height, species)
    ratio <- xing$agb_total / national$Btotal
    expect_true(all(ratio > 0.5 & ratio < 2))
    expect_true(all(vapply(split(xing$agb_total, species), function(x) all(diff(x) > 0), logical(1))))
  }
  roots <- agb_xing2019(DBH, 23, species)$belowground_biomass
  expect_true(all(vapply(split(roots, species), function(x) all(diff(x) > 0), logical(1))))
})
