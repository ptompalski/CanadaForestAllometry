test_that("Freedman reproduces the corrected red maple weights in Table 16", {
  ref <- utils::read.csv(testthat::test_path("fixtures", "freedman1982-table16.csv"))
  out <- agb_freedman1982(ref$DBH, "ACER.RUB")

  expect_equal(round(out$agb_merch_stem, 2), ref$agb_merch_stem)
  expect_equal(round(out$agb_crown_1, 2), ref$agb_crown_1)
  expect_equal(round(out$agb_total, 2), ref$agb_total)
  expect_true(all(out$agb_merch_stem + out$agb_crown_1 > out$agb_total))
})

test_that("Freedman keeps source crown definitions and unavailable fits distinct", {
  species <- c("BETU.PAP", "abiebal")
  dry <- agb_freedman1982(15, species)
  fresh <- agb_freedman1982(15, species, weight_basis = "fresh")

  expect_s3_class(dry, "tbl_df")
  expect_named(dry, c(
    "agb_merch_stem_wood", "agb_merch_stem_bark", "agb_merch_stem",
    "agb_stem_wood", "agb_stem_bark", "agb_stem", "agb_dead_branches",
    "agb_live_branches", "agb_foliage", "agb_crown_1", "agb_crown_2", "agb_total"
  ))
  expect_identical(names(fresh), names(dry))
  expect_equal(fresh$agb_total[1], 1.03 * exp(-1.3049) * 15^2.3268)
  expect_equal(fresh$agb_crown_1[1], 1.04 * exp(-0.7476) * 15^1.7027)
  expect_equal(fresh$agb_crown_2[2], 1.07 * exp(-0.9367) * 15^1.8305)
  expect_identical(fresh$agb_crown_1[2], NA_real_)
  expect_identical(fresh$agb_crown_2[1], NA_real_)
  expect_true(all(is.na(fresh$agb_foliage)))
  expect_true(all(is.na(dry[1, c("agb_stem", "agb_crown_2", "agb_dead_branches")])))
  expect_true(dry$agb_crown_2[2] > dry$agb_crown_1[2])
})

test_that("Freedman vectorizes across all ten species on both weight bases", {
  species <- c(
    "ABIE.BAL", "PICE.GLA", "PICE.MAR", "PICE.RUB", "ACER.RUB",
    "ACER.SAH", "BETU.ALL", "BETU.PAP", "POPU.GRA", "POPU.TRE"
  )
  dry <- agb_freedman1982(10, species)
  fresh <- agb_freedman1982(10, species, weight_basis = "fresh")

  expect_equal(rowSums(!is.na(dry)), rep(c(12, 7), c(4, 6)))
  expect_equal(rowSums(!is.na(fresh)), rep(3, 10))
  expect_true(all(agb_freedman1982(20, species)$agb_total > dry$agb_total))
  expect_true(all(fresh$agb_total > dry$agb_total))
  expect_equal(agb_freedman1982(rep(10, 10), species), dry)
  expect_identical(agb_freedman1982(numeric(), "ABIE.BAL"), dry[0, ])
  expect_identical(agb_freedman1982(10, character()), dry[0, ])
})

test_that("Freedman warns only outside the observed species DBH ranges", {
  expect_no_warning(agb_freedman1982(c(2.5, 28.3), "ABIE.BAL"))
  expect_warning(
    out <- agb_freedman1982(27, c("POPU.TRE", "POPU.GRA")),
    "1 row outside",
    class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_true(all(is.finite(out$agb_total)))
})

test_that("Freedman rejects invalid or nonrepresentable inputs", {
  expect_error(agb_freedman1982(0, "ABIE.BAL"), "DBH.*> 0")
  expect_error(agb_freedman1982(Inf, "ABIE.BAL"), "DBH.*finite")
  expect_error(agb_freedman1982(10, "ACER.SAC"), "Invalid: ACER.SAC")
  expect_error(
    agb_freedman1982(1:3, c("ABIE.BAL", "PICE.GLA")), "Incompatible input lengths"
  )
  expect_error(agb_freedman1982(10, "ABIE.BAL", "green"), "weight_basis")
  expect_error(agb_freedman1982(1e200, "ABIE.BAL"), "positive, finite biomass")
})
