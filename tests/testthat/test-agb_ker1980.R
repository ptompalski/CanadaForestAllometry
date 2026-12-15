test_that("Ker reproduces the reported balsam-fir crown shares", {
  out <- agb_ker1980(c(5, 25), "ABIE.BAL")

  # Ker (1980), p. 6: percentages rounded to the nearest point.
  expect_equal(round(100 * out$agb_crown / out$agb_total), c(45, 24))
})

test_that("Ker uses the separate dry and fresh fits and their corrections", {
  dry <- agb_ker1980(10, "BETU.PAP")
  fresh <- agb_ker1980(10, "BETU.PAP", weight_basis = "fresh")

  expect_s3_class(dry, "tbl_df")
  expect_named(dry, c(
    "agb_stem_wood", "agb_stem_bark", "agb_stem", "agb_branches",
    "agb_foliage", "agb_crown", "agb_total"
  ))
  expect_identical(names(fresh), names(dry))
  # Table 8 gives independent equations for total AGB and each component.
  expect_equal(dry$agb_total, 1.01 * exp(-2.2308) * 10^2.4313)
  expect_equal(dry$agb_branches, 1.11 * exp(-4.4464) * 10^2.5073)
  expect_equal(fresh$agb_total, 1.01 * exp(-1.6631) * 10^2.4312)
  expect_equal(fresh$agb_crown, 1.09 * exp(-3.1785) * 10^2.3732)
  expect_identical(fresh$agb_branches, NA_real_)
  expect_identical(fresh$agb_foliage, NA_real_)
})

test_that("Ker supports all ten species and preserves input order and recycling", {
  species <- c(
    "betupop", "PICE.GLA", "PINU.BAN", "ACER.RUB", "ABIE.BAL",
    "POPU.TRE", "LARI.LAR", "PINU.RES", "PICE.MAR", "BETU.PAP"
  )
  dry <- agb_ker1980(10, species)
  fresh <- agb_ker1980(10, species, weight_basis = "fresh")

  # Table 10 is grey birch; Table 2 is white spruce.
  expect_equal(
    dry$agb_total[1:2],
    c(1.01 * exp(-2.1053) * 10^2.3123, 1.01 * exp(-2.2662) * 10^2.2907)
  )
  expect_true(all(agb_ker1980(20, species)$agb_total > dry$agb_total))
  expect_true(all(fresh$agb_total > dry$agb_total))
  expect_equal(agb_ker1980(rep(10, 10), species), dry)
  expect_equal(agb_ker1980(numeric(), "ABIE.BAL"), dry[0, ])
  expect_equal(agb_ker1980(10, character()), dry[0, ])
})

test_that("Ker warns at species-specific sample limits and returns extrapolations", {
  expect_no_warning(agb_ker1980(c(1.5, 32.1), "ABIE.BAL"))
  expect_warning(
    out <- agb_ker1980(25, c("ABIE.BAL", "BETU.POP")),
    "1 row outside",
    class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_true(all(is.finite(out$agb_total)))
})

test_that("Ker rejects invalid inputs and nonrepresentable predictions", {
  expect_error(agb_ker1980(0, "ABIE.BAL"), "DBH.*> 0")
  expect_error(agb_ker1980(Inf, "ABIE.BAL"), "DBH.*finite")
  expect_error(agb_ker1980(10, "PICE.RUB"), "Invalid: PICE.RUB")
  expect_error(agb_ker1980(1:3, c("ABIE.BAL", "PICE.GLA")), "Incompatible input lengths")
  expect_error(agb_ker1980(10, "ABIE.BAL", weight_basis = "green"), "weight_basis")
  expect_error(agb_ker1980(1e200, "ABIE.BAL"), "positive, finite biomass")
})
