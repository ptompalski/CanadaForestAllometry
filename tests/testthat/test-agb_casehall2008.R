test_that("the ten regional fits return Table 2 equation values in input order", {
  species <- c(
    "PICE.GLA", "PICE.MAR", "pinuconlat", "PINU.BAN", "LARI.LAR",
    "ABIE.LAS", "ABIE.BAL", "POPU.TRE", "POPU.BAL", "BETU.PAP"
  )
  # Direct evaluations of CF * exp(b0) * DBH^b1, not published predictions.
  expected <- c(
    105.2532919351, 127.8167691336, 122.7459711199, 125.6924583667,
    132.0767106865, 126.2310262280, 119.6630145371, 123.9638201729,
    173.2170876939, 121.3789480931
  )
  expect_equal(
    agb_casehall2008(20, rev(species)),
    tibble::tibble(agb_total = rev(expected))
  )
  expect_equal(
    agb_casehall2008(c(10, 20), "picemar")$agb_total,
    1.024 * exp(-2.276) * c(10, 20)^2.371
  )
  empty <- tibble::tibble(agb_total = numeric())
  expect_identical(agb_casehall2008(numeric(), "PICE.MAR"), empty)
  expect_identical(agb_casehall2008(20, character()), empty)
})

test_that("observed DBH endpoints are inclusive and warnings are species-specific", {
  expect_no_warning(
    agb_casehall2008(c(2.0, 45.3, 3.4, 38.9), rep(c("PICE.GLA", "PICE.MAR"), each = 2))
  )
  expect_warning(
    out <- agb_casehall2008(c(2.0, 2.0, 39.0), c("PICE.GLA", "PICE.MAR", "PICE.MAR")),
    "2 rows.*extrapolated",
    class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_equal(nrow(out), 3L)
  expect_true(all(out$agb_total > 0))
})

test_that("invalid inputs and numerically unusable results fail explicitly", {
  expect_error(agb_casehall2008(matrix(20), "PICE.MAR"), "must be vectors")
  expect_error(agb_casehall2008(20, 1), "species.*character")
  expect_error(agb_casehall2008(0, "PICE.MAR"), "DBH.*> 0")
  expect_error(agb_casehall2008(Inf, "PICE.MAR"), "DBH.*finite")
  expect_error(agb_casehall2008(NA_real_, "PICE.MAR"), "DBH.*NA")
  expect_error(agb_casehall2008(20, NA_character_), "species.*NA")
  expect_error(agb_casehall2008(20, "PINU.CON.CON"), "Invalid: PINU.CON.CON")
  expect_error(agb_casehall2008(20, "PINU.CON"), "Invalid: PINU.CON")
  expect_error(
    agb_casehall2008(c(10, 15, 20), c("PICE.MAR", "PICE.GLA")),
    "Incompatible input lengths"
  )
  expect_error(agb_casehall2008(1e200, "PICE.MAR"), "positive, finite biomass")
})

test_that("Case and Hall accept factor species codes", {
  expect_identical(agb_casehall2008(20, factor("picemar")), agb_casehall2008(20, "PICE.MAR"))
})

test_that("regional and national biomass are of comparable magnitude (plausibility only)", {
  species <- c("PICE.GLA", "PICE.MAR", "PINU.CON.LAT", "POPU.BAL")
  national_species <- c("PICE.GLA", "PICE.MAR", "PINU.CON", "POPU.BAL")
  local <- agb_casehall2008(rep(c(10, 30), each = 4), rep(species, 2))$agb_total
  national <- agb_lambert_ung(
    rep(c(10, 30), each = 4),
    species = rep(national_species, 2),
    variant = "dbh"
  )$Btotal
  expect_true(all(local[5:8] > local[1:4]))
  expect_true(all(local / national > 0.5 & local / national < 2))
})
