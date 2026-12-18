testthat::test_that("Ung2009 returns expected columns for variant='both'", {
  out <- CanadaForestAllometry::Ung2009(
    species = "ABIE.BAL",
    age = c(10, 20, 30),
    GDD = 1500,
    MAP = 800,
    variant = "both"
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_identical(names(out), c("age", "H", "BA", "V", "V2"))
  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_true(all(out$H > 0))
  testthat::expect_true(all(out$BA > 0))
  testthat::expect_true(all(out$V > 0))
  testthat::expect_true(all(out$V2 > 0))
})

testthat::test_that("Ung2009 supports Nat1 and Nat2 output modes", {
  o1 <- CanadaForestAllometry::Ung2009(
    species = "ABIE.BAL",
    age = 15:17,
    GDD = 1200,
    MAP = 700,
    variant = "Nat1"
  )
  o2 <- CanadaForestAllometry::Ung2009(
    species = "ABIE.BAL",
    age = 15:17,
    GDD = 1200,
    MAP = 700,
    variant = "Nat2"
  )

  testthat::expect_identical(names(o1), c("age", "H", "BA", "V"))
  testthat::expect_identical(names(o2), c("age", "V2"))
})

testthat::test_that("Ung2009 validates inputs", {
  testthat::expect_error(
    CanadaForestAllometry::Ung2009(
      species = "ABIE.BAL",
      age = c(0, 5),
      GDD = 1500,
      MAP = 800
    ),
    "age.*> 0"
  )

  testthat::expect_error(
    CanadaForestAllometry::Ung2009(
      species = "ABIE.BAL",
      age = 1:5,
      GDD = "bad",
      MAP = 800
    ),
    "GDD.*numeric"
  )

  testthat::expect_error(
    CanadaForestAllometry::Ung2009(
      species = 1,
      age = 1:5,
      GDD = 1500,
      MAP = 800
    ),
    "species.*character vector"
  )

  testthat::expect_error(
    CanadaForestAllometry::Ung2009(
      species = "XXXX.SPP",
      age = 1:5,
      GDD = 1500,
      MAP = 800
    ),
    "Species not covered"
  )
})

test_that("Ung2009 preserves row alignment across species and predictor vectors", {
  batch <- Ung2009(
    c(30, 40, 50),
    c("ABIEBAL", "PICE.MAR", "ABIE.BAL"),
    1500,
    c(750, 800, 900)
  )
  expected <- dplyr::bind_rows(
    Ung2009(30, "ABIE.BAL", 1500, 750),
    Ung2009(40, "PICE.MAR", 1500, 800),
    Ung2009(50, "ABIE.BAL", 1500, 900)
  )
  expect_equal(batch, expected)
  expect_equal(Ung2009(30, c("ABIE.BAL", "PICE.MAR"), 1500, 800)$age, c(30, 30))
  expect_error(
    Ung2009(30:32, "PICE.MAR", c(1200, 1500), 800),
    "Incompatible input lengths"
  )
})

test_that("Ung2009 handles missing and empty records without accepting nonfinite predictors", {
  one <- Ung2009(30, "PICE.MAR", 1500, 800)
  expect_identical(Ung2009(numeric(), "PICE.MAR", 1500, 800), one[0, ])
  mixed <- Ung2009(
    c(30, NA_real_, 30),
    c("PICE.MAR", "PICE.MAR", NA),
    1500,
    800
  )
  expect_identical(mixed[1, ], one)
  expect_true(all(is.na(mixed[2:3, -1])))
  expect_identical(Ung2009(NA, "PICE.MAR", 1500, 800), mixed[2, ])
  expect_error(Ung2009(Inf, "PICE.MAR", 1500, 800), "finite")
  expect_error(Ung2009(30, "PICE.MAR", NaN, 800), "finite")
})

test_that("Ung2009 warns on the uncertified legacy maple selector", {
  expect_warning(
    out <- Ung2009(50, "ACER.SAC", 1500, 800),
    class = "ctae_ung2009_unverified_species"
  )
  expect_true(is.finite(out$V2))
})

test_that("Ung2009 black spruce predictions agree with published Tables 4 and 5", {
  out <- Ung2009(50, "PICE.MAR", 1500, 800)
  expect_equal(
    unlist(out[-1], use.names = FALSE),
    c(11.11451398728, 11.39966886000, 44.15895423783, 51.28815135597),
    tolerance = 5e-5
  )
})
