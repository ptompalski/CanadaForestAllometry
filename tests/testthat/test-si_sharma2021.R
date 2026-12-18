testthat::test_that("si_sharma2021 predicts total height from site index by default", {
  out <- CanadaForestAllometry::si_sharma2021(
    age = c(60, 80),
    si = c(14, 13),
    species = c("PINU.BAN", "PICE.MAR")
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, "height")
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_true(all(is.finite(out$height)))
  testthat::expect_true(all(out$height > 1.3))
})

testthat::test_that("si_sharma2021 predicts site index from total height by default", {
  h_in <- CanadaForestAllometry::si_sharma2021(
    age = c(60, 80),
    si = c(14, 13),
    species = c("PINU.BAN", "PICE.MAR")
  ) |>
    dplyr::pull(height)

  out <- CanadaForestAllometry::si_sharma2021(
    age = c(60, 80),
    height = h_in,
    species = c("PINU.BAN", "PICE.MAR")
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, "si")
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_equal(out$si, c(14, 13), tolerance = 1e-10)
})

testthat::test_that("si_sharma2021 matches manual equation evaluation", {
  age <- c(60, 80)
  si <- c(14, 13)
  species <- c("PINU.BAN", "PICE.MAR")

  a0 <- c(25.1986, 28.0245)
  a1 <- c(1.2233, 1.2645)

  h_expected <- a0 / (1 - (1 - a0 / si) * (50 / age)^a1)

  h_out <- CanadaForestAllometry::si_sharma2021(
    age = age,
    si = si,
    species = species
  )
  testthat::expect_equal(h_out$height, h_expected + 1.3, tolerance = 1e-10)

  si_out <- CanadaForestAllometry::si_sharma2021(
    age = age,
    height = h_expected + 1.3,
    species = species
  )
  testthat::expect_equal(si_out$si, si, tolerance = 1e-10)
})

testthat::test_that("si_sharma2021 supports source-scale height with total_height = FALSE", {
  age <- c(60, 80)
  si <- c(14, 13)
  species <- c("PINU.BAN", "PICE.MAR")

  a0 <- c(25.1986, 28.0245)
  a1 <- c(1.2233, 1.2645)

  h_bh_expected <- a0 / (1 - (1 - a0 / si) * (50 / age)^a1)

  h_out <- CanadaForestAllometry::si_sharma2021(
    age = age,
    si = si,
    species = species,
    total_height = FALSE
  )
  testthat::expect_equal(h_out$height, h_bh_expected, tolerance = 1e-10)

  si_out <- CanadaForestAllometry::si_sharma2021(
    age = age,
    height = h_bh_expected,
    species = species,
    total_height = FALSE
  )
  testthat::expect_equal(si_out$si, si, tolerance = 1e-10)
})

testthat::test_that("si_sharma2021 supports custom base age and scalar recycling", {
  out <- CanadaForestAllometry::si_sharma2021(
    age = c(40, 60, 80),
    si = 13,
    species = "PINU.BAN",
    base_age = 25
  )

  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_named(out, "height")
  testthat::expect_true(all(is.finite(out$height)))
  testthat::expect_true(all(out$height > 1.3))
})

testthat::test_that("si_sharma2021 input validation is informative", {
  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = c(20, 30),
      si = c(12, 12, 12),
      species = "PINU.BAN"
    ),
    "length 1 or",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = 0,
      si = 12,
      species = "PINU.BAN"
    ),
    "age.*> 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = 20,
      height = 10,
      si = 12,
      species = "PINU.BAN"
    ),
    "exactly one of `height` or `si`",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = 20,
      species = "PINU.BAN"
    ),
    "exactly one of `height` or `si`",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = 20,
      si = 12,
      species = "ABIE.BAL"
    ),
    "No Sharma2021 parameters found",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = 20,
      si = 12,
      species = "PINU.BAN",
      base_age = 0
    ),
    "base_age.*> 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = 20,
      height = 1.3,
      species = "PINU.BAN"
    ),
    "height.*> 1.3",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = 20,
      si = 12,
      species = "PINU.BAN",
      total_height = NA
    ),
    "total_height.*TRUE/FALSE",
    ignore.case = TRUE
  )
})

testthat::test_that("si_sharma2021 validates zero-length inputs", {
  testthat::expect_error(
    CanadaForestAllometry::si_sharma2021(
      age = numeric(0),
      si = numeric(0),
      species = character(0)
    ),
    "length > 0",
    ignore.case = TRUE
  )
})

test_that("Sharma McDill-Amateis inputs stay below the native asymptote", {
  for (total_height in c(FALSE, TRUE)) {
    offset <- if (total_height) 1.3 else 0
    h <- si_sharma2021(c(20, 100), si = 25.1986 - 1e-4, species = "PINU.BAN",
                      total_height = total_height)$height
    expect_true(all(diff(h) > 0) && all(h < 25.1986 + offset))
    for (delta in c(0, 0.1)) {
      expect_error(si_sharma2021(100, si = 25.1986 + delta, species = "PINU.BAN",
                                 total_height = total_height), class = "cfa_si_domain")
      expect_error(si_sharma2021(100, height = 25.1986 + offset + delta,
                                 species = "PINU.BAN", total_height = total_height),
                   class = "cfa_si_domain")
    }
    expect_equal(si_sharma2021(c(20, 100), height = h, species = "PINU.BAN",
                              total_height = total_height)$si, rep(25.1986 - 1e-4, 2))
  }
})

testthat::test_that("si_sharma2021 catches non-finite and negative height predictions", {
  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_sharma2021(
        age = 20,
        si = 12,
        species = "PINU.BAN"
      ),
      .mcdill_amateis_height = function(age, si, base_age, a0, a1) c(Inf),
      .package = "CanadaForestAllometry"
    ),
    "Non-finite height prediction",
    ignore.case = TRUE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_sharma2021(
        age = 20,
        si = 12,
        species = "PINU.BAN"
      ),
      .mcdill_amateis_height = function(age, si, base_age, a0, a1) c(-1),
      .package = "CanadaForestAllometry"
    ),
    "Negative height prediction",
    ignore.case = TRUE
  )
})

testthat::test_that("si_sharma2021 catches non-finite and negative site-index predictions", {
  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_sharma2021(
        age = 20,
        height = 10,
        species = "PINU.BAN"
      ),
      .mcdill_amateis_si = function(age, height, base_age, a0, a1) c(Inf),
      .package = "CanadaForestAllometry"
    ),
    "Non-finite site index prediction",
    ignore.case = TRUE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_sharma2021(
        age = 20,
        height = 10,
        species = "PINU.BAN"
      ),
      .mcdill_amateis_si = function(age, height, base_age, a0, a1) c(-1),
      .package = "CanadaForestAllometry"
    ),
    "Negative site index prediction",
    ignore.case = TRUE
  )
})
