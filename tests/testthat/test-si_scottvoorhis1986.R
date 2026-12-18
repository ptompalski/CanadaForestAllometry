testthat::test_that("si_scottvoorhis1986 predicts height from si and returns single-column tibble", {
  out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = c(25, 40, 60),
    si = c(11, 10, 16),
    species = c("ABIE.BAL", "PICE.MAR", "PINU.BAN")
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, "height")
  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_true(all(is.finite(out$height)))
  testthat::expect_true(all(out$height > 0))
})

testthat::test_that("si_scottvoorhis1986 predicts si from height and returns single-column tibble", {
  out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = c(25, 40, 60),
    height = c(5, 8, 20),
    species = c("ABIE.BAL", "PICE.MAR", "PINU.BAN")
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, "si")
  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_true(all(is.finite(out$si)))
  testthat::expect_true(all(out$si > 0))
})

testthat::test_that("ScottVoorhis1986 function matches manual equation evaluation without total-age conversion", {
  ns <- asNamespace("CanadaForestAllometry")
  pars <- get("parameters_ScottVoorhis1986", envir = ns, inherits = FALSE) |>
    dplyr::as_tibble() |>
    dplyr::filter(.data$Species == "ABIE.BAL") |>
    dplyr::slice(1)

  testthat::skip_if_not(nrow(pars) == 1)

  age <- 45
  si_m <- 14
  si_ft <- si_m * 3.28084

  h_ft_expected <- with(
    pars,
    (b1 + b2 * si_ft) * (1 - exp(-b3 * age))^(b4 * (si_ft^b5))
  )
  h_m_expected <- h_ft_expected / 3.28084

  h_out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = age,
    si = si_m,
    species = "ABIE.BAL"
  )
  testthat::expect_equal(h_out$height[[1]], h_m_expected, tolerance = 1e-10)

  si_out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = age,
    height = h_m_expected,
    species = "ABIE.BAL"
  )
  testthat::expect_equal(si_out$si[[1]], si_m, tolerance = 1e-5)
})

testthat::test_that("ScottVoorhis1986 with total-age conversion matches source-form equation", {
  ns <- asNamespace("CanadaForestAllometry")
  pars <- get("parameters_ScottVoorhis1986", envir = ns, inherits = FALSE) |>
    dplyr::as_tibble() |>
    dplyr::filter(.data$Species == "ABIE.BAL") |>
    dplyr::slice(1)

  testthat::skip_if_not(nrow(pars) == 1)

  age <- 45
  si_m <- 14
  si_ft <- si_m * 3.28084

  bh_age <- with(
    pars,
    -(1 / b3) * log(1 - (4.5 / (b1 + b2 * si_ft))^(1 / (b4 * (si_ft^b5))))
  )

  h_ft_expected <- with(
    pars,
    (b1 + b2 * si_ft) * (1 - exp(-b3 * (age + bh_age)))^(b4 * (si_ft^b5))
  )
  h_m_expected <- h_ft_expected / 3.28084

  h_out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = age,
    si = si_m,
    species = "ABIE.BAL",
    convert_to_total_age = TRUE
  )
  testthat::expect_equal(h_out$height[[1]], h_m_expected, tolerance = 1e-10)

  si_out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = age,
    height = h_m_expected,
    species = "ABIE.BAL",
    convert_to_total_age = TRUE
  )
  testthat::expect_equal(si_out$si[[1]], si_m, tolerance = 1e-8)
})

testthat::test_that("ScottVoorhis1986 sugar maple parameters use ACER.SAH", {
  ns <- asNamespace("CanadaForestAllometry")
  pars <- get("parameters_ScottVoorhis1986", envir = ns, inherits = FALSE) |>
    dplyr::as_tibble()

  testthat::expect_true("ACER.SAH" %in% pars$Species)
  testthat::expect_false("ACER.SAC" %in% pars$Species)

  out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = 50,
    si = 20,
    species = "ACER.SAH"
  )
  testthat::expect_true(is.finite(out$height[[1]]))

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 50,
      si = 20,
      species = "ACER.SAC"
    ),
    "No ScottVoorhis1986 parameters found",
    ignore.case = TRUE
  )
})

testthat::test_that("si_scottvoorhis1986 input validation is informative", {
  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = c(20, 30),
      si = c(15, 15, 15),
      species = "ABIE.BAL"
    ),
    "length 1 or",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = c(20, -1),
      height = c(10, 12),
      species = c("ABIE.BAL", "ABIE.BAL")
    ),
    "age.*> 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      height = 10,
      species = "NOPE.SPP"
    ),
    "No ScottVoorhis1986 parameters found",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      height = 10,
      si = 12,
      species = "ABIE.BAL"
    ),
    "exactly one of `height` or `si`",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      species = "ABIE.BAL"
    ),
    "exactly one of `height` or `si`",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      si = 12,
      species = "ABIE.BAL",
      convert_to_total_age = NA
    ),
    "convert_to_total_age.*TRUE or FALSE",
    ignore.case = TRUE
  )
})

testthat::test_that("si_scottvoorhis1986 supports scalar recycling", {
  out <- CanadaForestAllometry::si_scottvoorhis1986(
    age = c(20, 30, 40),
    si = 14,
    species = "ABIE.BAL"
  )

  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_named(out, "height")
  testthat::expect_true(all(is.finite(out$height)))
})

testthat::test_that("si_scottvoorhis1986 validates zero-length and type inputs", {
  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = numeric(0),
      si = numeric(0),
      species = character(0)
    ),
    "length > 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = "20",
      si = 10,
      species = "ABIE.BAL"
    ),
    "age.*numeric",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      si = "10",
      species = "ABIE.BAL"
    ),
    "si.*numeric",
    ignore.case = TRUE
  )
})

testthat::test_that("si_scottvoorhis1986 validates positive finite predictors in both modes", {
  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      si = 0,
      species = "ABIE.BAL"
    ),
    "si.*values > 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      si = NA_real_,
      species = "ABIE.BAL"
    ),
    "si.*cannot contain NA",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      height = 0,
      species = "ABIE.BAL"
    ),
    "height.*values > 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 20,
      height = NA_real_,
      species = "ABIE.BAL"
    ),
    "height.*cannot contain NA",
    ignore.case = TRUE
  )
})

testthat::test_that("si_scottvoorhis1986 catches non-finite and negative height outputs", {
  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 30,
      si = 1e308,
      species = "ABIE.BAL"
    ),
    "Non-finite height prediction",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 30,
      si = 0.01,
      species = "ABIE.BAL"
    ),
    class = "cfa_si_domain"
  )
})

test_that("Scott-Voorhis distinguishes positive height from breast-height conversion", {
  expect_warning(
    h <- si_scottvoorhis1986(10, si = 1, species = "ABIE.BAL")$height,
    class = "cfa_si_scottvoorhis_extrapolation"
  )
  expect_warning(
    back <- si_scottvoorhis1986(10, height = h, species = "ABIE.BAL")$si,
    class = "cfa_si_scottvoorhis_extrapolation"
  )
  expect_equal(back, 1, tolerance = 1e-8)
  expect_error(si_scottvoorhis1986(10, si = 1, species = "ABIE.BAL", convert_to_total_age = TRUE),
               class = "cfa_si_domain")
  expect_error(si_scottvoorhis1986(1, height = 5, species = "ABIE.BAL"),
               class = "cfa_si_domain")
})

test_that("Scott-Voorhis applies Table 4 age limits to converted total age", {
  h <- expect_no_warning(si_scottvoorhis1986(
    16, si = 10, species = "PICE.MAR", convert_to_total_age = TRUE
  ))$height
  back <- expect_no_warning(si_scottvoorhis1986(
    16, height = h, species = "PICE.MAR", convert_to_total_age = TRUE
  ))$si
  expect_equal(back, 10, tolerance = 1e-8)
  expect_warning(si_scottvoorhis1986(16, si = 10, species = "PICE.MAR"),
                 class = "cfa_si_scottvoorhis_extrapolation")
})

testthat::test_that("si_scottvoorhis1986 reports bracketing failure for out-of-domain solve", {
  testthat::expect_error(
    CanadaForestAllometry::si_scottvoorhis1986(
      age = 200,
      height = 0.1,
      species = "ABIE.BAL",
      convert_to_total_age = TRUE
    ),
    "Failed to bracket a site-index solution",
    ignore.case = TRUE
  )
})

testthat::test_that("ScottVoorhis1986 internal solver handles non-finite bh-age evaluations", {
  testthat::expect_error(
    CanadaForestAllometry:::.scottvoorhis1986_solve_si_one(
      age = 30,
      height_ft = 50,
      b1 = 0,
      b2 = 0.1,
      b3 = 0,
      b4 = 1,
      b5 = 0,
      convert_to_total_age = TRUE
    ),
    "Failed to bracket a site-index solution",
    ignore.case = TRUE
  )
})
test_that("Scott-Voorhis inversion extrapolates only to representable roots", {
  expect_warning(
    height <- si_scottvoorhis1986(90, si = 42, species = "PICE.MAR")$height,
    "outside the Table 4 recommended"
  )
  expect_warning(
    si <- si_scottvoorhis1986(90, height = height, species = "PICE.MAR")$si,
    "outside the Table 4 recommended"
  )
  expect_equal(si, 42)
  expect_error(
    si_scottvoorhis1986(50, height = 1e-14, species = "PICE.GLA"),
    "Failed to bracket",
    class = "cfa_si_domain"
  )
})

test_that("Scott-Voorhis rejects a non-finite breast-height age conversion", {
  expect_error(
    .scottvoorhis1986_bhage(si_ft = 50, b1 = 27.1, b2 = 1.13, b3 = 0, b4 = 11.97, b5 = -0.566),
    "breast-height conversion has no finite age",
    class = "cfa_si_domain"
  )
})
