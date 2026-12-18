testthat::test_that("si_huang1994 predicts height from si and returns single-column tibble", {
  out <- CanadaForestAllometry::si_huang1994(
    age = c(20, 35, 50),
    si = c(12, 16, 20),
    species = c("PICE.GLA", "PINU.CON", "POPU.TRE"),
    natural_subregion = c("All", "All", "All")
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, "height")
  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_true(all(is.finite(out$height)))
  testthat::expect_true(all(out$height > 0))
})

testthat::test_that("si_huang1994 predicts si from height and returns single-column tibble", {
  h_in <- CanadaForestAllometry::si_huang1994(
    age = c(20, 35, 50),
    si = c(12, 16, 20),
    species = c("PICE.GLA", "PINU.CON", "POPU.TRE"),
    natural_subregion = c("All", "All", "All")
  ) |>
    dplyr::pull(height)

  out <- CanadaForestAllometry::si_huang1994(
    age = c(20, 35, 50),
    height = h_in,
    species = c("PICE.GLA", "PINU.CON", "POPU.TRE"),
    natural_subregion = c("All", "All", "All")
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, "si")
  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_true(all(is.finite(out$si)))
  testthat::expect_true(all(out$si > 0))
})

test_that("mature Huang 1994 inversion recovers the published biological solution", {
  si <- si_huang1994(age = 100, height = 27.9, species = "PICE.GLA")$si
  # Huang et al. (1994), Appendix 1 SAS worked example.
  expect_lt(abs(si - 17.1557), 1e-4)

  age <- c(60, 100, 140)
  target <- c(8, 15, 22)
  h <- si_huang1994(age = age, si = target, species = "PICE.MAR")$height
  expect_equal(si_huang1994(age = age, height = h, species = "PICE.MAR")$si,
               target, tolerance = 1e-7)
})

testthat::test_that("si_huang1994 matches Huang1994 table reference points", {
  refs <- dplyr::tibble(
    species = c(
      "PSEU.MEN", "PICE.GLA", "PINU.CON", "POPU.TRE",
      "POPU.BAL", "POPU.BAL", "POPU.TRE", "PICE.MAR",
      "ABIE.BAL", "PINU.CON", "ABIE.BAL", "PINU.BAN",
      "PINU.BAN", "PSEU.MEN", "PICE.MAR", "PICE.GLA"
    ),
    natural_subregion = rep("All", 16),
    age = c(25, 100, 100, 100, 25, 100, 25, 25, 25, 25, 100, 25, 100, 100, 100, 25),
    si = c(10, 18, 18, 18, 10, 18, 10, 10, 10, 10, 18, 10, 18, 18, 18, 10),
    height_table = c(5.3, 28.9, 25.4, 26.3, 5.0, 26.5, 5.0, 5.6, 5.0, 5.5, 28.1, 5.6, 24.7, 26.3, 26.5, 4.8)
  )

  pred <- CanadaForestAllometry::si_huang1994(
    age = refs$age,
    si = refs$si,
    species = refs$species,
    natural_subregion = refs$natural_subregion
  )

  abs_error <- abs(pred$height - refs$height_table)
  testthat::expect_true(all(is.finite(abs_error)))
  testthat::expect_lte(max(abs_error), 0.06)
  testthat::expect_lte(mean(abs_error), 0.04)
})

test_that("Huang regional groups accept verified current and legacy codes", {
  pairs <- list(c("DMW", "DM", "2"), c("M", "MT", "9"),
                c("BSA", "4"), c("LBH", "UBH", "21"))
  for (codes in pairs) {
    result <- si_huang1994(40, si = 18, species = "PICE.GLA", natural_subregion = codes)
    expect_equal(result$height, rep(result$height[[1]], length(codes)))
    expect_false(isTRUE(all.equal(
      result$height[[1]], si_huang1994(40, si = 18, species = "PICE.GLA")$height
    )))
  }
  expect_equal(
    si_huang1994(40, si = 18, species = "ABIE.BAL", natural_subregion = "LF"),
    si_huang1994(40, si = 18, species = "ABIE.BAL")
  )
  expect_error(si_huang1994(40, si = 18, species = "ABIE.BAL", natural_subregion = "TYPO"),
               "No Huang1994 parameters")
})

testthat::test_that("si_huang1994 supports provincial natural_subregion aliases", {
  x1 <- CanadaForestAllometry::si_huang1994(
    age = 35,
    si = 16,
    species = "PICE.GLA",
    natural_subregion = "All"
  )$height[[1]]

  x2 <- CanadaForestAllometry::si_huang1994(
    age = 35,
    si = 16,
    species = "PICE.GLA",
    natural_subregion = "provincial"
  )$height[[1]]

  x3 <- CanadaForestAllometry::si_huang1994(
    age = 35,
    si = 16,
    species = "PICE.GLA",
    natural_subregion = "province"
  )$height[[1]]

  testthat::expect_equal(x1, x2, tolerance = 1e-12)
  testthat::expect_equal(x1, x3, tolerance = 1e-12)
})

testthat::test_that("si_huang1994 input validation is informative", {
  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = numeric(0),
      si = numeric(0),
      species = character(0),
      natural_subregion = character(0)
    ),
    "length > 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = 20,
      height = 10,
      si = 12,
      species = "PICE.GLA"
    ),
    "exactly one of `height` or `si`",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = 20,
      si = 12,
      species = "PICE.GLA",
      natural_subregion = "bogus"
    ),
    "No Huang1994 parameters found",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = 20,
      si = 12,
      species = "PICE.GLA",
      natural_subregion = "bogus"
    ),
    "Allowed subregions by species",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = c(20, 30),
      si = c(12, 14, 16),
      species = c("PICE.GLA", "PICE.GLA"),
      natural_subregion = "All"
    ),
    "length 1 or",
    ignore.case = TRUE
  )
})

testthat::test_that("si_huang1994 handles defensive non-finite/negative outputs", {
  mock_prepare_si <- function(...) {
    tibble::tibble(
      age = 10,
      si = 12,
      Species = "PICE.GLA",
      base_age_bh = 50,
      b0 = 0.01, b1 = 0.1, b2 = 2, b3 = 0.8, b4 = -0.2, b5 = 0.3
    )
  }
  mock_prepare_h <- function(...) {
    tibble::tibble(
      age = 10,
      height = 5,
      Species = "PICE.GLA",
      base_age_bh = 50,
      b0 = 0.01, b1 = 0.1, b2 = 2, b3 = 0.8, b4 = -0.2, b5 = 0.3
    )
  }

  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_huang1994(age = 10, si = 12, species = "PICE.GLA"),
      .huang1994_prepare = mock_prepare_si,
      .huang1994_height_one = function(...) Inf,
      .package = "CanadaForestAllometry"
    ),
    "Non-finite height prediction",
    ignore.case = TRUE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_huang1994(age = 10, si = 12, species = "PICE.GLA"),
      .huang1994_prepare = mock_prepare_si,
      .huang1994_height_one = function(...) -1,
      .package = "CanadaForestAllometry"
    ),
    "Negative height prediction",
    ignore.case = TRUE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_huang1994(age = 10, height = 5, species = "PICE.GLA"),
      .huang1994_prepare = mock_prepare_h,
      .huang1994_solve_si_one = function(...) Inf,
      .package = "CanadaForestAllometry"
    ),
    "Non-finite site index prediction",
    ignore.case = TRUE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      CanadaForestAllometry::si_huang1994(age = 10, height = 5, species = "PICE.GLA"),
      .huang1994_prepare = mock_prepare_h,
      .huang1994_solve_si_one = function(...) -1,
      .package = "CanadaForestAllometry"
    ),
    "Negative site index prediction",
    ignore.case = TRUE
  )
})

testthat::test_that("si_huang1994 catches extra input edge cases", {
  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = 20,
      si = 1.3,
      species = "PICE.GLA",
      natural_subregion = "All"
    ),
    "must contain values > 1.3",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = 20,
      si = 12,
      species = "PICE.GLA",
      natural_subregion = 1
    ),
    "natural_subregion.*character",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::si_huang1994(
      age = c(20, 21),
      si = c(12, 13),
      species = c("PICE.GLA", "PICE.GLA"),
      natural_subregion = c("All", NA_character_)
    ),
    "cannot contain NA",
    ignore.case = TRUE
  )
})

testthat::test_that("internal Huang solvers hit fallback and exact-root branches", {
  solve_one <- get(".huang1994_solve_si_one", envir = asNamespace("CanadaForestAllometry"))

  # exact-root return branch: f(si) = si - height has exact root at lower bound
  exact <- testthat::with_mocked_bindings(
    solve_one(age = 10, height = 1.300001, pars = tibble::tibble(dummy = 1)),
    .huang1994_height_one = function(age, si, pars) si,
    .package = "CanadaForestAllometry"
  )
  testthat::expect_equal(exact, 1.300001, tolerance = 1e-12)

  # bracket-fail fallback branch: all NaN predictions
  testthat::expect_error(
    testthat::with_mocked_bindings(
      solve_one(age = 10, height = 5, pars = tibble::tibble(dummy = 1)),
      .huang1994_height_one = function(age, si, pars) NaN,
      .package = "CanadaForestAllometry"
    ),
    "Failed to bracket",
    ignore.case = TRUE
  )
})

testthat::test_that("internal Huang height solver defensive NaN guards are covered", {
  h_one <- get(".huang1994_height_one", envir = asNamespace("CanadaForestAllometry"))

  pars_ok <- tibble::tibble(
    Species = "PICE.GLA",
    base_age_bh = 50,
    b0 = 0.010168,
    b1 = 0.004801,
    b2 = 4.997735,
    b3 = 0.802776,
    b4 = -0.243297,
    b5 = 0.325438
  )

  # s <= 0 guard
  testthat::expect_true(is.nan(h_one(age = 25, si = 1.3, pars = pars_ok)))

  # non-finite numerator/denominator guard
  pars_bad_num <- dplyr::mutate(pars_ok, b0 = NA_real_)
  testthat::expect_true(is.nan(h_one(age = 25, si = 10, pars = pars_bad_num)))

  # non-finite ratio guard
  pars_bad_ratio <- dplyr::mutate(pars_ok, b3 = NA_real_)
  testthat::expect_true(is.nan(h_one(age = 25, si = 10, pars = pars_bad_ratio)))
})

testthat::test_that("internal Huang prepare catches ambiguous natural_subregion matches", {
  prepare_fn <- get(".huang1994_prepare", envir = asNamespace("CanadaForestAllometry"))

  mock_pars_ambig <- tibble::tibble(
    Species = c("PICE.GLA", "PICE.GLA"),
    natural_regions = c("ALP,SA", "ALP,UF"),
    base_age_bh = c(50, 50),
    b0 = c(0.01, 0.02),
    b1 = c(0.1, 0.1),
    b2 = c(2, 2),
    b3 = c(0.8, 0.8),
    b4 = c(-0.2, -0.2),
    b5 = c(0.3, 0.3),
    subregion_req = c("ALP,SA", "ALP,UF"),
    subregion_group = c("ALP,SA", "ALP,UF"),
    subregion_lookup = c("ALP", "ALP")
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      prepare_fn(
        age = 20,
        x = 15,
        species = "PICE.GLA",
        natural_subregion = "ALP",
        x_name = "si"
      ),
      .huang1994_parameters = function() mock_pars_ambig,
      .package = "CanadaForestAllometry"
    ),
    "Ambiguous Huang1994 parameter match",
    ignore.case = TRUE
  )
})
test_that("Huang 1994 rejects breast-height boundary inputs before inversion", {
  expect_error(si_huang1994(20, height = 1.3, species = "PICE.GLA"),
               class = "cfa_si_domain")
  expect_error(si_huang1994(50, si = 1.3, species = "PICE.GLA"),
               class = "cfa_si_domain")
})

test_that("Huang 1994 resolves a narrow increasing branch above the curve minimum", {
  # At BHA 60, the provincial white-spruce curve has a minimum near SI 1.3000681.
  height <- 1.30405567
  si <- si_huang1994(60, height = height, species = "PICE.GLA")$si
  expect_gt(si, 1.3000681)
  expect_equal(
    si_huang1994(60, si = si, species = "PICE.GLA")$height,
    height,
    tolerance = 1e-8
  )
  expect_error(si_huang1994(60, height = 1.304, species = "PICE.GLA"),
               "Failed to bracket", class = "cfa_si_domain")
})
