testthat::test_that("vol_kozak94: basic output structure and types", {
  out <- vol_kozak94(
    DBH = 20,
    height = 20,
    species = "PSEU.MEN",
    bec_zone = "CWH"
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(nrow(out), 1)

  # Always required
  testthat::expect_true(all(c("vol_total", "vol_merchantable") %in% names(out)))

  testthat::expect_true(is.numeric(out$vol_total))
  testthat::expect_true(is.numeric(out$vol_merchantable))

  testthat::expect_true(is.finite(out$vol_total))
  testthat::expect_true(is.finite(out$vol_merchantable))

  testthat::expect_gte(out$vol_total, 0)
  testthat::expect_gte(out$vol_merchantable, 0)

  # Merchantable should never exceed total
  testthat::expect_lte(out$vol_merchantable, out$vol_total)

  # Optional columns (only test if your function returns them)
  if (all(c("vol_stump", "vol_top") %in% names(out))) {
    testthat::expect_true(is.numeric(out$vol_stump))
    testthat::expect_true(is.numeric(out$vol_top))

    testthat::expect_true(is.finite(out$vol_stump))
    testthat::expect_true(is.finite(out$vol_top))

    testthat::expect_gte(out$vol_stump, 0)
    testthat::expect_gte(out$vol_top, 0)

    testthat::expect_equal(
      out$vol_total,
      out$vol_stump + out$vol_merchantable + out$vol_top,
      tolerance = 1e-10
    )
  }
})


testthat::test_that("vol_kozak94: BEC zone is case/whitespace insensitive", {
  out1 <- vol_kozak94(
    DBH = 20,
    height = 20,
    species = "PSEU.MEN",
    bec_zone = "CWH"
  )
  out2 <- vol_kozak94(
    DBH = 20,
    height = 20,
    species = "PSEU.MEN",
    bec_zone = "  cwh  "
  )

  testthat::expect_equal(out1$vol_total, out2$vol_total, tolerance = 1e-12)
  testthat::expect_equal(
    out1$vol_merchantable,
    out2$vol_merchantable,
    tolerance = 1e-12
  )
})


testthat::test_that("vol_kozak94: total volume is calculated for small trees (dbh < mindbh)", {
  mc <- get_merch_criteria(
    "BC",
    species = "PSEU.MEN",
    bec_zone = "CWH",
    verbose = FALSE
  ) |>
    dplyr::slice(1)

  testthat::expect_true(all(c("mindbh_cm") %in% names(mc)))
  mindbh <- mc$mindbh_cm[[1]]

  # choose DBH just below mindbh but still > 0
  dbh_small <- max(0.5, mindbh - 1)

  out <- vol_kozak94(
    DBH = dbh_small,
    height = 10,
    species = "PSEU.MEN",
    bec_zone = "CWH"
  )

  # merchantable must be zero below mindbh
  testthat::expect_equal(out$vol_merchantable, 0)

  # but total should still be > 0 (regression target)
  testthat::expect_true(out$vol_total > 0)
})


testthat::test_that("vol_kozak94: merchantable volume is positive for a clearly merchantable tree (when feasible)", {
  mc <- get_merch_criteria(
    "BC",
    species = "PSEU.MEN",
    bec_zone = "CWH",
    verbose = FALSE
  ) |>
    dplyr::slice(1)

  mindbh <- mc$mindbh_cm[[1]]
  topdbh <- mc$topdbh_cm[[1]]

  dbh_big <- max(mindbh, topdbh) + 10

  out <- vol_kozak94(
    DBH = dbh_big,
    height = 25,
    species = "PSEU.MEN",
    bec_zone = "CWH"
  )

  testthat::expect_true(out$vol_merchantable > 0)
  testthat::expect_lte(out$vol_merchantable, out$vol_total)
})


testthat::test_that("vol_kozak94: vectorized inputs return same-length output and sane values", {
  DBH <- c(4, 6, 8, 12, 25)
  H <- c(6, 8, 10, 16, 28)

  out <- vol_kozak94(
    DBH = DBH,
    height = H,
    species = rep("PSEU.MEN", length(DBH)),
    bec_zone = rep("CWH", length(DBH))
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(nrow(out), length(DBH))

  testthat::expect_true(all(is.finite(out$vol_total)))
  testthat::expect_true(all(is.finite(out$vol_merchantable)))

  testthat::expect_true(all(out$vol_total >= 0))
  testthat::expect_true(all(out$vol_merchantable >= 0))

  testthat::expect_true(all(out$vol_merchantable <= out$vol_total))

  # Optional: if stump/top are returned, also check total = parts
  if (all(c("vol_stump", "vol_top") %in% names(out))) {
    testthat::expect_true(all(is.finite(out$vol_stump)))
    testthat::expect_true(all(is.finite(out$vol_top)))
    testthat::expect_true(all(out$vol_stump >= 0))
    testthat::expect_true(all(out$vol_top >= 0))

    testthat::expect_equal(
      out$vol_total,
      out$vol_stump + out$vol_merchantable + out$vol_top,
      tolerance = 1e-10
    )
  }
})

testthat::test_that("vol_kozak94: errors when multiple parameter rows are returned", {
  ns <- asNamespace("CanadaForestAllometry")

  mock_mc <- tibble::tibble(
    stumpht_m = 0.3,
    topdbh_cm = 10,
    mindbh_cm = 5
  )

  mock_p <- tibble::tibble(
    a0 = c(1, 1),
    a1 = c(1, 1),
    a2 = c(1.01, 1.01),
    b0 = c(0, 0),
    b1 = c(0, 0),
    b2 = c(0, 0),
    b3 = c(0, 0),
    b4 = c(0, 0),
    b5 = c(0, 0),
    b6 = c(0, 0),
    log_bias_factor = c(1, 1), bias_signf = c(0, 0)
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mock_mc,
      get_volume_params = function(...) mock_p,
      .package = "CanadaForestAllometry"
    ),
    "Multiple Kozak94 parameter rows returned",
    fixed = FALSE
  )
})

testthat::test_that("vol_kozak94: errors on missing/non-finite/invalid parameters", {
  ns <- asNamespace("CanadaForestAllometry")

  mock_mc <- tibble::tibble(
    stumpht_m = 0.3,
    topdbh_cm = 10,
    mindbh_cm = 5
  )

  p_missing <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b0 = 0, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0,
    log_bias_factor = 1, bias_signf = 0
  )
  p_nonfinite <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b0 = 0, b1 = 0, b2 = 0, b3 = 0, b4 = NA_real_, b5 = 0, b6 = 0,
    log_bias_factor = 1, bias_signf = 0
  )
  p_bias_bad <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b0 = 0, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, b6 = 0,
    log_bias_factor = 0, bias_signf = 1
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mock_mc,
      get_volume_params = function(...) p_missing,
      .package = "CanadaForestAllometry"
    ),
    "Missing parameter columns",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mock_mc,
      get_volume_params = function(...) p_nonfinite,
      .package = "CanadaForestAllometry"
    ),
    "is not finite",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mock_mc,
      get_volume_params = function(...) p_bias_bad,
      .package = "CanadaForestAllometry"
    ),
    "log_bias_factor must be > 0",
    fixed = FALSE
  )
})

testthat::test_that("vol_kozak94: errors on missing/invalid merchantability criteria", {
  ns <- asNamespace("CanadaForestAllometry")

  p_ok <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b0 = 0, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, b6 = 0,
    log_bias_factor = 1, bias_signf = 0
  )

  mc_missing_col <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10)
  mc_empty <- tibble::tibble(
    jurisdiction = character(0),
    species = character(0),
    stumpht_m = numeric(0),
    topdbh_cm = numeric(0),
    mindbh_cm = numeric(0)
  )
  mc_bad_stump <- tibble::tibble(stumpht_m = -1, topdbh_cm = 10, mindbh_cm = 5)
  mc_bad_top <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 0, mindbh_cm = 5)
  mc_bad_mindbh <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10, mindbh_cm = -1)

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_missing_col,
      get_volume_params = function(...) p_ok,
      .package = "CanadaForestAllometry"
    ),
    "get_merch_criteria\\(\\) missing columns",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_empty,
      get_volume_params = function(...) p_ok,
      .package = "CanadaForestAllometry"
    ),
    "No merchantability criteria found",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_bad_stump,
      get_volume_params = function(...) p_ok,
      .package = "CanadaForestAllometry"
    ),
    "Invalid stumpht_m",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_bad_top,
      get_volume_params = function(...) p_ok,
      .package = "CanadaForestAllometry"
    ),
    "Invalid topdbh_cm",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_bad_mindbh,
      get_volume_params = function(...) p_ok,
      .package = "CanadaForestAllometry"
    ),
    "Invalid mindbh_cm",
    fixed = FALSE
  )
})

testthat::test_that("vol_kozak94: errors on no params, bad form factor, bad DIB, and solver issues", {
  ns <- asNamespace("CanadaForestAllometry")

  mc_ok <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10, mindbh_cm = 5)

  p_empty <- tibble::tibble(
    a0 = numeric(0), a1 = numeric(0), a2 = numeric(0),
    b0 = numeric(0), b1 = numeric(0), b2 = numeric(0), b3 = numeric(0),
    b4 = numeric(0), b5 = numeric(0), b6 = numeric(0),
    log_bias_factor = numeric(0), bias_signf = numeric(0)
  )
  p_ff_bad <- tibble::tibble(
    a0 = -1, a1 = 1, a2 = 1.01,
    b0 = 0, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, b6 = 0,
    log_bias_factor = 1, bias_signf = 0
  )
  p_dib_bad <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b0 = -1e308, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, b6 = 0,
    log_bias_factor = 1, bias_signf = 0
  )
  p_solver_bad <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b0 = 0, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, b6 = 0,
    log_bias_factor = 1, bias_signf = 0
  )
  mc_hm_bad <- tibble::tibble(stumpht_m = 30, topdbh_cm = 10, mindbh_cm = 5)

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_ok,
      get_volume_params = function(...) p_empty,
      .package = "CanadaForestAllometry"
    ),
    "No Kozak94 parameters found",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_ok,
      get_volume_params = function(...) p_ff_bad,
      .package = "CanadaForestAllometry"
    ),
    "Form factor is non-finite or <= 0",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_ok,
      get_volume_params = function(...) p_dib_bad,
      .package = "CanadaForestAllometry"
    ),
    "Failed computing DIB at 0.3 m",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_ok,
      get_volume_params = function(...) p_solver_bad,
      .package = "CanadaForestAllometry"
    ),
    "Merchantable height solver failed",
    fixed = FALSE
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak94(DBH = 20, height = 20, species = "PSEU.MEN", bec_zone = "CWH"),
      get_merch_criteria = function(...) mc_hm_bad,
      get_volume_params = function(...) p_dib_bad,
      .package = "CanadaForestAllometry"
    ),
    "Failed computing DIB at 0.3 m|merchantable height is invalid",
    fixed = FALSE
  )
})
testthat::test_that("vol_kozak94 accepts a height of exactly 1.3 m", {
  out_13 <- vol_kozak94(
    DBH = 20,
    height = 1.3,
    species = "PSEU.MEN",
    bec_zone = "CWH"
  )

  testthat::expect_gt(out_13$vol_total, 0)
  testthat::expect_gte(out_13$vol_merchantable, 0)
})

test_that("Kozak94 integrates a taller stump once and applies only marked bias corrections", {
  p <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1, b0 = 1, b1 = 0, b2 = 0, b3 = 0,
    b4 = 0, b5 = 0, b6 = 0, log_bias_factor = 1.02, bias_signf = 0
  )
  local_mocked_bindings(
    get_volume_params = function(...) p,
    get_merch_criteria = function(...) {
      tibble::tibble(stumpht_m = 0.8, topdbh_cm = 999, mindbh_cm = 5)
    }
  )

  h <- c(0, 0.3, 0.8, 1.8, 2)
  d <- 25 * (1 - sqrt(pmax(h, 0.3) / 2)) / 0.9
  expected <- 0.00007854 * sum(diff(h) * (head(d, -1)^2 + tail(d, -1)^2) / 2)
  uncorrected <- vol_kozak94(25, 2, "PSEU.MEN", "CWH")
  expect_equal(uncorrected$vol_total, expected)
  expect_equal(uncorrected$vol_merchantable, 0)

  p$bias_signf <- 1
  expect_equal(vol_kozak94(25, 2, "PSEU.MEN", "CWH")$vol_total, expected * 1.02^2)

  p$bias_signf <- 2
  expect_error(vol_kozak94(25, 2, "PSEU.MEN", "CWH"), "bias_signf must be 0 or 1")
})

testthat::test_that("vol_kozak94 can return zero merchantable above mindbh for very short trees", {
  mc <- get_merch_criteria(
    "BC",
    species = "POPU.BAL",
    bec_zone = "BWBS",
    verbose = FALSE
  ) |>
    dplyr::slice(1)

  testthat::expect_true(all(c("mindbh_cm") %in% names(mc)))

  dbh <- max(20, mc$mindbh_cm[[1]])

  out <- vol_kozak94(
    DBH = dbh,
    height = 1.31,
    species = "POPU.BAL",
    bec_zone = "BWBS"
  )

  testthat::expect_true(out$vol_total > 0)
  # Cross-platform numerics can yield tiny positive merchantable volumes at
  # this edge case (height very near the 1.3 m minimum).
  testthat::expect_gte(out$vol_merchantable, 0)
  testthat::expect_lte(out$vol_merchantable, 0.005)
})

testthat::test_that("vol_kozak94 errors clearly for unsupported BEC zones (no mocks)", {
  testthat::expect_error(
    vol_kozak94(
      DBH = 20,
      height = 20,
      species = "PSEU.MEN",
      bec_zone = "ZZZ"
    ),
    "No Kozak94 parameters found",
    ignore.case = TRUE
  )
})
test_that("Kozak Table 1 transcription fixes yield usable BEC taper fits", {
  species <- c("ABIE.BAL", "PINU.ALB", "TSUG.HET", "PINU.MON", "PSEU.MEN", "PINU.PON")
  zone <- c("CWH", "ESSF", "SBS", "IDF", "ICH", "PP")
  out <- vol_kozak94(rep(30.5, 6), rep(18, 6), species, zone)
  expect_true(all(out$vol_total > 0.2 & out$vol_total < 1))
  expect_true(all(out$vol_merchantable > 0 & out$vol_merchantable < out$vol_total))

  whitebark <- get_volume_params("regional_kozak94", "PINU.ALB", subregion = "ESSF")
  expect_equal(c(whitebark$b4, whitebark$b5, whitebark$bias_signf), c(-43.7179, -0.423541, 0))
  white_pine <- get_volume_params("regional_kozak94", "PINU.MON", subregion = "IDF")
  expect_equal(c(white_pine$a2, white_pine$b3), c(1.000253, -37.1234))
})
