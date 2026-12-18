# tests/testthat/test-vol-kozak88-wrappers.R

test_that("vol_* kozak88 wrappers return expected shape and non-negative volumes", {
  skip_if_not(exists("get_volume_params", mode = "function"))
  skip_if_not(exists("get_merch_criteria", mode = "function"))

  # pick species that should exist in each parameter table (adjust if needed)
  ab_sp <- "PICE.MAR"
  mb_sp <- "PINU.BAN"
  sk_sp <- "PICE.GLA"

  ab <- vol_huang94(
    DBH = 20,
    height = 20,
    species = ab_sp,
    natural_subregion = "Province"
  )
  mb <- vol_klos2007(
    DBH = 20,
    height = 20,
    species = mb_sp,
    ecozone = "Province"
  )
  sk <- vol_galbella94(DBH = 20, height = 20, species = sk_sp)

  for (x in list(ab, mb, sk)) {
    expect_s3_class(x, "tbl_df")
    expect_named(x, c("vol_total", "vol_merchantable"))
    expect_equal(nrow(x), 1)
    expect_true(all(is.finite(unlist(x))))
    expect_true(all(unlist(x) >= 0))
    expect_true(x$vol_total[[1]] >= x$vol_merchantable[[1]])
  }
})

test_that("Klos selects regional coefficients for equivalent ecozone identifiers", {
  regional <- function(zone) vol_klos2007(20, 15, "PICE.GLA", ecozone = zone)
  expect_no_warning(shield <- regional("Boreal Shield"))
  expect_no_warning(plains <- regional("Boreal Plains"))
  expect_false(isTRUE(all.equal(shield, regional("Province"))))
  expect_false(isTRUE(all.equal(plains, shield)))
  expect_equal(regional(6), shield)
  expect_equal(regional("Bouclier boréal"), shield)
  expect_equal(regional("BP"), plains)
  expect_equal(regional("9"), plains)
  expect_equal(
    get_volume_params("regional_klos2007", "PICE.GLA", subregion = "6")$Subregion,
    "Boreal Shield"
  )
  dispatched <- vol(20, 15, "PICE.GLA", "MB", subregion = "6", pick_best = FALSE)[[1]]
  expect_equal(dispatched$vol_total[dispatched$model_id == "regional_klos2007"], shield$vol_total)
  expect_warning(fallback <- regional("Taiga Plains"), "using Province parameters")
  expect_equal(fallback, regional("Province"))
  expect_error(regional("Not an ecozone"), class = "ctae_unknown_ecozone")
})

test_that("vol_kozak88_engine recycles scalars and returns correct row count", {
  # call engine directly (internal); use ::: in tests
  skip_if_not(
    "vol_kozak88_engine" %in%
      getNamespaceExports("CanadaForestAllometry") ||
      exists(
        "vol_kozak88_engine",
        envir = asNamespace("CanadaForestAllometry"),
        inherits = FALSE
      )
  )

  eng <- CanadaForestAllometry:::vol_kozak88_engine

  # use a wrapper-known model/species (AB example); adjust if needed
  res <- eng(
    DBH = c(15, 25, 35),
    height = 20,
    species = "PICE.MAR",
    subregion = "Province",
    jurisdiction = "AB",
    model_id = "regional_huang94"
  )

  expect_s3_class(res, "tbl_df")
  expect_named(res, c("vol_total", "vol_merchantable"))
  expect_equal(nrow(res), 3)
  expect_true(all(is.finite(unlist(res))))
  expect_true(all(unlist(res) >= 0))
  expect_true(all(res$vol_total >= res$vol_merchantable))
})

test_that("length incompatibility aborts with clear message", {
  eng <- CanadaForestAllometry:::vol_kozak88_engine

  expect_error(
    eng(
      DBH = c(10, 20),
      height = c(15, 20, 25),
      species = "PICE.MAR",
      subregion = "Province",
      jurisdiction = "AB",
      model_id = "regional_huang94"
    ),
    "Incompatible input lengths",
    fixed = FALSE
  )
})

test_that("DBH below mindbh returns zero merchantable but non-zero total", {
  skip_if_not(exists("get_merch_criteria", mode = "function"))

  sp <- "PICE.MAR"
  mc <- get_merch_criteria("AB", species = sp, verbose = FALSE)
  if (nrow(mc) == 0) {
    mc <- get_merch_criteria("AB", species = "ALL", verbose = FALSE)
  }
  skip_if(nrow(mc) == 0)

  mindbh <- mc$mindbh_cm[[1]]
  skip_if(!is.finite(mindbh))

  dbh <- max(0.5, mindbh - 0.1)

  out <- vol_huang94(
    DBH = dbh,
    height = 20,
    species = sp,
    natural_subregion = "Province"
  )

  expect_equal(out$vol_merchantable[[1]], 0)
  expect_true(out$vol_total[[1]] > 0)
})

test_that("subregion fallback emits a warning when requested subregion missing", {
  eng <- CanadaForestAllometry:::vol_kozak88_engine

  # Choose a clearly bogus subregion to force fallback.
  # If your parameter tables actually include 'BOGUS', change this string.
  expect_warning(
    eng(
      DBH = 25,
      height = 20,
      species = "PICE.MAR",
      subregion = "BOGUS_SUBREGION",
      jurisdiction = "AB",
      model_id = "regional_huang94",
      fallback_subregion = "Province",
      subregion_map = c("UB" = "LBH")
    ),
    "using Province parameters instead",
    fixed = FALSE
  )
})

test_that("AB subregion_map UB -> LBH behaves consistently when UB is used", {
  # This test checks mapping runs without error and returns a valid tibble.
  # It does NOT require UB params to exist; UB should be mapped to LBH before lookup.
  out <- vol_huang94(
    DBH = 25,
    height = 20,
    species = "PICE.MAR",
    natural_subregion = "UB"
  )
  expect_s3_class(out, "tbl_df")
  expect_named(out, c("vol_total", "vol_merchantable"))
  expect_true(all(is.finite(unlist(out))))
  expect_true(all(unlist(out) >= 0))
  expect_true(out$vol_total[[1]] >= out$vol_merchantable[[1]])
})

test_that("missing parameters aborts with informative message (valid model_id)", {
  eng <- CanadaForestAllometry:::vol_kozak88_engine

  expect_warning(
    expect_error(
      eng(
        DBH = 25,
        height = 20,
        species = "PICE.MAR",
        subregion = "NOT_A_REAL_SUBREGION",
        jurisdiction = "AB",
        model_id = "regional_huang94",
        fallback_subregion = "ALSO_NOT_REAL"
      ),
      "No parameters found",
      fixed = FALSE
    ),
    "no parameters for",
    fixed = FALSE
  )
})
test_that("Kozak88 wrappers compute total volume for small trees (below mindbh)", {
  skip_if_not(exists("get_merch_criteria", mode = "function"))

  sp <- "PICE.MAR"

  mc <- get_merch_criteria("AB", species = sp, verbose = FALSE)
  if (nrow(mc) == 0) {
    mc <- get_merch_criteria("AB", species = "ALL", verbose = FALSE)
  }
  skip_if(nrow(mc) == 0)

  mindbh <- mc$mindbh_cm[[1]]
  skip_if(!is.finite(mindbh))

  # choose DBH strictly below merchantability threshold
  dbh_small <- max(0.5, mindbh - 1)

  out <- vol_huang94(
    DBH = dbh_small,
    height = 15,
    species = sp,
    natural_subregion = "Province"
  )

  # merchantable volume must be zero
  expect_equal(out$vol_merchantable[[1]], 0)

  # total volume must still be positive (regression target)
  expect_true(out$vol_total[[1]] > 0)
})

test_that("vol_kozak88_engine errors when merch criteria schema/values are invalid", {
  ns <- asNamespace("CanadaForestAllometry")

  mc_missing <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10)
  mc_badvals <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10, mindbh_cm = Inf)

  valid_p <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, p = 0.225
  )

  expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak88_engine(
        DBH = 20, height = 20, species = "PICE.MAR", subregion = "Province",
        jurisdiction = "AB", model_id = "regional_huang94"
      ),
      get_merch_criteria = function(...) mc_missing,
      get_volume_params = function(...) valid_p,
      .package = "CanadaForestAllometry"
    ),
    "missing columns",
    fixed = FALSE
  )

  expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak88_engine(
        DBH = 20, height = 20, species = "PICE.MAR", subregion = "Province",
        jurisdiction = "AB", model_id = "regional_huang94"
      ),
      get_merch_criteria = function(...) mc_badvals,
      get_volume_params = function(...) valid_p,
      .package = "CanadaForestAllometry"
    ),
    "non-finite values",
    fixed = FALSE
  )
})

test_that("vol_kozak88_engine errors when returned parameter row is invalid", {
  ns <- asNamespace("CanadaForestAllometry")

  mc_ok <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10, mindbh_cm = 5)
  p_bad <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, p = 1
  )

  expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak88_engine(
        DBH = 20, height = 20, species = "PICE.MAR", subregion = "Province",
        jurisdiction = "AB", model_id = "regional_huang94"
      ),
      get_merch_criteria = function(...) mc_ok,
      get_volume_params = function(...) p_bad,
      .package = "CanadaForestAllometry"
    ),
    "p outside",
    fixed = FALSE
  )
})

test_that("vol_kozak88_engine errors when merch criteria are unavailable for species and ALL", {
  ns <- asNamespace("CanadaForestAllometry")

  empty_mc <- tibble::tibble(
    jurisdiction = character(0),
    species = character(0),
    stumpht_m = numeric(0),
    topdbh_cm = numeric(0),
    mindbh_cm = numeric(0)
  )

  valid_p <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, p = 0.225
  )

  expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak88_engine(
        DBH = 20, height = 20, species = "PICE.MAR", subregion = "Province",
        jurisdiction = "AB", model_id = "regional_huang94"
      ),
      get_merch_criteria = function(...) empty_mc,
      get_volume_params = function(...) valid_p,
      .package = "CanadaForestAllometry"
    ),
    "returned no rows",
    fixed = FALSE
  )
})

test_that("vol_kozak88_engine handles breast height and detects invalid stump diameter", {
  ns <- asNamespace("CanadaForestAllometry")

  mc_ok <- tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10, mindbh_cm = 5)

  valid_p <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1.01,
    b1 = 1, b2 = 0, b3 = 0, b4 = 0, b5 = 0, p = 0.225
  )

  out <- testthat::with_mocked_bindings(
    ns$vol_kozak88_engine(
      DBH = 20, height = 1.3, species = "PICE.MAR", subregion = "Province",
      jurisdiction = "AB", model_id = "regional_huang94"
    ),
    get_merch_criteria = function(...) mc_ok,
    get_volume_params = function(...) valid_p,
    .package = "CanadaForestAllometry"
  )

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 1L)
  expect_true(is.finite(out$vol_total[[1]]))

  # Negative a0 keeps params finite but makes form factor invalid at stump DIB step
  p_bad_dib <- tibble::tibble(
    a0 = -1, a1 = 1, a2 = 1.01,
    b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, p = 0.225
  )

  expect_error(
    testthat::with_mocked_bindings(
      ns$vol_kozak88_engine(
        DBH = 20, height = 20, species = "PICE.MAR", subregion = "Province",
        jurisdiction = "AB", model_id = "regional_huang94"
      ),
      get_merch_criteria = function(...) mc_ok,
      get_volume_params = function(...) p_bad_dib,
      .package = "CanadaForestAllometry"
    ),
    "Failed computing DIB at stump height",
    fixed = FALSE
  )
})
test_that("Klos reproduces the published Manitoba balsam poplar volume table", {
  local_mocked_bindings(
    get_merch_criteria = function(...) {
      tibble::tibble(stumpht_m = 0.3, topdbh_cm = 7, mindbh_cm = 9.1)
    }
  )

  # Klos (2004), Appendix IV, pp. 126-127 (7 cm top diameter).
  out <- vol_klos2007(c(20, 40), c(20, 26), "POPU.BAL")
  expect_equal(round(out$vol_total, 4), c(0.2512, 0.9930))
  expect_equal(round(out$vol_merchantable, 4), c(0.2350, 0.9520))
})

test_that("Gal and Bella use the published species-specific inflection points", {
  # Gal & Bella (1994), p. 2 and Table 5: one species per p value.
  fits <- tibble::tribble(
    ~species, ~p, ~a0, ~a1, ~a2, ~b1, ~b2, ~b3, ~b4, ~b5,
    "PICE.GLA", 0.15, 1.028894, 0.942483, 0.999984, 2.162679, -0.520780, 3.553711, -1.922393, 0.154525,
    "PINU.CON", 0.17, 0.965401, 0.970357, 1.000435, 1.507149, -0.263651, 1.450598, -0.942382, 0.191585,
    "PINU.BAN", 0.19, 0.738222, 1.080307, 0.994994, 0.946525, -0.215280, 1.529815, -0.769171, 0.167008
  )
  reference <- vapply(seq_len(nrow(fits)), function(i) {
    coefs <- fits[i, ]
    area <- function(h) {
      z <- h / 20
      x <- (1 - sqrt(z)) / (1 - sqrt(coefs$p))
      exponent <- with(coefs, b1 * z^2 + b2 * log(z + 0.001) +
        b3 * sqrt(z) + b4 * exp(z) + b5 * 25 / 20)
      pi / 40000 * (with(coefs, a0 * 25^a1 * a2^25) * x^exponent)^2
    }
    top <- stats::uniroot(function(h) area(h) - pi / 40000 * 7^2, c(0.3, 20))$root
    stats::integrate(area, 0.3, top)$value
  }, numeric(1))

  out <- vol_galbella94(25, 20, fits$species)
  # The engine uses fixed-step Simpson integration rather than adaptive quadrature.
  expect_equal(out$vol_merchantable, reference, tolerance = 0.003)
})

test_that("Kozak88 warns when the merchantable-height iteration does not converge", {
  coefs <- tibble::tibble(
    a0 = 1, a1 = 1, a2 = 1, b1 = -5, b2 = 0, b3 = 0, b4 = -0.5,
    b5 = 0, p = 0.225
  )
  local_mocked_bindings(
    get_volume_params = function(...) coefs,
    get_merch_criteria = function(...) {
      tibble::tibble(stumpht_m = 0.3, topdbh_cm = 10, mindbh_cm = 5)
    }
  )

  expect_warning(
    out <- vol_huang94(20, 20, "PICE.MAR"),
    "last in-range estimate",
    class = "ctae_volume_solver_nonconvergence"
  )
  expect_true(is.finite(out$vol_total))

  # A nearly flat taper exponent can overflow the first fixed-point step.
  coefs$b1 <- 0
  coefs$b4 <- -1e-6
  expect_warning(
    out <- vol_huang94(20, 20, "PICE.MAR"),
    "0.9 times total height",
    class = "ctae_volume_solver_nonconvergence"
  )
  expect_true(is.finite(out$vol_total))
})
