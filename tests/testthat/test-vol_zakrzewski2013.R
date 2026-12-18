# tests/testthat/test-vol_zakrzewski2013.R

test_that("vol_zakrzewski2013() validates input lengths", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x
  )

  testthat::expect_error(
    vol_zakrzewski2013(DBH = c(10, 20), height = c(20, 22, 24), species = "PICE.MAR"),
    "Incompatible input lengths"
  )
})

test_that("vol_zakrzewski2013() fails fast on non-finite DBH", {
  testthat::expect_error(
    vol_zakrzewski2013(
      DBH = c(20, Inf),
      height = c(22, 22),
      species = c("PICE.MAR", "PICE.MAR")
    ),
    "DBH.*finite"
  )
})

test_that("vol_zakrzewski2013() returns zeros when DBH < mindbh", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      dplyr::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 999, # irrelevant (dbh<mindbh path)
        mindbh_cm = 30
      )
    },
    get_volume_params = function(model_id, species) {
      dplyr::tibble(
        model_id = model_id,
        Species = species,
        delta = 0.95,
        nu = 0.10,
        rho = 1.20,
        beta = 0.02,
        gamma = 0.03,
        chi = 0,
        s_form = "log"
      )
    }
  )

  out <- vol_zakrzewski2013(
    DBH = c(10, 29.9),
    height = c(20, 25),
    species = c("PICE.MAR", "PICE.MAR")
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, c("vol_total", "vol_merchantable"))
  # testthat::expect_equal(out$vol_total, c(0, 0))
  testthat::expect_equal(out$vol_merchantable, c(0, 0))
})

test_that("vol_zakrzewski2013() errors when merch criteria missing for a species", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      if (identical(species, "MISSING.SPP")) {
        dplyr::tibble(
          jurisdiction = character(),
          species = character(),
          stumpht_m = numeric(),
          topdbh_cm = numeric(),
          mindbh_cm = numeric()
        )
      } else {
        dplyr::tibble(
          jurisdiction = jurisdiction,
          species = species,
          stumpht_m = 0.3,
          topdbh_cm = 999,
          mindbh_cm = 10
        )
      }
    },
    get_volume_params = function(model_id, species) {
      dplyr::tibble(
        model_id = model_id,
        Species = species,
        delta = 0.95,
        nu = 0.10,
        rho = 1.20,
        beta = 0.02,
        gamma = 0.03,
        chi = 0,
        s_form = "log"
      )
    }
  )

  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "MISSING.SPP"),
    "No merchantability criteria found"
  )
})

test_that("vol_zakrzewski2013() errors when Zakrzewski parameters missing for a species", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      dplyr::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 999,
        mindbh_cm = 10
      )
    },
    get_volume_params = function(model_id, species) {
      if (identical(species, "NOPARAM.SPP")) {
        dplyr::tibble(
          model_id = character(),
          Species = character(),
          delta = numeric(),
          nu = numeric(),
          rho = numeric(),
          beta = numeric(),
          gamma = numeric(),
          chi = numeric(),
          s_form = character()
        )
      } else {
        dplyr::tibble(
          model_id = model_id,
          Species = species,
          delta = 0.95,
          nu = 0.10,
          rho = 1.20,
          beta = 0.02,
          gamma = 0.03,
          chi = 0,
          s_form = "log"
        )
      }
    }
  )

  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "NOPARAM.SPP"),
    "No Zakrzewski2013 parameters found"
  )
})

test_that("vol_zakrzewski2013() errors when gamma is zero", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      dplyr::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 999,
        mindbh_cm = 10
      )
    },
    get_volume_params = function(model_id, species) {
      dplyr::tibble(
        model_id = model_id,
        Species = species,
        delta = 0.95,
        nu = 0.10,
        rho = 1.20,
        beta = 0.02,
        gamma = 0,
        chi = 0,
        s_form = "log"
      )
    }
  )

  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "PICE.MAR"),
    "gamma must be non-zero"
  )
})

test_that("vol_zakrzewski2013() is vectorized and returns finite volumes for typical inputs", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      dplyr::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 999, # avoid merch-height solver
        mindbh_cm = 10
      )
    },
    get_volume_params = function(model_id, species) {
      dplyr::tibble(
        model_id = model_id,
        Species = species,
        delta = 0.95,
        nu = 0.10,
        rho = 1.20,
        beta = 0.02,
        gamma = 0.03,
        chi = 0,
        s_form = "log"
      )
    }
  )

  out <- vol_zakrzewski2013(
    DBH = c(20, 30, 40),
    height = c(18, 22, 28),
    species = c("PICE.MAR", "PINU.STR", "THUJ.OCC")
  )

  testthat::expect_equal(nrow(out), 3)
  testthat::expect_true(all(is.finite(out$vol_total)))
  testthat::expect_true(all(out$vol_total >= 0))
  testthat::expect_true(all(is.finite(out$vol_merchantable)))
  testthat::expect_true(all(out$vol_merchantable >= 0))
  testthat::expect_true(all(out$vol_merchantable <= out$vol_total + 1e-12))
})

test_that("vol_zakrzewski2013() respects standardized species codes (one call, cached lookups)", {
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L

  testthat::local_mocked_bindings(
    standardize_species_code = function(x) rep("PICE.MAR", length(x)),
    get_merch_criteria = function(jurisdiction, species) {
      calls$n <- calls$n + 1L
      dplyr::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 999, # avoid merch-height solver
        mindbh_cm = 10
      )
    },
    get_volume_params = function(model_id, species) {
      dplyr::tibble(
        model_id = model_id,
        Species = species,
        delta = 0.95,
        nu = 0.10,
        rho = 1.20,
        beta = 0.02,
        gamma = 0.03,
        chi = 0,
        s_form = "log"
      )
    }
  )

  out <- vol_zakrzewski2013(
    DBH = c(20, 25, 30),
    height = c(20, 22, 24),
    species = c("PICEGLA", "PICE.MAR", "PICEGLA")
  )

  testthat::expect_equal(nrow(out), 3)
  testthat::expect_equal(calls$n, 1L)
})
testthat::test_that("zakrzewski2013 returns positive total volume below mindbh", {
  # pick an ON conifer (mindbh ~ 9.1 cm) and a small tree
  out <- vol_zakrzewski2013(DBH = 6, height = 8, species = "PICE.MAR")

  testthat::expect_gt(out$vol_total, 0)
  testthat::expect_equal(out$vol_merchantable, 0)
})

testthat::test_that("vol_zakrzewski2013() errors when merch criteria table is missing required columns", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      tibble::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 12
        # mindbh_cm missing
      )
    },
    get_volume_params = function(model_id, species) {
      tibble::tibble(
        model_id = model_id,
        Species = species,
        delta = 0.95,
        nu = 0.10,
        rho = 1.20,
        beta = 0.02,
        gamma = 0.03,
        chi = 0,
        s_form = "log"
      )
    }
  )

  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "PICE.MAR"),
    "get_merch_criteria\\(\\) missing columns",
    fixed = FALSE
  )
})

testthat::test_that("vol_zakrzewski2013() errors when parameter table is missing required columns", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      tibble::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 12,
        mindbh_cm = 9.1
      )
    },
    get_volume_params = function(model_id, species) {
      tibble::tibble(
        model_id = model_id,
        Species = species,
        delta = 0.95,
        nu = 0.10,
        rho = 1.20,
        beta = 0.02,
        gamma = 0.03,
        s_form = "log"
        # chi missing
      )
    }
  )

  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "PICE.MAR"),
    "missing columns for Zakrzewski2013",
    fixed = FALSE
  )
})

testthat::test_that("vol_zakrzewski2013() errors on invalid merch criteria values", {
  base_params <- function(model_id, species) {
    tibble::tibble(
      model_id = model_id,
      Species = species,
      delta = 0.95,
      nu = 0.10,
      rho = 1.20,
      beta = 0.02,
      gamma = 0.03,
      chi = 0,
      s_form = "log"
    )
  }

  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_volume_params = base_params
  )

  testthat::local_mocked_bindings(
    get_merch_criteria = function(jurisdiction, species) {
      tibble::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = -0.1,
        topdbh_cm = 12,
        mindbh_cm = 9.1
      )
    }
  )
  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "PICE.MAR"),
    "Invalid stumpht_m",
    fixed = FALSE
  )

  testthat::local_mocked_bindings(
    get_merch_criteria = function(jurisdiction, species) {
      tibble::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 0,
        mindbh_cm = 9.1
      )
    }
  )
  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "PICE.MAR"),
    "Invalid topdbh_cm",
    fixed = FALSE
  )

  testthat::local_mocked_bindings(
    get_merch_criteria = function(jurisdiction, species) {
      tibble::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 12,
        mindbh_cm = -1
      )
    }
  )
  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "PICE.MAR"),
    "Invalid mindbh_cm",
    fixed = FALSE
  )
})

testthat::test_that("vol_zakrzewski2013() errors on non-finite model parameters", {
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      tibble::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 12,
        mindbh_cm = 9.1
      )
    }
  )

  mk <- function(delta = 0.95, nu = 0.10, rho = 1.20, beta = 0.02, gamma = 0.03, chi = 0) {
    function(model_id, species) {
      tibble::tibble(
        model_id = model_id,
        Species = species,
        delta = delta,
        nu = nu,
        rho = rho,
        beta = beta,
        gamma = gamma,
        chi = chi,
        s_form = "log"
      )
    }
  }

  testthat::local_mocked_bindings(get_volume_params = mk(delta = NA_real_))
  testthat::expect_error(vol_zakrzewski2013(20, 22, "PICE.MAR"), "Parameter 'delta' is not finite")

  testthat::local_mocked_bindings(get_volume_params = mk(nu = NA_real_))
  testthat::expect_error(vol_zakrzewski2013(20, 22, "PICE.MAR"), "Parameter 'nu' is not finite")

  testthat::local_mocked_bindings(get_volume_params = mk(rho = NA_real_))
  testthat::expect_error(vol_zakrzewski2013(20, 22, "PICE.MAR"), "Parameter 'rho' is not finite")

  testthat::local_mocked_bindings(get_volume_params = mk(beta = NA_real_))
  testthat::expect_error(vol_zakrzewski2013(20, 22, "PICE.MAR"), "Parameter 'beta' is not finite")

  testthat::local_mocked_bindings(get_volume_params = mk(gamma = NA_real_))
  testthat::expect_error(vol_zakrzewski2013(20, 22, "PICE.MAR"), "Parameter 'gamma' is not finite")

  testthat::local_mocked_bindings(get_volume_params = mk(chi = NA_real_))
  testthat::expect_error(vol_zakrzewski2013(20, 22, "PICE.MAR"), "Parameter 'chi' is not finite")
})

testthat::test_that("vol_zakrzewski2013() rejects height at or below 1.37 m", {
  for (ht in c(1, 1.3, 1.37)) {
    expect_error(vol_zakrzewski2013(20, ht, "PICE.MAR"), "height.*> 1\\.37")
  }
})

testthat::test_that("vol_zakrzewski2013() catches an invalid bark fraction", {
  # Force bark fraction <= 0 in conifer path: barkf = delta + nu*(BH/H)
  testthat::local_mocked_bindings(
    standardize_species_code = function(x) x,
    get_merch_criteria = function(jurisdiction, species) {
      tibble::tibble(
        jurisdiction = jurisdiction,
        species = species,
        stumpht_m = 0.3,
        topdbh_cm = 12,
        mindbh_cm = 9.1
      )
    },
    get_volume_params = function(model_id, species) {
      tibble::tibble(
        model_id = model_id,
        Species = species,
        delta = -10,
        nu = 0,
        rho = 1.20,
        beta = 0.02,
        gamma = 0.03,
        chi = 0,
        s_form = "log"
      )
    }
  )

  testthat::expect_error(
    vol_zakrzewski2013(DBH = 20, height = 22, species = "PICE.MAR"),
    "Computed bark fraction is invalid",
    fixed = FALSE
  )
})
test_that("Zakrzewski uses the fitted species equation for a variety fallback", {
  expect_equal(
    vol_zakrzewski2013(30, 20, "PICE.MAR.ZZZ"),
    vol_zakrzewski2013(30, 20, "PICE.MAR")
  )
})

test_that("Zakrzewski uses Table 2 fits and their 1.37 m reference height", {
  # Report 176, eqs. (1)-(3): numerically integrate normalized stem area.
  total <- function(beta, gamma, bark, s, ht = 20) {
    shape <- function(z) (z^2 + beta * z^3 + gamma * z^4) / (z - s)
    area <- function(h) pi / 40000 * (25 * bark)^2 *
      shape(1 - h / ht) / shape(1 - 1.37 / ht)
    stats::integrate(area, 0, ht)$value
  }
  hardwood_bark <- function(chi) 1 - exp(1 - (20 / 1.37)^chi)
  expected <- c(
    total(-1.5740, 0.7315, hardwood_bark(0.5193), 2),
    total(-1.7750, 0.8974, hardwood_bark(0.5038), 2),
    total(-1.5558, 0.7264, hardwood_bark(0.5547), 2),
    total(-1.8347, 0.9598, 1.04 - 1.06 * 1.37 / 20, 2 + 0.96 * log(20 / 25)),
    total(-1.4544, 0.6622, 1.08 - 0.85 * 1.37 / 14, 1 + (14 / 25)^1.74, ht = 14)
  )

  out <- vol_zakrzewski2013(
    rep(25, 5), c(20, 20, 20, 20, 14),
    c("POPU.GRA", "POPU.BAL", "POPU.TRE", "LARI.LAR", "TSUG.CAN")
  )
  expect_equal(out$vol_total, expected, tolerance = 3e-6)
})
test_that("Ontario volumes agree with numerical integration of published Table 2 fits", {
  d <- 25
  h <- 14
  bh <- 1.37
  # White spruce (power shape) and pooled poplar (constant shape).
  s <- c(1 + (h / d)^1.74, 2)
  bark <- c(1.08 - 0.85 * bh / h, 1 - exp(1 - (h / bh)^0.5038))
  beta <- c(-1.4544, -1.7750)
  gamma <- c(0.6622, 0.8974)
  top <- c(9.1, 13.1)
  out <- vol_zakrzewski2013(d, h, c("PICE.GLA", "POPU.BAL"))
  for (i in seq_along(s)) {
    profile <- function(y) {
      z <- 1 - y / h
      (z^2 + beta[i] * z^3 + gamma[i] * z^4) / (z - s[i])
    }
    diameter2 <- function(y) (d * bark[i])^2 * profile(y) / profile(bh)
    area <- function(y) 0.00007854 * diameter2(y)
    upper <- stats::uniroot(function(y) diameter2(y) - top[i]^2, c(bh, h), tol = 1e-10)$root
    expect_equal(out$vol_total[i], stats::integrate(area, 0, h)$value, tolerance = 1e-8)
    expect_equal(out$vol_merchantable[i], stats::integrate(area, 0.3, upper)$value, tolerance = 1e-4)
  }
})
