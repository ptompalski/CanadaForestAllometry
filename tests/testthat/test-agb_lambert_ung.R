# tests/testthat/test-agb_lambert_ung.R

lu_ns <- function() {
  asNamespace("CanadaForestAllometry")
}

lu_params <- function() {
  lu_ns()$.get_internal_data("parameters_LambertUng") |>
    tibble::as_tibble()
}

lu_coefs <- function(species, model) {
  p <- lu_params() |>
    dplyr::filter(.data$species == .env$species, .data$model == .env$model)

  testthat::skip_if(
    nrow(p) == 0,
    paste0("No Lambert/Ung coefficients found for ", species, " ", model)
  )

  stats::setNames(as.numeric(p$estimate), p$parameter)
}


test_that("agb_lambert_ung returns expected columns and row counts", {
  ns <- lu_ns()

  x <- ns$agb_lambert_ung(DBH = 20, species = "PICE.MAR", variant = "dbh")

  expect_s3_class(x, "tbl_df")
  expect_equal(nrow(x), 1L)
  expect_named(
    x,
    c("Bwood", "Bbark", "Bstem", "Bfoliage", "Bbranches", "Bcrown", "Btotal")
  )
})


test_that("keep_model_id adds model_id as last column and does not include species", {
  ns <- lu_ns()

  x <- ns$agb_lambert_ung(DBH = 20, species = "PICE.MAR", keep_model_id = TRUE)

  expect_s3_class(x, "tbl_df")
  expect_equal(nrow(x), 1L)
  expect_true("model_id" %in% names(x))
  expect_identical(names(x)[ncol(x)], "model_id")
  expect_false("species" %in% names(x))
})

test_that("agb_lambert_ung coerces non-character species input", {
  ns <- lu_ns()

  x <- ns$agb_lambert_ung(
    DBH = c(15, 20),
    height = c(12, 16),
    species = factor(c("PICE.MAR", "PICE.MAR")),
    variant = "dbh_height"
  )

  expect_s3_class(x, "tbl_df")
  expect_equal(nrow(x), 2L)
  expect_true(all(c("Bwood", "Bbark", "Btotal") %in% names(x)))
})


test_that("variant='auto' chooses DBH vs DBHHT per row based on height availability", {
  ns <- lu_ns()

  DBH <- c(22, 30, 18, 35)
  height <- c(18, 24, NA_real_, 27)

  out <- ns$agb_lambert_ung(
    DBH = DBH,
    height = height,
    species = rep("PICE.MAR", 4),
    keep_model_id = TRUE,
    variant = "auto"
  )

  expect_equal(out$model_id, c("DBHHT", "DBHHT", "DBH", "DBHHT"))
  expect_identical(names(out)[ncol(out)], "model_id")
})


test_that("output row order matches input order (no reordering across groups)", {
  ns <- lu_ns()

  trees <- tibble::tibble(
    DBH = c(10, 25, 12, 30, 18, 35),
    height = c(NA_real_, 18, 22, NA_real_, 15, 27),
    species = c("PICE.GLA", "PICE.GLA", "PINU.BAN", "PINU.BAN", "ABIE.BAL", "PICE.MAR")
  )

  out <- ns$agb_lambert_ung(
    DBH = trees$DBH,
    height = trees$height,
    species = trees$species,
    keep_model_id = TRUE,
    variant = "auto"
  )

  expect_equal(out$model_id, ifelse(is.na(trees$height), "DBH", "DBHHT"))
  expect_identical(names(out)[ncol(out)], "model_id")
})


test_that("can be attached via mutate() without rowwise/list-column explosion", {
  trees <- tibble::tibble(
    tree_id = 1:4,
    DBH = c(22, 30, 18, 35),
    height = c(18, 24, NA_real_, 27),
    species = c("PICE.GLA", "PICE.GLA", "ABIE.BAL", "PINU.BAN")
  )

  out <- trees |>
    dplyr::mutate(
      agb_lambert_ung(DBH, height, species, keep_model_id = TRUE)
    )

  expect_equal(nrow(out), nrow(trees))
  expect_true(all(c("Bwood", "Bbark", "Btotal", "model_id") %in% names(out)))
  expect_equal(out$model_id, ifelse(is.na(trees$height), "DBH", "DBHHT"))
})


test_that("agb_lambert_ung matches manual DBH-only calculations (real coefficients)", {
  ns <- lu_ns()

  DBH <- c(10, 20, 30)
  spp <- "PICE.MAR"
  coefs <- lu_coefs(species = spp, model = "DBH")

  Ywood <- coefs["bwood1"] * DBH^(coefs["bwood2"])
  Ybark <- coefs["bbark1"] * DBH^(coefs["bbark2"])
  Yfoliage <- coefs["bfoliage1"] * DBH^(coefs["bfoliage2"])
  Ybranches <- coefs["bbranches1"] * DBH^(coefs["bbranches2"])

  expected <- tibble::tibble(
    Bwood = as.numeric(Ywood),
    Bbark = as.numeric(Ybark),
    Bstem = as.numeric(Ywood + Ybark),
    Bfoliage = as.numeric(Yfoliage),
    Bbranches = as.numeric(Ybranches),
    Bcrown = as.numeric(Yfoliage + Ybranches),
    Btotal = as.numeric(Ywood + Ybark + Yfoliage + Ybranches)
  )

  got <- ns$agb_lambert_ung(
    DBH = DBH,
    height = NA_real_,
    species = spp,
    variant = "dbh"
  )

  expect_equal(got, expected, tolerance = 1e-10)
})


test_that("agb_lambert_ung matches manual DBH+height calculations (real coefficients)", {
  ns <- lu_ns()

  DBH <- c(10, 20, 30)
  H <- c(12, 18, 25)
  spp <- "PICE.MAR"
  coefs <- lu_coefs(species = spp, model = "DBHHT")

  Ywood <- coefs["bwood1"] * DBH^(coefs["bwood2"]) * H^(coefs["bwood3"])
  Ybark <- coefs["bbark1"] * DBH^(coefs["bbark2"]) * H^(coefs["bbark3"])
  Yfoliage <- coefs["bfoliage1"] * DBH^(coefs["bfoliage2"]) * H^(coefs["bfoliage3"])
  Ybranches <- coefs["bbranches1"] * DBH^(coefs["bbranches2"]) * H^(coefs["bbranches3"])

  expected <- tibble::tibble(
    Bwood = as.numeric(Ywood),
    Bbark = as.numeric(Ybark),
    Bstem = as.numeric(Ywood + Ybark),
    Bfoliage = as.numeric(Yfoliage),
    Bbranches = as.numeric(Ybranches),
    Bcrown = as.numeric(Yfoliage + Ybranches),
    Btotal = as.numeric(Ywood + Ybark + Yfoliage + Ybranches)
  )

  got <- ns$agb_lambert_ung(
    DBH = DBH,
    height = H,
    species = spp,
    variant = "dbh_height"
  )

  expect_equal(got, expected, tolerance = 1e-10)
})


test_that("Lambert–Ung requires positive DBH and positive or missing height", {
  expect_error(agb_lambert_ung("x", 10), "DBH.*numeric")
  expect_error(agb_lambert_ung(c(10, NA_real_), 10), "DBH.*NA")
  expect_error(agb_lambert_ung(c(10, 0), 10), "DBH.*> 0")
  expect_error(agb_lambert_ung(10, "nope"), "height.*numeric")
  expect_error(agb_lambert_ung(10, c(10, -1)), "height.*> 0")
  expect_error(agb_lambert_ung(10, c(10, Inf)), "height.*finite")
})


test_that(".lu_standardize_species maps NA to UNKN.SPP", {
  ns <- lu_ns()

  out <- ns$.lu_standardize_species(c(NA_character_, "PICE.MAR"))
  expect_identical(unname(out), c("UNKN.SPP", "PICE.MAR"))
})

test_that(".lu_standardize_species coerces non-character input before mapping", {
  ns <- lu_ns()

  out <- ns$.lu_standardize_species(factor(c(NA, "PICE.MAR")))
  expect_identical(unname(out), c("UNKN.SPP", "PICE.MAR"))
})


test_that(".lu_get_coefs_cached errors on unknown model_id and unknown species", {
  ns <- lu_ns()

  expect_error(
    ns$.lu_get_coefs_cached(model_id = "NOPE", species = "PICE.MAR"),
    "No coefficients found for model_id"
  )

  expect_error(
    ns$.lu_get_coefs_cached(model_id = "DBH", species = "ZZZZ.ZZZ"),
    "Unknown species"
  )

  co <- ns$.lu_get_coefs_cached(model_id = "DBH", species = "PICE.MAR")
  expect_true(is.numeric(co))
  expect_true(all(c("bwood1", "bwood2") %in% names(co)))
})


test_that("agb_lambert_ung errors on length mismatch across DBH/height/species", {
  ns <- lu_ns()

  expect_error(
    ns$agb_lambert_ung(DBH = 1:2, height = 1:3, species = "PICE.MAR"),
    "Incompatible input lengths"
  )
})

test_that("agb_lambert_ung checks species length against recycled common length", {
  ns <- lu_ns()

  expect_error(
    ns$agb_lambert_ung(DBH = c(10, 20), height = c(15, 16), species = c("PICE.MAR", "ABIE.BAL", "PINU.BAN")),
    "Incompatible input lengths"
  )
})


test_that("agb_lambert_ung: variant dbh_height requires valid height", {
  ns <- lu_ns()

  expect_error(
    ns$agb_lambert_ung(
      DBH = c(10, 20),
      height = c(15, NA_real_),
      species = "PICE.MAR",
      variant = "dbh_height"
    ),
    "height.*must be provided"
  )
})

test_that("Lambert–Ung rejects nonfinite DBH and matrices and accepts an unspecified height", {
  expect_error(agb_lambert_ung(Inf, species = "PICE.MAR"), "DBH.*finite")
  expect_error(agb_lambert_ung(matrix(20), species = "PICE.MAR"), "DBH.*vector")
  expect_error(agb_lambert_ung(20, matrix(15), "PICE.MAR"), "height.*vector")
  expect_identical(
    agb_lambert_ung(20, height = NA, species = "PICE.MAR"),
    agb_lambert_ung(20, species = "PICE.MAR", variant = "dbh")
  )
})

test_that("Lambert–Ung preserves its schema for compatible empty inputs", {
  one <- agb_lambert_ung(20, species = "PICE.MAR", keep_model_id = TRUE)
  expect_identical(agb_lambert_ung(numeric(), species = "PICE.MAR", keep_model_id = TRUE), one[0, ])
  expect_identical(agb_lambert_ung(numeric(), numeric(), character()), one[0, 1:7])
  expect_error(agb_lambert_ung(numeric(), species = c("PICE.MAR", "PICE.GLA")), "Incompatible input lengths")
})

test_that("Lambert–Ung distinguishes its hardwood and softwood pooled fits", {
  out <- agb_lambert_ung(20, species = c("UNKN.HWD", "UNKN.SWD"))
  expect_equal(out$Bwood, c(0.0864 * 20^2.3715, 0.0564 * 20^2.4347))
})

test_that("Lambert–Ung rejects a matrix of species codes rather than flattening it", {
  expect_error(agb_lambert_ung(20, species = matrix("PICE.MAR")), "species.*vector")
})
