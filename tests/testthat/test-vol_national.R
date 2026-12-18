testthat::test_that("vol_ung2013 dispatches to the correct model", {
  DBH <- c(20, 30)
  sp <- c("PICE.GLA", "ABIE.BAL")
  ju <- "QC"

  # height omitted -> DBH-only
  out1 <- vol_ung2013(DBH = DBH, species = sp, jurisdiction = ju)
  testthat::expect_s3_class(out1, "tbl_df")
  testthat::expect_named(out1, c("vol_total", "vol_merchantable"))
  testthat::expect_equal(nrow(out1), 2L)
  testthat::expect_true(all(out1$vol_total >= 0))
  testthat::expect_true(all(out1$vol_merchantable >= 0))
  testthat::expect_true(all(out1$vol_merchantable <= out1$vol_total))

  # height provided -> DBH+H
  out2 <- vol_ung2013(
    DBH = DBH,
    height = c(18, 24),
    species = sp,
    jurisdiction = ju
  )
  testthat::expect_s3_class(out2, "tbl_df")
  testthat::expect_named(out2, c("vol_total", "vol_merchantable"))
  testthat::expect_equal(nrow(out2), 2L)
  testthat::expect_true(all(out2$vol_total >= 0))
  testthat::expect_true(all(out2$vol_merchantable >= 0))
  testthat::expect_true(all(out2$vol_merchantable <= out2$vol_total))

  # all-NA height -> treat as missing -> DBH-only
  out3 <- vol_ung2013(
    DBH = DBH,
    height = c(NA_real_, NA_real_),
    species = sp,
    jurisdiction = ju
  )
  testthat::expect_equal(out3, out1)
})

testthat::test_that("vol_ung2013 validates inputs", {
  testthat::expect_error(
    vol_ung2013(DBH = "20", species = "PICE.GLA", jurisdiction = "ON"),
    "`DBH` must be numeric"
  )

  testthat::expect_error(
    vol_ung2013(
      DBH = 20,
      height = "18",
      species = "PICE.GLA",
      jurisdiction = "NL"
    ),
    "`height` must be numeric"
  )
})

testthat::test_that("vol_ung2013 recycles vectors consistently", {
  out <- vol_ung2013(
    DBH = c(20, 30, 40),
    height = 25,
    species = "PICE.GLA",
    jurisdiction = c("NS", "PE", "NB")
  )

  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_true(all(is.finite(out$vol_total)))
  testthat::expect_true(all(out$vol_total >= 0))
  testthat::expect_true(all(out$vol_merchantable <= out$vol_total))
})


.local_data <- function(obj_name) {
  e <- new.env(parent = emptyenv())
  utils::data(list = obj_name, package = "CanadaForestAllometry", envir = e)
  if (!exists(obj_name, envir = e, inherits = FALSE)) {
    testthat::skip(paste0(
      "Dataset `",
      obj_name,
      "` not available via utils::data()."
    ))
  }
  get(obj_name, envir = e, inherits = FALSE)
}

testthat::test_that("Ung2013 volumes are reasonable across all species (from parameter tables)", {
  params_dbh <- CanadaForestAllometry:::get_params_tbl(
    "parameters_NationalTaperModelsDBH"
  )
  params_dbhht <- CanadaForestAllometry:::get_params_tbl(
    "parameters_NationalTaperModelsDBHHT"
  )

  testthat::expect_true("Species" %in% names(params_dbh))
  testthat::expect_true("Species" %in% names(params_dbhht))

  sp_dbh <- sort(unique(params_dbh$Species))
  sp_dbhht <- sort(unique(params_dbhht$Species))

  testthat::expect_equal(length(sp_dbh), 34L)
  testthat::expect_equal(length(sp_dbhht), 34L)
  testthat::expect_equal(sp_dbh, sp_dbhht)

  sp_list <- sp_dbh
  ju <- "ON"

  # ---------- DBH-only checks ----------
  grid_dbh <- tidyr::expand_grid(
    Species = sp_list,
    DBH = c(10, 20, 40, 60)
  )

  out_dbh <- suppressWarnings(
    vol_ung2013(
      DBH = grid_dbh$DBH,
      species = grid_dbh$Species,
      jurisdiction = ju
    )
  )

  testthat::expect_equal(nrow(out_dbh), nrow(grid_dbh))

  # Invariants
  testthat::expect_true(all(out_dbh$vol_total >= 0 | is.na(out_dbh$vol_total)))
  testthat::expect_true(all(
    out_dbh$vol_merchantable >= 0 | is.na(out_dbh$vol_merchantable)
  ))
  testthat::expect_true(all(
    out_dbh$vol_merchantable <= out_dbh$vol_total | is.na(out_dbh$vol_total)
  ))

  # Plausibility guardrail (wide; catches unit/integration/join bugs)
  testthat::expect_true(all(out_dbh$vol_total <= 30 | is.na(out_dbh$vol_total)))

  # Monotonicity in DBH per species
  mono_dbh <- dplyr::bind_cols(grid_dbh, out_dbh) |>
    dplyr::arrange(.data$Species, .data$DBH) |>
    dplyr::group_by(.data$Species) |>
    dplyr::summarise(
      ok = all(diff(.data$vol_total) >= -1e-8, na.rm = TRUE),
      .groups = "drop"
    )
  testthat::expect_true(all(mono_dbh$ok))

  # ---------- DBH + height checks ----------
  grid_dbh_ht <- tidyr::expand_grid(
    Species = sp_list,
    DBH = c(10, 20, 40, 60),
    height = c(12, 18, 28)
  )

  out_dbh_ht <- suppressWarnings(
    vol_ung2013(
      DBH = grid_dbh_ht$DBH,
      height = grid_dbh_ht$height,
      species = grid_dbh_ht$Species,
      jurisdiction = ju
    )
  )

  testthat::expect_equal(nrow(out_dbh_ht), nrow(grid_dbh_ht))

  # Invariants
  testthat::expect_true(all(
    out_dbh_ht$vol_total >= 0 | is.na(out_dbh_ht$vol_total)
  ))
  testthat::expect_true(all(
    out_dbh_ht$vol_merchantable >= 0 | is.na(out_dbh_ht$vol_merchantable)
  ))
  testthat::expect_true(all(
    out_dbh_ht$vol_merchantable <= out_dbh_ht$vol_total |
      is.na(out_dbh_ht$vol_total)
  ))

  testthat::expect_true(all(
    out_dbh_ht$vol_total <= 30 | is.na(out_dbh_ht$vol_total)
  ))

  # Height effect sanity check (per species+DBH)
  mono_ht <- dplyr::bind_cols(grid_dbh_ht, out_dbh_ht) |>
    dplyr::arrange(.data$Species, .data$DBH, .data$height) |>
    dplyr::group_by(.data$Species, .data$DBH) |>
    dplyr::summarise(
      ok = all(diff(.data$vol_total) >= -1e-8, na.rm = TRUE),
      .groups = "drop"
    )
  testthat::expect_true(all(mono_ht$ok))
})

testthat::test_that("Ung uses the DBH-only variant per missing height and handles breast height", {
  out_dbh_na <- vol_ung2013(
    DBH = c(20, NA_real_),
    species = c("PICE.GLA", "PICE.GLA"),
    jurisdiction = c("ON", "ON")
  )
  testthat::expect_true(is.finite(out_dbh_na$vol_total[[1]]))
  testthat::expect_true(is.na(out_dbh_na$vol_total[[2]]))
  testthat::expect_true(is.na(out_dbh_na$vol_merchantable[[2]]))

  out_ht_na <- vol_ung2013(
    DBH = c(20, 20),
    height = c(18, NA_real_),
    species = c("PICE.GLA", "PICE.GLA"),
    jurisdiction = c("ON", "ON")
  )
  testthat::expect_true(is.finite(out_ht_na$vol_total[[1]]))
  testthat::expect_identical(out_ht_na[2, ], out_dbh_na[1, ])

  out_ht_zero <- vol_ung2013(
    DBH = 20,
    height = 1.3,
    species = "PICE.GLA",
    jurisdiction = "ON"
  )
  testthat::expect_identical(out_ht_zero$vol_total[[1]], 0)
  testthat::expect_identical(out_ht_zero$vol_merchantable[[1]], 0)
})

test_that("Ung rejects invalid dimensions in both variants", {
  expect_error(vol_ung2013(0, species = "PICE.GLA", jurisdiction = "ON"), "DBH.*> 0")
  expect_error(vol_ung2013(-5, 20, "PICE.GLA", "ON"), "DBH.*> 0")
  expect_error(vol_ung2013(20, 0, "PICE.GLA", "ON"), "height.*>= 1\\.3")
  expect_error(vol_ung2013(20, Inf, "PICE.GLA", "ON"), "height.*finite")
})

testthat::test_that("Ung segments use the upper-end cutoff and clip the stump section", {
  v0 <- CanadaForestAllometry:::.ctae_vol_from_segments(
    H = c(0.3, 0.4),
    D2C = c(0, 0),
    stump = 0.3,
    topdbh = 10,
    mindbh = 5,
    dbh_i = 20
  )
  testthat::expect_identical(as.numeric(v0[["vol_total"]]), 0)
  testthat::expect_identical(as.numeric(v0[["vol_merch"]]), 0)

  v_all <- CanadaForestAllometry:::.ctae_vol_from_segments(
    H = c(0.3, 0.4, 0.5),
    D2C = c(100, 90, 80),
    stump = 0.3,
    topdbh = 0,
    mindbh = 0,
    dbh_i = 20
  )
  testthat::expect_true(is.finite(v_all[["vol_total"]]))
  testthat::expect_equal(v_all[["vol_merch"]], v_all[["vol_total"]], tolerance = 1e-12)

  v_mindbh <- CanadaForestAllometry:::.ctae_vol_from_segments(
    H = c(0.3, 0.4, 0.5),
    D2C = c(100, 90, 80),
    stump = 0.3,
    topdbh = 10,
    mindbh = 30,
    dbh_i = 20
  )
  testthat::expect_true(is.finite(v_mindbh[["vol_total"]]))
  testthat::expect_identical(as.numeric(v_mindbh[["vol_merch"]]), 0)

  v_cutoff <- CanadaForestAllometry:::.ctae_vol_from_segments(
    H = c(0, 0.3, 0.4, 0.5, 0.57),
    D2C = c(144, 144, 100, 64, 0),
    stump = 0.35, topdbh = 10, mindbh = 20, dbh_i = 20
  )
  expect_equal(v_cutoff[["vol_merch"]], pi / 80000 * (122 + 100) * 0.05)
})

test_that("Ung basswood coefficients are reachable through both volume interfaces", {
  for (height in c(NA_real_, 20)) {
    direct <- vol_ung2013(30, height, "TILI.AME", "QC")
    expect_gt(direct$vol_total, 0)
    model <- if (is.na(height)) "national_ung_dbh" else "national_ung_dbh_ht"
    dispatched <- vol(30, height, "TILI.AME", "QC", pick_best = FALSE)[[1]]
    expect_equal(dispatched$vol_total[dispatched$model_id == model], direct$vol_total)
  }
})

test_that("national volume retains row alignment when a variety shares its parent's coefficients", {
  out <- vol_ung2013(30, 20, c("PICE.GLA", "PICE.GLA.ZZZ"), "QC")
  expect_gt(out$vol_total[[2]], 0)
  expect_equal(out$vol_total[[2]], out$vol_total[[1]])
  dispatched <- vol(30, 20, "PICE.GLA.ZZZ", "QC", pick_best = FALSE)[[1]]
  expect_equal(dispatched$vol_total[dispatched$model_id == "national_ung_dbh_ht"],
               out$vol_total[[2]])
})

test_that("Honer and Sharma retain row alignment with fallback coefficients", {
  for (predict in list(vol_honer83, vol_sharma2021)) {
    out <- predict(c(30, 30), c(20, 20), c("PICE.GLA", "PICE.GLA.ZZZ"))
    expect_gt(out$vol_total[[2]], 0)
    expect_equal(out[2, ], out[1, ])
  }
})

test_that("Ung total volume is independent of provincial utilization standards", {
  for (ht in c(NA_real_, 20.07)) {
    out <- vol_ung2013(25, ht, "PICE.MAR", c("ON", "QC"))
    expect_identical(out$vol_total[1], out$vol_total[2])
    expect_gt(out$vol_merchantable[2], out$vol_merchantable[1])
  }
})

test_that("Ung includes the cylindrical base and fractional tip in total volume", {
  ht <- 20.07
  p <- get_volume_params("national_ung_dbh_ht", "PICE.MAR")
  heights <- c(seq(0.3, 20, by = 0.1), ht)
  # Ung et al. (2013), eq. 4b and the bias adjustment for known height.
  z <- heights / 1.3
  area <- pi / 40000 * 25^2 * (ht - heights) / (ht - 1.3) *
    z^(2 - p$b2) * (1 + (p$Di2^2 + p$Dij2^2 + p$Dijk^2) / 2 * log(z)^2)
  total <- 0.3 * area[1] + sum(diff(heights) * (head(area, -1) + tail(area, -1)) / 2)
  expect_equal(vol_ung2013(25, ht, "PICE.MAR", "ON")$vol_total, total)
})
test_that("Ung taper rejects overflowing diameters and integrated volumes", {
  expect_error(vol_ung2013(1e155, 20, "PICE.MAR", "AB"), "non-finite stem diameter")
  expect_error(vol_ung2013(1e153, 1000, "PICE.MAR", "AB"), "non-finite total volume")
})

test_that("Ung DBH-only taper rejects an overflowing fitted tree height", {
  coefs <- get_volume_params("national_ung_dbh", species = "PICE.MAR")
  coefs$b0 <- .Machine$double.xmax
  local_mocked_bindings(get_volume_params = function(...) coefs)
  expect_error(vol_ung2013(20, species = "PICE.MAR", jurisdiction = "AB"),
               "non-finite tree height")
})
