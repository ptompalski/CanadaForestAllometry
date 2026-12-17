# tests/testthat/test-vol_nigh2016.R

testthat::test_that("vol_nigh2016: returns tibble and matches Nigh2016 formula", {
  # get parameters via API (works for internal tables)
  reg <- CanadaForestAllometry::get_volume_params(
    model_id = "regional_nigh2016",
    species = "PICE.SPP", # genus-group guaranteed to exist if the model supports PICE
    subregion = NULL,
    strict = FALSE
  )

  if (nrow(reg) == 0) {
    testthat::skip("No Nigh2016 parameters available (regional_nigh2016).")
  }

  params <- dplyr::as_tibble(reg)

  testthat::expect_true(all(
    c("Species", "Subregion", "volume_type", "b0", "b1", "b2") %in%
      names(params)
  ))

  keys <- params |>
    dplyr::group_by(.data$Species, .data$Subregion) |>
    dplyr::summarise(
      has_total = any(.data$volume_type == "total"),
      has_merch = any(.data$volume_type %in% c("merch", "merchantable")),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$has_total, .data$has_merch) |>
    dplyr::arrange(.data$Species, .data$Subregion)

  testthat::expect_true(nrow(keys) > 0)

  sp <- keys$Species[[1]]
  subr <- keys$Subregion[[1]]

  # pull exact rows using API so we’re consistent with model selection
  p_tot <- CanadaForestAllometry::get_volume_params(
    "regional_nigh2016",
    species = sp,
    subregion = subr,
    strict = FALSE
  ) |>
    dplyr::filter(.data$volume_type == "total") |>
    dplyr::slice(1)

  p_mer <- CanadaForestAllometry::get_volume_params(
    "regional_nigh2016",
    species = sp,
    subregion = subr,
    strict = FALSE
  ) |>
    dplyr::filter(.data$volume_type %in% c("merch", "merchantable")) |>
    dplyr::slice(1)

  DBH <- 30
  ht <- 20

  out <- CanadaForestAllometry::vol_nigh2016(
    DBH = DBH,
    height = ht,
    species = sp,
    bec_zone = subr
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(out, c("vol_total", "vol_merchantable"))
  testthat::expect_equal(nrow(out), 1L)

  exp_fun <- function(b0, b1, b2) exp(b0) * (DBH^b1) * (ht^b2)
  vt_exp <- exp_fun(p_tot$b0[[1]], p_tot$b1[[1]], p_tot$b2[[1]])
  vm_exp <- exp_fun(p_mer$b0[[1]], p_mer$b1[[1]], p_mer$b2[[1]])

  testthat::expect_equal(out$vol_total[[1]], vt_exp, tolerance = 1e-8)
  testthat::expect_equal(out$vol_merchantable[[1]], vm_exp, tolerance = 1e-8)
})

testthat::test_that("vol_nigh2016: vectorization and subregion recycling", {
  params <- CanadaForestAllometry::get_volume_params(
    model_id = "regional_nigh2016",
    species = "PICE.SPP",
    subregion = NULL,
    strict = FALSE
  )
  if (nrow(params) == 0) {
    testthat::skip("No Nigh2016 parameters available.")
  }

  keys <- params |>
    dplyr::group_by(.data$Species, .data$Subregion) |>
    dplyr::summarise(
      has_total = any(.data$volume_type == "total"),
      has_merch = any(.data$volume_type %in% c("merch", "merchantable")),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$has_total, .data$has_merch) |>
    dplyr::arrange(.data$Species, .data$Subregion)

  sp <- keys$Species[[1]]
  subr <- keys$Subregion[[1]]

  out <- CanadaForestAllometry::vol_nigh2016(
    DBH = c(15, 25, 35),
    height = c(12, 18, 24),
    species = rep(sp, 3),
    bec_zone = subr
  )

  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_true(all(is.finite(out$vol_total)))
  testthat::expect_true(all(is.finite(out$vol_merchantable)))
  testthat::expect_true(all(out$vol_merchantable <= out$vol_total))
})

testthat::test_that("vol_nigh2016: input validation errors", {
  testthat::expect_error(
    CanadaForestAllometry::vol_nigh2016(
      DBH = 20,
      height = 20,
      species = "PICE.GLA"
    ),
    "bec_zone is required",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::vol_nigh2016(
      DBH = c(20, 30),
      height = c(20, 22),
      species = c("PICE.GLA", "ABIE.BAL"),
      bec_zone = c("Coast", "Interior", "CWH")
    ),
    "Incompatible input lengths",
    ignore.case = TRUE
  )
})

testthat::test_that("vol_nigh2016: rejects invalid geometry values", {
  params <- CanadaForestAllometry::get_volume_params(
    model_id = "regional_nigh2016",
    species = "PICE.SPP",
    subregion = NULL,
    strict = FALSE
  )
  if (nrow(params) == 0) {
    testthat::skip("No Nigh2016 parameters available.")
  }

  keys <- params |>
    dplyr::group_by(.data$Species, .data$Subregion) |>
    dplyr::summarise(
      has_total = any(.data$volume_type == "total"),
      has_merch = any(.data$volume_type %in% c("merch", "merchantable")),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$has_total, .data$has_merch) |>
    dplyr::arrange(.data$Species, .data$Subregion)

  sp <- keys$Species[[1]]
  subr <- keys$Subregion[[1]]

  testthat::expect_error(
    CanadaForestAllometry::vol_nigh2016(
      DBH = 0,
      height = 20,
      species = sp,
      bec_zone = subr
    ),
    "DBH.*> 0",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::vol_nigh2016(
      DBH = 20,
      height = 0,
      species = sp,
      bec_zone = subr
    ),
    "height.*>= 1\\.3",
    ignore.case = TRUE
  )

  testthat::expect_error(
    CanadaForestAllometry::vol_nigh2016(
      DBH = 20,
      height = 1.2,
      species = sp,
      bec_zone = subr
    ),
    "height.*>= 1\\.3",
    ignore.case = TRUE
  )
})

testthat::test_that("vol_nigh2016: unknown subregion produces informative error", {
  params <- CanadaForestAllometry::get_volume_params(
    model_id = "regional_nigh2016",
    species = "PICE.SPP",
    subregion = NULL,
    strict = FALSE
  )
  if (nrow(params) == 0) {
    testthat::skip("No Nigh2016 parameters available.")
  }

  sp <- params$Species[[1]]

  testthat::expect_error(
    CanadaForestAllometry::vol_nigh2016(
      DBH = 20,
      height = 18,
      species = sp,
      bec_zone = "NOT_A_REAL_SUBREGION"
    ),
    "No parameters returned|No Nigh2016 parameters found",
    ignore.case = TRUE
  )
})

testthat::test_that("vol_nigh2016: works across all species/subregion pairs", {
  params <- CanadaForestAllometry::get_volume_params(
    model_id = "regional_nigh2016",
    species = "PICE.SPP",
    subregion = NULL,
    strict = FALSE
  )
  if (nrow(params) == 0) {
    testthat::skip("No Nigh2016 parameters available.")
  }

  keys <- params |>
    dplyr::group_by(.data$Species, .data$Subregion) |>
    dplyr::summarise(
      has_total = any(.data$volume_type == "total"),
      has_merch = any(.data$volume_type %in% c("merch", "merchantable")),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$has_total, .data$has_merch)

  testthat::expect_true(nrow(keys) > 0)

  DBH <- 30
  ht <- 20

  out <- CanadaForestAllometry::vol_nigh2016(
    DBH = rep(DBH, nrow(keys)),
    height = rep(ht, nrow(keys)),
    species = keys$Species,
    bec_zone = keys$Subregion
  )

  testthat::expect_equal(nrow(out), nrow(keys))
  testthat::expect_true(all(is.finite(out$vol_total)))
  testthat::expect_true(all(is.finite(out$vol_merchantable)))
  testthat::expect_true(all(out$vol_total >= 0))
  testthat::expect_true(all(out$vol_merchantable >= 0))
  testthat::expect_true(all(out$vol_merchantable <= out$vol_total))
})

testthat::test_that("get_volume_params supports genus-group fallback for Nigh (PICE.GLA -> PICE.SPP)", {
  p <- CanadaForestAllometry::get_volume_params(
    "regional_nigh2016",
    species = "PICE.GLA",
    subregion = "Interior"
  )
  testthat::expect_true(nrow(p) > 0)
})

testthat::test_that("vol_nigh2016 matches manual calculations for 4 reference rows (region + BEC; total + merchantable)", {
  # Helper: manual Nigh (2016) prediction
  nigh_manual <- function(DBH, H, b0, b1, b2) exp(b0) * (DBH^b1) * (H^b2)

  DBH <- 20
  H <- 20

  # 1) REGION total (PSEU.MEN, Coast)
  out <- CanadaForestAllometry::vol_nigh2016(DBH, H, "PSEU.MEN", "Coast")
  v_manual <- nigh_manual(DBH, H, -9.988, 1.709, 1.159)
  testthat::expect_equal(out$vol_total[[1]], v_manual, tolerance = 1e-10)

  # 2) REGION merch (TSUG.HET, Interior)
  out <- CanadaForestAllometry::vol_nigh2016(DBH, H, "TSUG.HET", "Interior")
  v_manual <- nigh_manual(DBH, H, -10.387, 1.885, 1.114)
  testthat::expect_equal(out$vol_merchantable[[1]], v_manual, tolerance = 1e-10)

  # 3) BEC total (ABIE.LAS, ICH)
  out <- CanadaForestAllometry::vol_nigh2016(DBH, H, "ABIE.LAS", "ICH")
  v_manual <- nigh_manual(DBH, H, -9.931, 1.916, 0.960)
  testthat::expect_equal(out$vol_total[[1]], v_manual, tolerance = 1e-10)

  # 4) BEC merch (LARI.LAX, BWBS)
  out <- CanadaForestAllometry::vol_nigh2016(DBH, H, "LARI.LAX", "BWBS")
  v_manual <- nigh_manual(DBH, H, -10.315, 1.717, 1.266)
  testthat::expect_equal(out$vol_merchantable[[1]], v_manual, tolerance = 1e-10)
})

testthat::test_that("vol_nigh2016 errors when parameter table misses required columns", {
  bad_params <- tibble::tibble(
    volume_type = c("total", "merchantable"),
    b0 = c(-10, -10),
    b1 = c(2, 2)
  )

  testthat::with_mocked_bindings(
    testthat::expect_error(
      CanadaForestAllometry::vol_nigh2016(
        DBH = 20,
        height = 20,
        species = "PICE.MAR",
        bec_zone = "Interior"
      ),
      "missing required columns",
      ignore.case = TRUE
    ),
    get_volume_params = function(...) bad_params,
    standardize_species_code = function(x, ...) x,
    .package = "CanadaForestAllometry"
  )
})

testthat::test_that("vol_nigh2016 errors when no row matches species+subregion within loop", {
  testthat::with_mocked_bindings(
    testthat::expect_error(
      CanadaForestAllometry::vol_nigh2016(
        DBH = c(20, 20),
        height = c(20, 20),
        species = c("PICE.MAR", "ABIE.BAL"),
        bec_zone = c("Interior", "Interior")
      ),
      "No Nigh2016 parameters found for this species \\+ bec_zone",
      ignore.case = TRUE
    ),
    get_volume_params = function(model_id, species, subregion, ...) {
      if (identical(species, "PICE.MAR") && identical(subregion, "Interior")) {
        return(tibble::tibble(
          volume_type = c("total", "merchantable"),
          b0 = c(-10, -10),
          b1 = c(2, 2),
          b2 = c(1, 1)
        ))
      }
      tibble::tibble(
        volume_type = character(),
        b0 = numeric(),
        b1 = numeric(),
        b2 = numeric()
      )
    },
    standardize_species_code = function(x, ...) x,
    .package = "CanadaForestAllometry"
  )
})

testthat::test_that("vol_nigh2016 errors when total or merchantable row cardinality is invalid", {
  dup_total <- tibble::tibble(
    volume_type = c("total", "total", "merchantable"),
    b0 = c(-10, -10.1, -10.2),
    b1 = c(2, 2, 2),
    b2 = c(1, 1, 1),
    Species = c("PICE.MAR", "PICE.MAR", "PICE.MAR"),
    Subregion = c("Interior", "Interior", "Interior")
  )

  testthat::with_mocked_bindings(
    testthat::expect_error(
      CanadaForestAllometry::vol_nigh2016(
        DBH = 20,
        height = 20,
        species = "PICE.MAR",
        bec_zone = "Interior"
      ),
      "Expected exactly one 'total' parameter row",
      ignore.case = TRUE
    ),
    get_volume_params = function(...) dup_total,
    standardize_species_code = function(x, ...) x,
    .package = "CanadaForestAllometry"
  )

  no_merch <- tibble::tibble(
    volume_type = c("total"),
    b0 = c(-10),
    b1 = c(2),
    b2 = c(1),
    Species = c("PICE.MAR"),
    Subregion = c("Interior")
  )

  testthat::with_mocked_bindings(
    testthat::expect_error(
      CanadaForestAllometry::vol_nigh2016(
        DBH = 20,
        height = 20,
        species = "PICE.MAR",
        bec_zone = "Interior"
      ),
      "Expected exactly one 'merchantable' parameter row",
      ignore.case = TRUE
    ),
    get_volume_params = function(...) no_merch,
    standardize_species_code = function(x, ...) x,
    .package = "CanadaForestAllometry"
  )
})

testthat::test_that("vol_nigh2016 catches non-finite parameters and non-finite predictions", {
  non_finite_param <- tibble::tibble(
    volume_type = c("total", "merchantable"),
    b0 = c(NA_real_, -10),
    b1 = c(2, 2),
    b2 = c(1, 1),
    Species = c("PICE.MAR", "PICE.MAR"),
    Subregion = c("Interior", "Interior")
  )

  testthat::with_mocked_bindings(
    testthat::expect_error(
      CanadaForestAllometry::vol_nigh2016(
        DBH = 20,
        height = 20,
        species = "PICE.MAR",
        bec_zone = "Interior"
      ),
      "not finite",
      ignore.case = TRUE
    ),
    get_volume_params = function(...) non_finite_param,
    standardize_species_code = function(x, ...) x,
    .package = "CanadaForestAllometry"
  )

  inf_prediction <- tibble::tibble(
    volume_type = c("total", "merchantable"),
    b0 = c(1000, -10),
    b1 = c(2, 2),
    b2 = c(1, 1),
    Species = c("PICE.MAR", "PICE.MAR"),
    Subregion = c("Interior", "Interior")
  )

  testthat::with_mocked_bindings(
    testthat::expect_error(
      CanadaForestAllometry::vol_nigh2016(
        DBH = 20,
        height = 20,
        species = "PICE.MAR",
        bec_zone = "Interior"
      ),
      "Prediction is not finite",
      ignore.case = TRUE
    ),
    get_volume_params = function(...) inf_prediction,
    standardize_species_code = function(x, ...) x,
    .package = "CanadaForestAllometry"
  )
})
test_that("Nigh restores both volume fits from the final pages of Tables 9 and 11", {
  species <- c("PINU.CON", "PICE.GLA", "PINU.MON", "PINU.PON", "PICE.SIT", "CHAM.NOO")
  zone <- c(" sbps ", "sbs", " idf", "PP", "cwh", "CWH")
  out <- vol_nigh2016(rep(25, 6), rep(20, 6), species, zone)

  predict <- function(b0, b1, b2) exp(b0) * 25^b1 * 20^b2
  expect_equal(out$vol_total, predict(
    c(-10.114, -10.024, -10.386, -10.431, -9.841, -9.686),
    c(1.974, 1.801, 1.706, 1.956, 1.820, 1.930),
    c(0.996, 1.107, 1.331, 1.067, 1.035, 0.878)
  ))
  expect_equal(out$vol_merchantable, predict(
    c(-10.305, -10.280, -10.497, -10.698, -10.050, -9.954),
    c(1.979, 1.769, 1.692, 1.980, 1.795, 1.936),
    c(1.043, 1.206, 1.369, 1.111, 1.111, 0.941)
  ))
  expect_equal(
    vol_nigh2016(25, 20, "PINU.CON", " coast "),
    vol_nigh2016(25, 20, "PINU.CON", "Coast")
  )
})

test_that("Nigh caps merchantable volume where the independent equations cross", {
  out <- vol_nigh2016(20, 70, "POPU.TRI", "Coast")
  expect_equal(round(out$vol_total, 4), 1.0928)
  expect_identical(out$vol_merchantable, out$vol_total)
})

test_that("Nigh volumes agree with the published BEC fits across Tables 9 and 11", {
  cases <- tibble::tribble(
    ~species, ~zone, ~t0, ~t1, ~t2, ~m0, ~m1, ~m2,
    "POPU.TRI", "BWBS", -10.564, 1.787, 1.244, -10.740, 1.784, 1.290,
    "PSEU.MEN", "CDF", -10.337, 1.553, 1.432, -10.459, 1.548, 1.465,
    "PICE.SPP", "BWBS", -10.038, 1.802, 1.113, -10.233, 1.791, 1.172
  )
  out <- vol_nigh2016(25, 20, cases$species, cases$zone)
  expect_equal(out$vol_total, exp(cases$t0 + cases$t1 * log(25) + cases$t2 * log(20)))
  expect_equal(out$vol_merchantable, exp(cases$m0 + cases$m1 * log(25) + cases$m2 * log(20)))
})
