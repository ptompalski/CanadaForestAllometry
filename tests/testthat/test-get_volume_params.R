gp_registry <- function() {
  CanadaForestAllometry::volume_model_registry()
}

gp_params_for_model <- function(model_id) {
  reg <- gp_registry()
  key <- reg$params_key[reg$model_id == model_id][[1]]
  CanadaForestAllometry:::get_params_tbl(key) |>
    tibble::as_tibble()
}

testthat::test_that("get_volume_params errors on unknown model_id", {
  testthat::expect_error(
    CanadaForestAllometry::get_volume_params(
      model_id = "not_a_real_model",
      species = "PICE.GLA"
    ),
    "Unknown `model_id`",
    fixed = TRUE
  )
})

testthat::test_that("get_volume_params applies Subregion filter when column exists", {
  reg <- gp_registry()

  model_with_subr <- purrr::detect(reg$model_id, function(mid) {
    p <- gp_params_for_model(mid)
    if (!all(c("Species", "Subregion") %in% names(p))) {
      return(FALSE)
    }
    any(!is.na(p$Subregion))
  })

  testthat::skip_if(
    is.null(model_with_subr),
    "No model with a Subregion column found."
  )

  p <- gp_params_for_model(model_with_subr)
  row <- p |>
    dplyr::filter(!is.na(.data$Subregion), !is.na(.data$Species)) |>
    dplyr::slice(1)

  testthat::skip_if(nrow(row) == 0, "No species/subregion rows available.")

  spp <- row$Species[[1]]
  subr <- row$Subregion[[1]]

  out <- CanadaForestAllometry::get_volume_params(
    model_id = model_with_subr,
    species = spp,
    subregion = subr,
    strict = FALSE
  )

  testthat::expect_true(nrow(out) > 0)
  testthat::expect_true(all(out$Species == spp))
  testthat::expect_true(all(out$Subregion == subr))
})

testthat::test_that("strict = FALSE returns empty tibble with same columns when no rows match", {
  model_id <- "regional_nigh2016"
  p <- gp_params_for_model(model_id)

  testthat::skip_if(
    !all(c("Species", "Subregion") %in% names(p)),
    "regional_nigh2016 parameters unavailable."
  )

  out <- CanadaForestAllometry::get_volume_params(
    model_id = model_id,
    species = "PICE.SPP",
    subregion = "NOT_A_REAL_SUBREGION",
    strict = FALSE
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_identical(names(out), names(tibble::as_tibble(p)))
})

testthat::test_that("Klos unrecognized subregions only error in strict lookups", {
  model_id <- "regional_klos2007"
  empty <- gp_params_for_model(model_id)[0, ]
  testthat::expect_identical(get_volume_params(model_id, "PINU.BAN", subregion = "SBS"), empty)
  testthat::expect_identical(get_volume_params(model_id, "PINU.BAN", subregion = 16), empty)
  testthat::expect_error(
    get_volume_params(model_id, "PINU.BAN", subregion = "SBS", strict = TRUE),
    class = "ctae_unknown_ecozone"
  )
  testthat::expect_error(
    get_volume_params(model_id, "PINU.BAN", subregion = 16, strict = TRUE),
    class = "ctae_invalid_ecozone"
  )
})

testthat::test_that("strict = TRUE includes jurisdiction/subregion context in error message", {
  testthat::expect_error(
    CanadaForestAllometry::get_volume_params(
      model_id = "national_ung_dbh",
      species = "PICE.SPP",
      jurisdiction = "BC",
      subregion = "CWH",
      strict = TRUE
    ),
    "No parameters found for model_id='national_ung_dbh'.*jurisdiction='BC'.*subregion='CWH'",
    perl = TRUE
  )
})

testthat::test_that("strict = TRUE message omits empty jurisdiction/subregion context", {
  testthat::expect_error(
    CanadaForestAllometry::get_volume_params(
      model_id = "national_ung_dbh",
      species = "PICE.SPP",
      subregion = NA_character_,
      strict = TRUE
    ),
    "No parameters found for model_id='national_ung_dbh', species='PICE.SPP'",
    fixed = FALSE
  )
})

testthat::test_that("genus fallback works when species not found but GENUS.SPP exists", {
  reg <- gp_registry()

  match <- purrr::detect(reg$model_id, function(mid) {
    p <- gp_params_for_model(mid)
    if (!"Species" %in% names(p)) {
      return(FALSE)
    }
    any(grepl("\\.SPP$", p$Species))
  })

  testthat::skip_if(
    is.null(match),
    "No model with genus-group Species (*.SPP) found."
  )

  p <- gp_params_for_model(match)
  spp <- p$Species[grepl("\\.SPP$", p$Species)][[1]]
  probe_species <- sub("\\.SPP$", ".ZZZ", spp)

  out <- CanadaForestAllometry::get_volume_params(
    model_id = match,
    species = probe_species,
    strict = FALSE
  )

  testthat::expect_true(nrow(out) > 0)
  testthat::expect_true(all(out$Species == spp))
})

testthat::test_that("explicit ALL selects province-wide parameters without changing unfiltered lookups", {
  out <- get_volume_params("regional_NL", "ABIE.BAL", subregion = "ALL")
  expect_identical(out$Subregion, "ALL")
  expect_gt(nrow(get_volume_params("regional_NL", "ABIE.BAL")), 1L)
  expect_identical(
    get_volume_params("regional_NL", "ABIE.BAL", subregion = NULL),
    get_volume_params("regional_NL", "ABIE.BAL", subregion = NA_character_)
  )
})

testthat::test_that("volume parameters resolve variety, species and genus within the requested context", {
  fake_params <- tibble::tibble(
    Species = c("PICE.GLA.AAA", "PICE.GLA", "PICE.SPP", "PICE.GLA", NA),
    Province = c("AB", "AB", "PE", "PE", "PE"),
    Subregion = c("ALL", "ALL", "ALL", "DISTRICT", "ALL"),
    b0 = 1:5
  )
  testthat::local_mocked_bindings(
    volume_model_registry = function() tibble::tibble(model_id = "m", params_key = "k"),
    get_params_tbl = function(key) fake_params,
    .package = "CanadaForestAllometry"
  )

  expect_identical(get_volume_params("m", "PICE.GLA.AAA", "ab")$b0, 1L)
  expect_identical(get_volume_params("m", "PICE.GLA.ZZZ", "ab")$b0, 2L)
  expect_identical(get_volume_params("m", "PICE.GLA.AAA", "PEI", "DISTRICT")$b0, 4L)
  expect_identical(get_volume_params("m", "PICE.GLA.AAA", "PEI", "ALL")$b0, 3L)
})

testthat::test_that("get_volume_params errors when params object is not a data.frame", {
  fake_reg <- tibble::tibble(
    model_id = "m_bad",
    params_key = "k_bad"
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      {
        CanadaForestAllometry::get_volume_params(
          model_id = "m_bad",
          species = "PICE.GLA"
        )
      },
      volume_model_registry = function() fake_reg,
      get_params_tbl = function(key) list(not = "a data frame"),
      standardize_species_code = function(x, ...) x,
      .package = "CanadaForestAllometry"
    ),
    "is not a data.frame/tibble",
    fixed = FALSE
  )
})

testthat::test_that("get_volume_params errors when Species column is missing", {
  fake_reg <- tibble::tibble(
    model_id = "m_nospp",
    params_key = "k_nospp"
  )
  fake_params <- tibble::tibble(
    Province = "AB",
    b0 = 1
  )

  testthat::expect_error(
    testthat::with_mocked_bindings(
      {
        CanadaForestAllometry::get_volume_params(
          model_id = "m_nospp",
          species = "PICE.GLA"
        )
      },
      volume_model_registry = function() fake_reg,
      get_params_tbl = function(key) fake_params,
      standardize_species_code = function(x, ...) x,
      .package = "CanadaForestAllometry"
    ),
    "must contain a `Species` column",
    fixed = FALSE
  )
})

test_that("ALL and Province both select province-wide fits, not regional strata", {
  species <- c(regional_huang94 = "PICE.MAR", regional_klos2007 = "POPU.TRE", regional_NL = "PICE.MAR")
  for (model in names(species)) {
    sp <- species[[model]]
    out <- get_volume_params(model, sp, subregion = " all ", strict = TRUE)
    expect_true(all(out$Subregion %in% c("ALL", "Province")))
    expect_identical(out, get_volume_params(model, sp, subregion = "province", strict = TRUE))
    expect_gt(nrow(get_volume_params(model, sp)), nrow(out))
  }
  for (model in c("regional_kozak94", "regional_nigh2016")) {
    expect_equal(nrow(get_volume_params(model, "PICE.GLA", subregion = "ALL")), 0)
    expect_error(
      get_volume_params(model, "PICE.GLA", subregion = "Province", strict = TRUE),
      class = "ctae_missing_volume_params"
    )
  }
})
