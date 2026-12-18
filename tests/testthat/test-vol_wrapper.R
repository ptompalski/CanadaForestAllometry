test_that("vol() pick_best=TRUE returns one row per tree and expected columns", {
  out <- vol(
    DBH = c(20, 22),
    height = c(20, 18),
    species = c("PICE.MAR", "BETU.PAP"),
    jurisdiction = c("AB", "ON"),
    pick_best = TRUE
  )

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 2)
  expect_true(all(c("vol_total", "vol_merchantable") %in% names(out)))

  # Depending on implementation, model_id may or may not be present when keep_model_id=FALSE.
  # If present, it should be character (often NA) and length nrow(out).
  if ("model_id" %in% names(out)) {
    expect_true(is.character(out$model_id))
    expect_equal(length(out$model_id), nrow(out))
  }
})

test_that("vol() keep_model_id=TRUE includes model_id when pick_best=TRUE", {
  out <- vol(
    DBH = 20,
    height = 20,
    species = "PICE.MAR",
    jurisdiction = "AB",
    pick_best = TRUE,
    keep_model_id = TRUE
  )

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 1)
  expect_true(all(
    c("vol_total", "vol_merchantable", "model_id") %in% names(out)
  ))
  expect_true(is.character(out$model_id))
  expect_equal(length(out$model_id), 1)
  expect_true(nzchar(out$model_id))
})

test_that("vol() pick_best=FALSE returns list suitable for list-column use", {
  # This mode may trigger merchantability warnings in some engines; silence in tests
  res <- suppressWarnings(
    vol(
      DBH = c(18, 22, 30, 26),
      height = c(15, 18, 22, 20),
      species = c("PICE.MAR", "BETU.PAP", "POPU.TRE", "PSEU.MEN"),
      jurisdiction = c("AB", "ON", "QC", "BC"),
      subregion = c(NA, NA, NA, "CWH"),
      pick_best = FALSE,
      keep_model_id = TRUE
    )
  )

  expect_true(is.list(res))
  expect_equal(length(res), 4)

  purrr::walk(res, function(x) {
    expect_s3_class(x, "tbl_df")
    expect_true(all(
      c("vol_total", "vol_merchantable", "model_id") %in% names(x)
    ))
  })
})

test_that("vol() pick_best=FALSE can be unnested after mutate()", {
  trees <- tibble::tibble(
    DBH = c(18, 22, 30, 26),
    height = c(15, 18, 22, 20),
    species = c("PICE.MAR", "BETU.PAP", "POPU.TRE", "PSEU.MEN"),
    jurisdiction = c("AB", "ON", "QC", "BC"),
    subregion = c(NA, NA, NA, "CWH")
  )

  out <- trees |>
    dplyr::mutate(
      v = suppressWarnings(
        vol(
          DBH,
          height,
          species,
          jurisdiction,
          subregion,
          pick_best = FALSE,
          keep_model_id = TRUE
        )
      )
    ) |>
    tidyr::unnest(v)

  expect_s3_class(out, "tbl_df")
  expect_true(all(
    c("vol_total", "vol_merchantable", "model_id") %in% names(out)
  ))
  expect_true(nrow(out) >= nrow(trees))
})

test_that("subregion NA does not override engine defaults (AB Huang appears without subregion)", {
  res <- suppressWarnings(
    vol(
      DBH = 20,
      height = 20,
      species = "PICE.MAR",
      jurisdiction = "AB",
      subregion = NA_character_,
      pick_best = FALSE,
      keep_model_id = TRUE
    )
  )

  expect_true(is.list(res))
  expect_equal(length(res), 1)
  cand <- res[[1]]

  # Huang should be among candidates when eligible
  expect_true(any(cand$model_id == "regional_huang94"))
})

test_that("pick_best=TRUE prefers highest-ranked successful model (AB Huang over Ung)", {
  out <- vol(
    DBH = 20,
    height = 20,
    species = "PICE.MAR",
    jurisdiction = "AB",
    pick_best = TRUE,
    keep_model_id = TRUE
  )

  expect_equal(out$model_id, "regional_huang94")
})

test_that("Ung variants are collapsed to a single row per tree when pick_best=FALSE", {
  res <- suppressWarnings(
    vol(
      DBH = 22,
      height = 18,
      species = "BETU.PAP",
      jurisdiction = "ON",
      pick_best = FALSE,
      keep_model_id = TRUE
    )
  )

  cand <- res[[1]]
  expect_lte(sum(grepl("^national_ung", cand$model_id)), 1)
})

test_that("invalid species codes error early with informative message", {
  expect_error(
    vol(
      DBH = 20,
      height = 20,
      species = "NOT.A.SPP",
      jurisdiction = "ON",
      pick_best = TRUE
    ),
    "Unrecognized species codes",
    fixed = TRUE
  )
})

test_that("vol() rejects an incompatible jurisdiction vector", {
  expect_error(
    vol(
      DBH = c(20, 21),
      height = 20,
      species = "PICE.MAR",
      jurisdiction = c("AB", "AB", "AB")
    ),
    "Incompatible input lengths"
  )
})

test_that("vol() handles missing backward-compat registry columns", {
  reg_min <- tibble::tibble(
    model_id = "m1",
    engine = "vol_huang94",
    rank = 1,
    requires_ht = FALSE,
    province_scope = list("ALL"),
    species = list(c("PICE.MAR")),
    subregion_type = NA_character_
  )

  out <- testthat::with_mocked_bindings(
    vol(
      DBH = 20,
      height = NA_real_,
      species = "PICE.MAR",
      jurisdiction = "AB",
      keep_model_id = TRUE
    ),
    volume_model_registry_species = function() reg_min,
    vol_huang94 = function(DBH, height, species, jurisdiction, subregion = NULL) {
      tibble::tibble(vol_total = 1, vol_merchantable = 0.5)
    },
    .package = "CanadaForestAllometry"
  )

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 1)
  expect_true(all(c("vol_total", "vol_merchantable", "model_id") %in% names(out)))
})

test_that("vol() errors when no eligible model exists", {
  reg_none <- tibble::tibble(
    model_id = "m1",
    engine = "vol_huang94",
    rank = 1,
    requires_ht = FALSE,
    province_scope = list(character(0)),
    species = list(character(0)),
    subregion_required = FALSE,
    subregion_arg = NA_character_
  )

  expect_error(
    testthat::with_mocked_bindings(
      vol(DBH = 20, height = 20, species = "PICE.MAR", jurisdiction = "AB"),
      volume_model_registry_species = function() reg_none,
      .package = "CanadaForestAllometry"
    ),
    "No eligible volume model found",
    fixed = FALSE
  )
})

test_that("vol() only skips explicit missing fits, not engine failures", {
  reg_bad <- tibble::tibble(
    model_id = "m1",
    engine = "vol_huang94",
    rank = 1,
    requires_ht = FALSE,
    province_scope = list("ALL"),
    species = list(c("PICE.MAR")),
    subregion_required = FALSE,
    subregion_arg = NA_character_
  )

  local_mocked_bindings(volume_model_registry_species = function() reg_bad)
  for (pick_best in c(TRUE, FALSE)) {
    expect_error(
      with_mocked_bindings(
        vol(20, 20, "PICE.MAR", "AB", pick_best = pick_best),
        vol_huang94 = function(...) tibble::tibble(not_expected = 1)
      ),
      "vol_huang94 returned unexpected columns"
    )
  }

  local_mocked_bindings(vol_huang94 = function(...) {
    purrr::map(1, ~ rlang::abort("No fit", class = "ctae_missing_volume_params"))
  })
  expect_error(vol(20, 20, "PICE.MAR", "AB"), "No volume model succeeded")
  out_list <- vol(20, 20, "PICE.MAR", "AB", pick_best = FALSE)

  expect_true(is.list(out_list))
  expect_equal(length(out_list), 1)
  expect_s3_class(out_list[[1]], "tbl_df")
  expect_equal(nrow(out_list[[1]]), 0L)
  expect_true(all(c("vol_total", "vol_merchantable", "model_id") %in% names(out_list[[1]])))
})

testthat::test_that("vol() forwards subregion to vol_nl() as district", {
  out <- vol(DBH = 25, height = 18, species = "PICE.MAR", jurisdiction = "NL", subregion = 2)
  ref <- vol_nl(25, 18, "PICE.MAR", district = 2)
  testthat::expect_equal(out$vol_total, ref$vol_total)
  testthat::expect_equal(out$vol_merchantable, ref$vol_merchantable)
  testthat::expect_identical(out$model_id, "regional_NL")
})
test_that("vol rejects invalid dimensions before selecting models", {
  expect_error(vol(-5, 20, "PICE.MAR", "AB"), "DBH.*> 0")
  expect_error(vol(25, Inf, "PICE.MAR", "AB"), "height.*finite")
  expect_error(vol(25, NaN, "PICE.MAR", "AB"), "height.*finite")
  expect_error(vol(25, 0.5, "PICE.MAR", "ON"), "height.*1\\.3")
  expect_error(vol(25, 1.37, "PICE.MAR", "ON"), "height.*> 1\\.37")
  expect_error(vol(matrix(25), 20, "PICE.MAR", "AB"), "DBH.*vector")
  expect_identical(vol(NA, 20, "PICE.MAR", "AB"), vol(NA_real_, 20, "PICE.MAR", "AB"))
})

test_that("vol distinguishes invalid subregions from valid strata with no fit", {
  expect_error(vol(25, 20, "PICE.GLA", "BC", "NOT_A_BEC_ZONE"), "Invalid.*subregion")
  expect_error(vol(25, 20, "PICE.MAR", "AB", "NOT_A_SUBREGION"), "Invalid.*subregion")
  expect_error(vol(25, 20, "PICE.MAR", "MB", "NOT_AN_ECOZONE"), "Invalid.*subregion")
  expect_error(vol(25, 20, "PICE.MAR", "NL", 2.5), "Invalid NL district")
  expect_error(vol(25, 20, "PICE.MAR", "ON", "SBS"), "Invalid.*subregion")

  expect_identical(vol(25, 20, "PICE.SIT", "BC", " cwh ")$model_id, "regional_kozak94")
  expect_identical(vol(25, 20, "PICE.MAR", "AB", " ub "),
                   vol(25, 20, "PICE.MAR", "AB", "UB"))
  # BG is a valid BEC zone without a fit in either provincial volume model.
  expect_warning(out <- vol(25, 20, "PICE.GLA", "BC", "BG"), "bec_zone missing")
  expect_identical(out$model_id, "national_ung_dbh_ht")
})

test_that("Quebec dispatch prefers a complete model but retains the Fortin tariff as a candidate", {
  candidates <- vol(25, 20, "PICE.MAR", "QC", pick_best = FALSE)[[1]]
  fortin <- candidates[candidates$model_id == "regional_fortin2007", ]
  expect_equal(nrow(fortin), 1)
  expect_true(is.na(fortin$vol_total))
  expect_gt(fortin$vol_merchantable, 0)

  best <- vol(25, 20, "PICE.MAR", "QC")
  expect_identical(best$model_id, "regional_sharma2021")
  expect_equal(best[c("vol_total", "vol_merchantable")], vol_sharma2021(25, 20, "PICE.MAR"))

  reg <- volume_model_registry_species()
  local_mocked_bindings(
    volume_model_registry_species = function() reg[reg$model_id == "regional_fortin2007", ]
  )
  expect_identical(vol(25, 20, "PICE.MAR", "QC"), fortin)
})

test_that("yellow birch is not a wildcard for unsupported birches", {
  expect_gt(vol(25, 20, "BETU.ALL", "QC")$vol_total, 0)
  for (species in c("BETU.OCC", "BETU.PEN")) {
    expect_error(vol(25, 20, species, "QC"), "No eligible volume model")
  }
  expect_error(
    vol(25, 20, c("BETU.ALL", "BETU.PEN"), "QC", pick_best = FALSE),
    "row\\(s\\) 2 .*BETU.PEN"
  )
})
