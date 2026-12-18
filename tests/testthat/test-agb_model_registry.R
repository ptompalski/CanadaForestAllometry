test_that("AGB discovery covers every tree and shrub biomass engine", {
  models <- agb_model_registry()
  expect_s3_class(models, "tbl_df")
  expect_false(anyDuplicated(models$model_id) != 0L)
  engines <- grep("^agb_.*(19|20)[0-9]{2}$", getNamespaceExports("CanadaForestAllometry"), value = TRUE)
  expect_setequal(unique(models$engine), c(engines, "agb_lambert_ung"))
})

test_that("AGB discovery respects species-specific climate inputs and weight bases", {
  find_xu <- function(species, available) {
    out <- find_agb_models(species = species, available = available)
    out[out$engine == "agb_xu2021", ]
  }
  expect_equal(nrow(find_xu("POPU.TRE", "DBH")), 0L)
  expect_equal(nrow(find_xu("POPU.TRE", c("DBH", "MAT"))), 0L)
  expect_identical(
    find_xu(factor("poputre"), c("DBH", "FFP"))$required_predictors,
    list(c("DBH", "FFP"))
  )
  expect_identical(
    find_xu("LARI.LAR", c("DBH", "MAT"))$required_predictors,
    list(c("DBH", "MAT"))
  )

  fresh <- find_agb_models("NS", "ABIE.BAL", available = "DBH", weight_basis = "fresh")
  expect_setequal(fresh$engine, c("agb_freedman1982", "agb_ker1980", "agb_ker1984"))
  expect_identical(find_agb_models(species = "SALI.SPP", available = character()), fresh[0, ])
})

test_that("AGB discovery describes callable regional and pooled fits", {
  shrub <- find_agb_models("NWT", ecozone = "TS", available = "measurement")
  shrub <- shrub[vapply(shrub$fixed_args, function(x) !is.null(x$ecozone), logical(1)), ]
  expect_identical(shrub$engine, rep("agb_flade2020", 2))
  expect_true(all(vapply(shrub$fixed_args, function(x) identical(x$ecozone, 5L), logical(1))))
  expect_identical(
    names(do.call(agb_flade2020, c(list(measurement = 2), shrub$fixed_args[[1L]]))),
    shrub$components[[1L]]
  )

  peatland <- find_agb_models("SK", "PICE.MAR", ecozone = "BP", available = c("BD", "height"))
  expect_setequal(vapply(peatland$fixed_args, `[[`, character(1), "ecozone"), c("BP", "BP+TP"))
  by_height <- peatland[grepl("_bd_height", peatland$model_id), ]
  expect_identical(by_height$fixed_args, list(list(variant = "bd_height", ecozone = "BP+TP")))
  expect_identical(
    names(do.call(agb_voicu2026, c(list(BD = 2, height = 1), by_height$fixed_args[[1L]]))),
    by_height$components[[1L]]
  )
})

test_that("AGB discovery accepts registered named pools without treating them as NFI codes", {
  pools <- c(" dasiphora FRUTICOSA ", "Shepherdia canadensis", "hardwood")
  for (pool in pools) {
    matches <- find_agb_models(species = pool)
    expect_identical(unique(matches$engine), "agb_flade2020")
    expect_true(all(vapply(matches$species, function(keys) {
      tolower(trimws(pool)) %in% tolower(keys)
    }, logical(1))))
  }
  expect_equal(nrow(find_agb_models("BC", species = "Hardwood")), 0L)
  expect_error(find_agb_models(species = "unknown pool"), class = "ctae_invalid_species_code")
})
