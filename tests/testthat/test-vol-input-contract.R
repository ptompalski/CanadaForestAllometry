test_that("tree volume engines recycle scalars and preserve missing and empty rows", {
  engines <- list(
    vol = list(vol, species = "PICE.MAR", jurisdiction = "ON"),
    ung = list(vol_ung2013, species = "PICE.MAR", jurisdiction = "ON"),
    honer = list(vol_honer83, species = "PICE.MAR"),
    sharma = list(vol_sharma2021, species = "PICE.MAR"),
    huang = list(vol_huang94, species = "PICE.MAR"),
    klos = list(vol_klos2007, species = "PICE.MAR"),
    galbella = list(vol_galbella94, species = "PICE.MAR"),
    kozak = list(vol_kozak94, species = "PICE.GLA", bec_zone = "SBS"),
    nigh = list(vol_nigh2016, species = "PICE.GLA", bec_zone = "SBS"),
    fortin = list(vol_fortin2007, species = "PICE.MAR"),
    nl = list(vol_nl, species = "PICE.MAR", keep_net = TRUE),
    zakrzewski = list(vol_zakrzewski2013, species = "PICE.MAR")
  )

  for (engine in engines) {
    predict <- function(DBH, height = 20) {
      do.call(engine[[1]], c(list(DBH = DBH, height = height), engine[-1]))
    }

    single <- predict(25)
    mixed <- predict(c(NA_real_, 25, 30))
    expect_equal(nrow(mixed), 3L)
    expect_true(all(is.na(mixed[1, ])))
    expect_identical(mixed[2, ], single)
    expect_identical(predict(25, c(20, 20)), single[c(1L, 1L), ])
    expect_identical(predict(numeric()), single[0, ])
    expect_error(predict(1:3, c(20, 21)), "Incompatible input lengths")
    expect_error(predict(-5), "DBH.*> 0")
    expect_error(predict(25, 0.5), "height.*1\\.3")
  }
})

test_that("all-model volume results preserve row alignment for missing inputs", {
  out <- vol(c(NA_real_, 25), 20, "PICE.MAR", "ON", pick_best = FALSE, keep_model_id = FALSE)
  expect_length(out, 2)
  expect_identical(out[[1]], out[[2]][0, ])
  expect_identical(vol(numeric(), species = "PICE.MAR", jurisdiction = "ON", pick_best = FALSE), list())
})

test_that("missing required species, height or stratum skip regional parameter lookup", {
  out <- vol_nigh2016(
    25, c(20, NA, 20, 20), c(NA, "PICE.GLA", "PICE.GLA", "PICE.GLA"),
    c("SBS", "SBS", NA, "SBS")
  )
  expect_true(all(is.na(out[1:3, ])))
  expect_identical(out[4, ], vol_nigh2016(25, 20, "PICE.GLA", "SBS"))
  expect_true(all(is.na(vol_klos2007(25, 20, "POPU.TRE", NA))))
  expect_true(all(is.na(vol(25, 20, "PICE.MAR", NA))))
})

test_that("every registered volume fit is usable at a standard tree size", {
  registry <- volume_model_registry()
  for (i in seq_len(nrow(registry))) {
    model <- registry[i, ]
    params <- get_params_tbl(model$params_key)
    keys <- unique(params[intersect(c("Species", "Subregion"), names(params))])
    args <- list(DBH = 25, height = if (model$requires_ht) 20 else NULL, species = keys$Species)
    if (!is.na(model$subregion_arg)) {
      args[[model$subregion_arg]] <- keys$Subregion
    }
    if (model$scope == "national") {
      args$jurisdiction <- "AB"
    }
    predict <- getExportedValue("CanadaForestAllometry", model$engine)
    out <- withCallingHandlers(
      do.call(predict, args),
      ctae_merch_criteria_fallback = function(w) invokeRestart("muffleWarning")
    )
    expect_identical(nrow(out), nrow(keys), info = model$model_id)
    expect_true(all(is.finite(out$vol_merchantable) & out$vol_merchantable >= 0), info = model$model_id)
    if (model$model_id == "regional_fortin2007") {
      expect_true(all(is.na(out$vol_total)))
    } else {
      expect_true(all(is.finite(out$vol_total) & out$vol_total > 0), info = model$model_id)
      expect_true(all(out$vol_total >= out$vol_merchantable), info = model$model_id)
    }
  }
})
