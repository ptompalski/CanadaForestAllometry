test_that("hd() picks the highest-ranked eligible model and matches the engine", {
  out <- hd(20, "PICE.MAR", "ON", HDOM = 18, BA = 25, TPH = 1200)
  expect_identical(out$model_id, "sharmaparton2007")
  expect_equal(
    out$height,
    hd_sharmaparton2007(20, "PICE.MAR", HDOM = 18, BA = 25, TPH = 1200)$height
  )

  # sharma2016_natural remains ordered after sharmaparton2007 in candidates
  cands <- hd(20, "PICE.MAR", "ON", HDOM = 18, BA = 25, TPH = 1200, pick_best = FALSE)[[1]]
  expect_lt(
    match("sharmaparton2007", cands$model_id),
    match("sharma2016_natural", cands$model_id)
  )

  # without stand predictors, a DBH-only model is used
  expect_identical(hd(20, "PICE.MAR", "ON")$model_id, "sharmazhang2004_eq5")
})

test_that("hd() requires HDOM_species and BA_species for huang2016b (#92)", {
  # All-species HDOM/BA must not silently feed species-specific huang2016b
  out_stand <- hd(20, "PICE.GLA", "AB", HDOM = 20, BA = 25)
  expect_identical(out_stand$model_id, "huang2016")

  out_sp <- hd(20, "PICE.GLA", "AB", HDOM_species = 20, BA_species = 25)
  expect_identical(out_sp$model_id, "huang2016b")
  expect_equal(
    out_sp$height,
    suppressMessages(hd_huang2016b(20, "PICE.GLA", HDOM_species = 20, BA_species = 25)$height)
  )
})

test_that("hd() passes each model only its own predictors", {
  out <- hd(20, "PICE.MAR", "AB", HTOP = 15, pick_best = FALSE)[[1]]
  expect_true(all(c("huang2009_m10", "huang2009_m9") %in% out$model_id))
  expect_equal(
    out$height[out$model_id == "huang2009_m10"],
    hd_huang2009(20, "PICE.MAR", HTOP = 15)$height
  )
  expect_equal(
    out$height[out$model_id == "huang2009_m9"],
    hd_huang2009(20, "PICE.MAR")$height
  )
})

test_that("hd() uses optional predictors per tree", {
  out <- hd(c(20, 20), "PICE.GLA", "AB", natural_subregion = c("CM", NA))
  expect_identical(out$model_id, c("huang2016", "huang2016"))
  expect_equal(out$height[1], hd_huang2016(20, "PICE.GLA", natural_subregion = "CM")$height)
  expect_equal(out$height[2], hd_huang2016(20, "PICE.GLA")$height)
})

test_that("hd() falls back on domain errors or missing species-conditional predictors", {
  # POPU.BAL in huang2016b has b2 = -0.0158 -> asym <= 0 for huge BA_species;
  # hd() falls back to huang2016 instead of aborting or returning < 1.3 m.
  out <- suppressWarnings(
    hd(20, "POPU.BAL", "AB", HDOM_species = 1, BA_species = 2000)
  )
  expect_identical(out$model_id, "huang2016")
  expect_gte(out$height, 1.3)

  # auger2016 requires optional MAP/elevation for BETU.PAP; omitting them falls back to fortin2009
  out_qc <- suppressWarnings(hd(
    20, "BETU.PAP", "QC",
    BA = 20, QMD = 15, bioclim_subdomain = "4est", physical_env = 2,
    potential_veg = "MS2", ecoregion = "4d", drainage = "mesic", MAT = 2,
    disturbance = "none"
  ))
  expect_identical(out_qc$model_id, "fortin2009")

  # fortin2009 sub-breast-height domain failure falls back cleanly (NA + warning when none left)
  expect_warning(
    out_low <- hd(
      1, "ABIE.BAL", "QC",
      BA = 0, QMD = 40, ecoregion = "6a", drainage = "hydric", MAT = -5,
      disturbance = "none"
    ),
    "no DBH"
  ) |> suppressWarnings()
  expect_true(is.na(out_low$height))
})

test_that("hd() respects stand_origin", {
  out <- hd(
    c(20, 20), "PICE.MAR", "QC",
    HDOM = 12, DDOM = 15, stand_origin = c("natural", "plantation")
  ) |> suppressWarnings()
  expect_identical(out$model_id, c(NA_character_, "auger2025_dominant"))

  # natural-stand fallback for plantation trees warns
  expect_warning(
    out <- hd(20, "PICE.MAR", "AB", stand_origin = "plantation"),
    "natural-stand model was used"
  )
  expect_identical(out$model_id, "huang2016")

  # plantation trees prefer plantation models but can fall back to natural ones
  out <- hd(20, "PICE.MAR", "ON", HDOM = 18, BA = 25, TPH = 1200,
    stand_origin = "plantation", pick_best = FALSE)[[1]]
  expect_identical(out$model_id[1], "sharma2016_plantation")
  expect_false("sharma2016_natural" %in% out$model_id[1:2])
})

test_that("hd() restricts BC models to coastal or interior trees", {
  out <- hd(c(30, 30, 30), "PSEU.MEN", "BC",
    bec_zone = c("CWH", "idf", NA), bc_region = c(NA, NA, "interior"))
  expect_identical(
    out$model_id,
    c("staudhammerlemay2000_dbh", "temesgen2004_m2", "temesgen2004_m2")
  )

  expect_warning(hd(30, "PSEU.MEN", "BC"), "only part of BC")
  # region inputs are ignored outside BC
  expect_no_warning(hd(20, "PICE.MAR", "AB", bec_zone = "CWH"))

  expect_error(hd(30, "PSEU.MEN", "BC", bec_zone = "XYZ"), "Unknown `bec_zone`")
  expect_error(hd(30, "PSEU.MEN", "BC", bc_region = "north"), "bc_region")
  expect_error(
    hd(30, "PSEU.MEN", "BC", bec_zone = "CWH", bc_region = "interior"),
    "disagree"
  )
})

test_that("hd() returns NA with a warning for uncovered trees (exact species match)", {
  expect_warning(
    out <- hd(c(20, 20, 20), c("PICE.MAR", "ACER.SAC", "BETU.PAP"), c("ON", "SK", "ON")),
    "2 trees"
  )
  expect_identical(is.na(out$height), c(FALSE, TRUE, TRUE))
})

test_that("hd(pick_best = FALSE) returns ordered candidates per tree", {
  all <- hd(c(20, 30), "PICE.MAR", "ON", HDOM = 18, BA = 25, TPH = 1200, pick_best = FALSE)
  best <- hd(c(20, 30), "PICE.MAR", "ON", HDOM = 18, BA = 25, TPH = 1200)
  expect_length(all, 2L)
  expect_identical(vapply(all, function(x) x$model_id[1], ""), best$model_id)
  expect_equal(vapply(all, function(x) x$height[1], 1), best$height)

  no_id <- hd(20, "PICE.MAR", "ON", pick_best = FALSE, keep_model_id = FALSE)
  expect_named(no_id[[1]], "height")
  expect_named(hd(20, "PICE.MAR", "ON", keep_model_id = FALSE), "height")
  expect_identical(
    hd(20, "PICE.MAR", "SK", pick_best = FALSE),
    list(tibble::tibble(height = numeric(), model_id = character()))
  )
})

test_that("hd() validates inputs and extra predictors upfront (#89)", {
  expect_error(hd(-1, "PICE.MAR", "ON"), ">= 0")
  expect_error(hd(20, "PICE.MAR", "ON", 25), "must be named")
  expect_error(hd(20, "PICE.MAR", "ON", ba = 25), "Unknown predictor")
  expect_error(hd(20, "PICE.MAR", "ON", stand_origin = "planted"), "stand_origin")
  expect_error(hd(20, "PICE.MAR", "ON", stand_origin = TRUE), "stand_origin")
  expect_error(hd(20, "PSEU.MEN", "BC", bc_region = TRUE), "bc_region")
  expect_error(hd(c(20, 25, 30), "PICE.MAR", c("ON", "QC")), "Incompatible")

  # Bad types, non-finite values, and negative/zero stand predictors error upfront
  expect_error(hd(20, "PICE.MAR", "ON", BA = "twenty"), "numeric")
  expect_error(hd(20, "PICE.MAR", "ON", BA = TRUE), "numeric")
  expect_no_error(hd(20, "PICE.MAR", "ON", BA = NA, ecoregion = NA))
  expect_error(hd(20, "PICE.MAR", "ON", BA = Inf), "finite")
  expect_error(hd(20, "PICE.MAR", "ON", HDOM = -5, BA = 25, TPH = 1200), "HDOM")
  expect_error(hd(20, "PICE.MAR", "ON", BA = -5), "BA")
  expect_error(hd(20, "PICE.MAR", "ON", BA = 0), "BA")
  expect_error(hd(20, "PICE.MAR", "ON", TPH = 0), "TPH")
  expect_error(hd(20, "PICE.GLA", "AB", HDOM_species = 0, BA_species = 25), "HDOM_species")
  expect_error(hd(20, "PICE.GLA", "AB", HDOM_species = 20, BA_species = -1), "BA_species")

  # BA = 0 is allowed on QC rows (merchantable BA >= 9.1 cm in fortin2009 / auger2016)
  expect_no_error(suppressWarnings(hd(
    25, "BETU.ALL", "QC",
    BA = 0, QMD = 20, ecoregion = "3a", drainage = "mesic", MAT = 2,
    disturbance = "none"
  )))

  # Invalid region / ecological classification codes error upfront instead of downgrading
  expect_error(hd(20, "PICE.MAR", "AB", natural_subregion = "not_a_region"), "natural_subregion")
  expect_error(hd(20, "PINU.BAN", "ON", ecoregion = "ZZ"), "ecoregion")
  expect_error(hd(20, "PINU.BAN", "ON", ecoregion = "4d"), "ecoregion")
  expect_error(hd(20, "PICE.MAR", "QC", ecoregion = "3E"), "ecoregion")
  expect_error(hd(20, "PICE.MAR", "AB", ecoregion = 3), "ecoregion.*character")
  expect_error(hd(20, "PICE.MAR", "AB", ecoregion = "ZZ"), "Invalid.*ecoregion")
  expect_error(hd(20, "PINU.BAN", "ON", forest_region = "ZZ"), "forest_region")
  expect_error(hd(20, "PICE.MAR", "QC", bioclim_subdomain = "ZZ"), "bioclim_subdomain")
  expect_error(hd(20, "PICE.MAR", "QC", drainage = "bog"), "drainage")
  expect_error(hd(20, "PICE.MAR", "QC", disturbance = "fire"), "disturbance")

  # Engine-level cross-predictor errors also propagate rather than downgrading
  expect_error(
    hd(40, "PSEU.MEN", "BC", bec_zone = "CWH", TPH = 500, DMAX = 30),
    "DMAX"
  )

  # A mixed inventory may carry Ontario or Quebec codes on rows outside those provinces.
  out <- hd(20, "PICE.MAR", "AB", ecoregion = c(" 3E ", "3a", NA))
  expect_identical(out$model_id, rep("huang2016", 3))
  expect_equal(out$height, rep(hd(20, "PICE.MAR", "AB")$height, 3))
})

test_that("hd() supports DBH = 0, NA inputs, and zero-length inputs (#90)", {
  out0 <- suppressWarnings(hd(0, "PICE.MAR", "ON"))
  expect_equal(out0$height, 1.3)

  # NA in DBH, species, or jurisdiction returns NA silently; NA stand_origin -> "natural"
  out_na <- hd(
    DBH = c(20, NA, 20, 20, 20),
    species = c("PICE.MAR", "PICE.MAR", NA, "PICE.MAR", "PICE.MAR"),
    jurisdiction = c("ON", "ON", "ON", NA, "ON"),
    stand_origin = c("natural", "natural", "natural", "natural", NA)
  )
  expect_identical(is.na(out_na$height), c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(is.na(out_na$model_id), c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(hd(NA, "PICE.MAR", "ON")$height, NA_real_)
  expect_identical(hd(20, NA, "ON")$height, NA_real_)
  expect_identical(hd(20, "PICE.MAR", NA)$height, NA_real_)
  expect_identical(
    hd(20, "PICE.MAR", factor("ON"), stand_origin = NA),
    hd(20, "PICE.MAR", "ON")
  )
  expect_identical(
    hd(20, "PSEU.MEN", "BC", bec_zone = "CWH", bc_region = NA),
    hd(20, "PSEU.MEN", "BC", bec_zone = "CWH")
  )

  expect_identical(
    hd(numeric(), character(), character()),
    tibble::tibble(height = numeric(), model_id = character())
  )
  expect_identical(
    hd(numeric(), "PICE.MAR", "ON", keep_model_id = FALSE),
    tibble::tibble(height = numeric())
  )
  expect_identical(
    hd(numeric(), "PICE.MAR", "ON", pick_best = FALSE),
    list()
  )
  expect_error(hd(c(10, 20), character(), "ON"), "Incompatible")
})

test_that("hd() extrapolation warnings use original rows in both return modes", {
  for (pick_best in c(TRUE, FALSE)) {
    warnings <- list()
    withCallingHandlers(
      hd(c(20, 200), c("PINU.BAN", "PICE.GLA"), c("ON", "AB"), pick_best = pick_best),
      CanadaForestAllometry_hd_out_of_range = function(w) {
        warnings[[w$fn]] <<- w$by_arg$DBH
        rlang::cnd_muffle(w)
      }
    )
    expect_identical(warnings$hd_huang2016, 2L)
    if (!pick_best) expect_identical(warnings$hd_huang1994, 2L)
  }
})

test_that("hd() drops warnings from failed candidates and counts retries once", {
  warnings <- list()
  out <- withCallingHandlers(
    hd(c(20, 20), "PINU.BAN", "QC",
      stand_origin = "plantation", HDOM = c(25, 20), DDOM = c(25, 70)
    ),
    CanadaForestAllometry_hd_out_of_range = function(w) {
      warnings[[length(warnings) + 1L]] <<- w$by_arg
      rlang::cnd_muffle(w)
    }
  )
  expect_identical(out$model_id, c("auger2025_dominant", "auger2025_dbh"))
  expect_identical(warnings, list(list(HDOM = 1L)))

  expect_no_warning(hd(
    20, c("ALNU.RUB", "PSEU.MEN"), "BC",
    bec_zone = "CWH", TPH = 3371, BA = 30.7, DMAX = 55
  ))
  expect_no_warning(out <- hd(
    20, "PSEU.MEN", "BC", bec_zone = "CWH", DMAX = 40, TPH = 1500, BA = 30
  ))
  expect_identical(out$model_id, "staudhammerlemay2000_density")
})

test_that("hd() propagates other warnings from a successful model", {
  local_mocked_bindings(
    hd_zhang2002 = function(DBH, ...) {
      warning("Model diagnostic")
      tibble::tibble(height = rep(12, length(DBH)))
    }
  )
  expect_warning(out <- hd(20, "PINU.BAN", "ON"), "Model diagnostic")
  expect_identical(out$height, 12)
})

test_that("hd() does not recycle an invalid number of engine results", {
  local_mocked_bindings(hd_zhang2002 = function(...) tibble::tibble(height = 12))
  expect_error(hd(c(20, 25), "PINU.BAN", "ON"), "unexpected number of heights")
})

test_that("hd() returns physical heights increasing with DBH and HDOM in calibrated ranges", {
  diameters <- hd(c(10, 20, 30, NA), "PICE.MAR", "ON", HDOM = 20, BA = 25, TPH = 1500)
  expect_true(all(diameters$height[1:3] >= 1.3))
  expect_true(all(diff(diameters$height[1:3]) > 0))
  expect_true(is.na(diameters$height[4]))

  stands <- hd(20, "PICE.MAR", "ON", HDOM = c(12, 18, 25), BA = 25, TPH = 1500)
  expect_true(all(diff(stands$height) > 0))
  expect_true(all(stands$model_id == "sharmaparton2007"))
})

test_that("hd() adjusts candidate precedence by calibration area and species", {
  ab <- hd(20, "PICE.MAR", "AB", HTOP = 15, BA = 20,
           natural_subregion = c("SA", "lf", NA, "11"))
  expect_identical(ab$model_id, c("huang2016", "huang2009_m11", "huang2016", "huang2009_m11"))

  on <- hd(20, c("LARI.LAR", "TSUG.CAN", "ACER.SAH"), "ON", HDOM = 16, BA = 25, TPH = 1500)
  expect_identical(on$model_id, c("eslamdoust2026_m4", "eslamdoust2026_m4", "eslamdoust2026_m5"))
  candidates <- hd(20, "TSUG.CAN", "ON", HDOM = 16, BA = 25, TPH = 1500,
                   pick_best = FALSE)[[1]]
  expect_identical(candidates$model_id, c("eslamdoust2026_m4", "eslamdoust2026_m5"))
})

test_that("hd() distinguishes plantation fallbacks and BC zone extrapolation", {
  expect_warning(
    on <- hd(20, "PINU.BAN", "ON", stand_origin = "plantation"),
    "natural-stand model was used"
  )
  expect_identical(on$model_id, "zhang2002_overall")
  expect_warning(
    bc <- hd(20, "PSEU.MEN", "BC", bec_zone = "CWH", stand_origin = "plantation"),
    "natural-stand model was used"
  )
  expect_identical(bc$model_id, "staudhammerlemay2000_dbh")

  expect_no_warning(hd(20, "PSEU.MEN", "BC", bec_zone = "idf"))
  for (pick_best in c(TRUE, FALSE)) {
    expect_warning(
      hd(20, "PSEU.MEN", "BC", bec_zone = c("idf", "ESSF"), pick_best = pick_best),
      "outside the IDF calibration zone.*\\n.*Rows: 2",
      class = "CanadaForestAllometry_hd_temesgen_extrapolation"
    )
  }
})

test_that("Rijal NLME remains explicitly callable but is not a dispatcher candidate", {
  args <- list(CSI = 15, CCF = 150, BAL = 10)
  out <- do.call(hd, c(list(20, "PICE.MAR", "NB", pick_best = FALSE), args))
  expect_identical(out[[1]]$model_id, "rijal2012_gnls")
  found <- find_hd_models("NB", "PICE.MAR", c("DBH", names(args)))
  expect_identical(found$model_id, "rijal2012_gnls")
  expect_identical(get_hd_model_info("rijal2012_nlme")$fixed_args, list(variant = "nlme"))
  direct <- do.call(hd_rijal2012, c(list(20, "PICE.MAR", variant = "nlme"), args))
  expect_true(is.finite(direct$height))
})
