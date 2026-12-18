test_that("annual increments match the independently compiled FVS-ON routine", {
  ref <- read.csv(
    test_path("fixtures", "hg_penner2010_fvs.csv"),
    na.strings = c("", "NA")
  )
  ref <- ref[!is.na(ref$species), ]
  actual <- hg_penner2010(
    ref$height, ref$si, ref$species, ref$BAL, ref$variant
  )$height_increment
  expect_true(all(abs(actual - ref$expected) < 1e-6))
})

test_that("origin, surrogate species and approved taxonomic mappings follow FVS", {
  predict <- function(species, variant = "natural") {
    hg_penner2010(5, 10, species, 0, variant)$height_increment
  }
  expect_equal(predict("PINU.SYL"), predict("PINU.BAN"))
  expect_equal(predict("PICE.ABI"), predict("PICE.GLA", "plantation"))
  expect_equal(predict("CARY.GLA"), predict("CARY.COR"))
  expect_equal(predict("SASS.ALB"), predict("ULMU.AME"))
  expect_equal(predict("SALI.SPP"), predict("SALI.NIG"))
  expect_equal(predict("GENC.SPP"), predict("JUNI.VIR"))
  expect_equal(
    predict("GENH.SPP", c("natural", "plantation")),
    rep(predict("ULMU.AME"), 2)
  )
  expect_equal(predict("BETU.ALL"), 0.6000)
  expect_equal(predict("QUER.RUB"), 0.4260)
  expect_gt(predict("PINU.RES", "plantation"), 0.3340)
  expect_equal(predict("THUJ.OCC", "natural"), predict("THUJ.OCC", "plantation"))
  expect_error(predict("SALI.BEB"), "not covered")
  expect_error(predict("CARY.GLA.ODO"), "not covered")
  expect_error(predict("CONIF"), class = "ctae_invalid_species_code")
})

test_that("height floor, exponent clipping and source growth caps are retained", {
  growth <- hg_penner2010(c(0, 0.01, 0.05), 10, "PINU.STR", 0, "natural")
  expect_equal(growth$height_increment, rep(growth$height_increment[1], 3))
  expect_equal(
    hg_penner2010(100, 0, "PINU.STR", 100, "natural")$height_increment,
    exp(-5)
  )
  expect_equal(
    hg_penner2010(10, 1000, "PICE.MAR", 0, "natural")$height_increment,
    0.3340
  )
})

test_that("inputs recycle, normalize, and work in mutate", {
  trees <- tibble::tibble(
    height = c(3, 5, 8), si = 10, species = "pinu.str",
    BAL = c(0, 10, 20), variant = c("natural", "plantation", "natural")
  )
  out <- dplyr::mutate(
    trees, hg_penner2010(height, si, species, BAL, variant)
  )
  each <- vapply(seq_len(nrow(trees)), function(i) {
    with(trees[i, ], hg_penner2010(height, si, species, BAL, variant))$height_increment
  }, numeric(1))
  expect_equal(out$height_increment, each)
  expect_identical(
    names(hg_penner2010(5, 10, "PINUSTR", 0, "natural")),
    "height_increment"
  )
  expect_equal(
    hg_penner2010(5, 10, factor("PINU.STR"), 0, factor("natural")),
    hg_penner2010(5, 10, "PINU.STR", 0, "natural")
  )
  expect_error(
    hg_penner2010(1:3, 10, "PINU.STR", 0, c("natural", "plantation")),
    "Incompatible input lengths"
  )
})

test_that("missing values propagate even through zero-coefficient predictors", {
  out <- hg_penner2010(
    c(NA_real_, 5, 5, 5, 5, 5), c(10, NA_real_, 10, 10, 10, 10),
    c("TSUG.CAN", "TSUG.CAN", NA, "TSUG.CAN", "TSUG.CAN", "TSUG.CAN"),
    c(0, 0, 0, NA_real_, 0, 0),
    c("natural", "natural", "natural", "natural", NA, "natural")
  )
  expect_identical(is.na(out$height_increment), c(rep(TRUE, 5), FALSE))
  expect_true(is.na(hg_penner2010(5, 10, "PINU.STR", 0, NA)$height_increment))
  expect_true(is.na(hg_penner2010(5, 10, NA, 0, "natural")$height_increment))
})

test_that("empty inputs obey compatible zero-length recycling", {
  expect_identical(
    hg_penner2010(numeric(), 10, "PINU.STR", 0, "natural"),
    tibble::tibble(height_increment = numeric())
  )
  expect_identical(
    hg_penner2010(5, 10, character(), 0, "natural"),
    tibble::tibble(height_increment = numeric())
  )
  expect_error(
    hg_penner2010(numeric(), 1:2, "PINU.STR", 0, "natural"),
    "Incompatible input lengths"
  )
})

test_that("invalid inputs and missing origin fail explicitly", {
  expect_error(hg_penner2010(5, 10, "PINU.STR", 0), "variant")
  expect_error(hg_penner2010(5, 10, "PINU.STR", 0, "planted"), "variant")
  expect_error(hg_penner2010(5, 10, "PINU.STR", 0, 1), "variant")
  expect_error(hg_penner2010(5, 10, 1, 0, "natural"), "character")
  expect_error(hg_penner2010(5, 10, matrix("PINU.STR"), 0, "natural"), "species.*vector")
  expect_error(hg_penner2010(5, 10, "PINU.STR", 0, matrix("natural")), "variant.*vector")
  expect_error(hg_penner2010(5, 10, "UNKN.SPP", 0, "natural"), "not covered")
  expect_error(hg_penner2010("5", 10, "PINU.STR", 0, "natural"), "numeric")
  expect_error(hg_penner2010(-1, 10, "PINU.STR", 0, "natural"), "height")
  expect_error(hg_penner2010(5, -1, "PINU.STR", 0, "natural"), "si")
  expect_error(hg_penner2010(5, 10, "PINU.STR", -1, "natural"), "BAL")
  expect_error(hg_penner2010(Inf, 10, "PINU.STR", 0, "natural"), "finite")
  expect_error(hg_penner2010(5, Inf, "PINU.STR", 0, "natural"), "finite")
  expect_error(hg_penner2010(5, 10, "PINU.STR", Inf, "natural"), "finite")
})
