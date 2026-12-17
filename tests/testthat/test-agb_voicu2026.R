test_that("Voicu returns additive biomass components and recycles by tree", {
  out <- agb_voicu2026(2, species = "picemar", ecozone = c("BP", "TP", "BP+TP"))
  expect_s3_class(out, "tbl_df")
  expect_named(out, c("agb_stem_wood", "agb_stem_bark", "agb_branches", "agb_foliage", "agb_total"))
  expect_equal(
    out$agb_stem_wood,
    c(0.072154 * 2^2.223913, 0.069451 * 2^2.21091, 0.073357 * 2^2.185561)
  )
  expect_equal(out$agb_total, rowSums(out[1:4]))
  expect_equal(
    agb_voicu2026(BD = 2, ecozone = c("BP", "TP", "BP+TP"), variant = "bd")$agb_stem_bark,
    c(0.008109 * 2^2.294431, 0.004045 * 2^2.607812, 0.005157 * 2^2.510758)
  )
  expect_equal(
    agb_voicu2026(BD = c(1, 2), height = 0.8, variant = "bd_height")$agb_stem_wood,
    0.024534 * c(1, 2)^1.303152 * 0.8^1.345007
  )
  expect_equal(
    agb_voicu2026(2, height = c(2, 3), variant = "dbh_height")$agb_foliage,
    0.081865 * 2^0.320401 * c(2, 3)^1.065333
  )
  expect_equal(agb_voicu2026(numeric()), out[0, ])
  expect_equal(agb_voicu2026(2, ecozone = character()), out[0, ])
})

test_that("Voicu rejects unavailable fits and invalid predictors", {
  expect_error(agb_voicu2026(), "DBH.*NULL")
  expect_error(agb_voicu2026(2, BD = 3), "either.*DBH.*BD")
  expect_error(agb_voicu2026(2, height = 3, variant = "dbh"), "does not use.*height")
  expect_error(agb_voicu2026(2, variant = "dbh_height"), "height.*NULL")
  expect_error(agb_voicu2026(2, height = 1, variant = "dbh_height"), "height.*>= 1.3")
  expect_error(agb_voicu2026(2, height = 3, ecozone = "TP", variant = "dbh_height"), "Valid choices: BP\\+TP")
  expect_error(agb_voicu2026(2, species = "PICE.GLA"), "Invalid: PICE.GLA")
  expect_error(agb_voicu2026(2, ecozone = "XX"), class = "ctae_unknown_ecozone")
  expect_error(agb_voicu2026(2, ecozone = "Taiga Shield"), "Valid choices:")
  expect_error(agb_voicu2026(0), "DBH.*> 0")
  expect_error(agb_voicu2026(BD = Inf, variant = "bd"), "BD.*finite")
  expect_error(agb_voicu2026(1:3, ecozone = c("BP", "TP")), "Incompatible input lengths")
  expect_error(agb_voicu2026(1e200), "positive, finite biomass")
})

test_that("Voicu infers the diameter basis and whether to use height", {
  expect_identical(agb_voicu2026(2, 3), agb_voicu2026(2, 3, variant = "dbh_height"))
  expect_identical(agb_voicu2026(BD = 2), agb_voicu2026(BD = 2, variant = "bd"))
  expect_identical(
    agb_voicu2026(BD = 2, height = 1),
    agb_voicu2026(BD = 2, height = 1, variant = "bd_height")
  )
})

test_that("Voicu accepts shared ecozone identifiers without changing pooled fits", {
  expect_equal(
    agb_voicu2026(2, ecozone = c(9, " taiga plains ", "bp + tp")),
    agb_voicu2026(2, ecozone = c("BP", "TP", "BP+TP"))
  )
  expect_equal(
    agb_voicu2026(2, height = 2, ecozone = "bp + tp", variant = "dbh_height"),
    agb_voicu2026(2, height = 2, variant = "dbh_height")
  )
})

test_that("Voicu DBH-only biomass agrees with Figure 2B within graphical tolerance", {
  # Read from the green BP and solid cyan pooled curves (p. 10).
  agb <- agb_voicu2026(7.5, ecozone = c("BP", "BP+TP"))$agb_total
  expect_true(all(abs(agb - c(11.4, 10.5)) <= 0.3))
  # The blue TP curve is distinguishable from the pooled curve at 9.5 cm.
  expect_warning(
    tp <- agb_voicu2026(9.5, ecozone = "TP"),
    class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_lt(abs(tp$agb_total - 16.9), 0.3)
})

test_that("Voicu warns once for extrapolation and remains plausible against national fits", {
  expect_warning(
    outside <- agb_voicu2026(BD = c(0.5, 2, 13), height = c(0.3, 8, 2), variant = "bd_height"),
    "3 rows outside",
    class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_gt(outside$agb_total[3], agb_voicu2026(BD = 12.3, height = 2, variant = "bd_height")$agb_total)

  DBH <- c(2, 4, 6, 7.5)
  height <- c(2.5, 4, 5.5, 6.5)
  for (variant in c("dbh", "dbh_height")) {
    h <- if (variant == "dbh_height") height else NULL
    voicu <- agb_voicu2026(DBH, height = h, variant = variant)$agb_total
    national <- agb_lambert_ung(
      DBH, height = if (is.null(h)) NA_real_ else h,
      species = "PICE.MAR", variant = variant
    )$Btotal
    expect_true(all(diff(voicu) > 0))
    expect_true(all(voicu / national > 0.5 & voicu / national < 2))
  }
})
