test_that("Marshall-Wang applies the four published equation sets", {
  # Direct evaluations of sections 3.2-3.5 at DBH 20, height 15, and width 3.
  expected <- list(
    psp = c(85.6985, 22.4191, 2.9567, 10.1029, 4.3148, 1.3084, 13.0927, 126.5512),
    dbh_height = c(85.8520, 22.8241, 9.4260, 11.6144, 4.2944, 1.29510, 21.3756, 125.6490),
    additive = c(99.7156, 23.8843, 26.4258, 13.6230, 4.7649, 1.4965, 40.0488, 169.9101),
    no_intercept = c(85.1160, 20.3760, 22.7280, 11.6007, 4.2024, 1.3048, 28.0620, 136.8120)
  )
  for (variant in names(expected)) {
    out <- agb_marshallwang1995(
      20, 15, variant = variant, crown_width = if (variant == "psp") 3
    )
    expect_s3_class(out, "tbl_df")
    expect_named(out, paste0("agb_", c(
      "stem_wood", "stem_bark", "branches", "foliage", "stump_wood",
      "stump_bark", "crown", "total"
    )))
    expect_equal(unlist(out, use.names = FALSE), expected[[variant]])
  }
})

test_that("Marshall-Wang recycles row inputs, including compact species codes", {
  out <- agb_marshallwang1995(
    c(20, 25), 15, c("pseumengla", "PSEU.MEN.GLA"), crown_width = c(3, 4),
    variant = "psp"
  )
  expect_equal(out, rbind(
    agb_marshallwang1995(20, 15, crown_width = 3, variant = "psp"),
    agb_marshallwang1995(25, 15, crown_width = 4, variant = "psp")
  ))
  expect_equal(agb_marshallwang1995(numeric(), 15), out[0, ])
  expect_equal(
    agb_marshallwang1995(20, 15, crown_width = numeric(), variant = "psp"),
    out[0, ]
  )
})

test_that("Marshall-Wang rejects unsupported predictors and incompatible inputs", {
  expect_error(agb_marshallwang1995(20, 15, variant = "other"), "variant")
  expect_error(agb_marshallwang1995(20, 15, variant = "psp"), "crown_width.*NULL")
  expect_error(agb_marshallwang1995(20, 15, crown_width = 3), "does not use.*crown_width")
  expect_error(agb_marshallwang1995(20, 15, matrix("PSEU.MEN.GLA")), "must be vectors")
  expect_error(agb_marshallwang1995(20, 15, 123), "species.*character vector")
  expect_error(agb_marshallwang1995(20, 15, "PSEU.MEN.MEN"), "Invalid: PSEU.MEN.MEN")
  expect_error(agb_marshallwang1995(0, 15), "DBH.*> 0")
  expect_error(agb_marshallwang1995(20, 1), "height.*>= 1.3")
  expect_error(agb_marshallwang1995(20, 15, crown_width = -1, variant = "psp"), "crown_width.*> 0")
  expect_error(agb_marshallwang1995(c(20, 21, 22), c(15, 16)), "Incompatible input lengths")
  expect_error(agb_marshallwang1995(1e200, 15), "finite biomass")
})

test_that("Marshall-Wang flags extrapolation and retains negative fitted values", {
  expect_identical(
    agb_marshallwang1995(20, 15, factor("PSEUMENGLA")),
    agb_marshallwang1995(20, 15)
  )
  expect_warning(
    agb_marshallwang1995(c(4, 20, 54), c(5, 15, 30), variant = "no_intercept"),
    "2 rows outside", class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_warning(
    agb_marshallwang1995(20, 15, crown_width = 8, variant = "psp"),
    "1 row outside", class = "CanadaForestAllometry_agb_out_of_range"
  )
  expect_warning(
    small <- agb_marshallwang1995(6.7, 5.8, crown_width = 2.325, variant = "psp"),
    class = "CanadaForestAllometry_agb_nonphysical_prediction"
  )
  expect_equal(small$agb_branches, -56.0638 + 6.9452 * 5.8 + 11.8575 * 2.325 -
    0.4891 * 6.7 * 5.8 + 0.0110 * 6.7^2 * 5.8)
  expect_lt(small$agb_branches, 0)
})

test_that("Marshall-Wang total AGB has plausible scale against Lambert-Ung", {
  DBH <- c(22.4, 35.1, 53.7)
  height <- c(17.4, 25.3, 31.1)
  national <- agb_lambert_ung(DBH, height, "PSEU.MEN", variant = "dbh_height")$Btotal
  for (variant in c("dbh_height", "psp", "additive", "no_intercept")) {
    total <- agb_marshallwang1995(
      DBH, height, variant = variant,
      crown_width = if (variant == "psp") c(4.35, 4.65, 7.95)
    )$agb_total
    expect_true(all(diff(total) > 0))
    expect_true(all(total / national > 0.5 & total / national < 2))
  }
})
