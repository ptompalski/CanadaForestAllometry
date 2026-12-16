test_that("Flade taxon fits use the published coefficients and LLRC correction", {
  shrub <- agb_flade2020(
    0.8,
    c(
      "alnuspp",
      "BETU.SPP",
      "Dasiphora fruticosa",
      "SALI.SPP",
      " Shepherdia canadensis "
    ),
    plant_group = "shrub"
  )
  expect_named(shrub, "agb_total")
  expect_s3_class(shrub, "tbl_df")
  expect_equal(
    shrub$agb_total,
    c(199.5371, 282.5908, 250.1348, 217.6743, 199.1384) *
      0.8^c(0.9065, 0.7678, 0.7211, 0.8522, 0.7457) *
      c(1.1764, 1.166, 1.1573, 1.1191, 1.0908) /
      1000
  )

  tree <- agb_flade2020(
    c(1, 2, 3, 4, 5, 6, 7),
    c(
      "BETU.PAP",
      "PICE.GLA",
      "PICEMAR",
      "POPU.BAL",
      "POPU.TRE",
      "PICE.SPP",
      "hardwood"
    ),
    plant_group = "tree",
    variant = "nls"
  )
  expect_equal(
    tree$agb_total,
    c(61.6474, 95.3486, 96.4484, 63.1474, 53.9702, 95.9904, 56.0728) *
      (1:7)^c(1.4718, 1.1745, 1.1711, 1.2899, 1.3612, 1.1724, 1.4360) /
      1000
  )
  expect_equal(
    agb_flade2020(c(1, 5), "PICE.MAR", plant_group = "tree")$agb_total,
    141.5991 * c(1, 5)^0.8995 * 1.0944 / 1000
  )
})

test_that("Flade local and multispecies pools are distinct", {
  expect_equal(
    agb_flade2020(2, plant_group = "shrub", ecozone = "Taiga Plains")$agb_total,
    228.6060 * 2^0.7806 * 1.1668 / 1000
  )
  expect_equal(
    agb_flade2020(
      2,
      plant_group = "shrub",
      ecozone = "Taiga Shield",
      variant = "nls"
    )$agb_total,
    270.6400 * 2^0.7620 / 1000
  )
  expect_equal(
    agb_flade2020(2, plant_group = "shrub")$agb_total,
    233.2241 * 2^0.8291 * 1.1668 / 1000
  )
  expect_equal(
    agb_flade2020(pi, plant_group = "tree")$agb_total,
    75.1886 * pi^1.1360 * 1.1352 / 1000
  )
  expect_equal(
    agb_flade2020(pi, plant_group = "combined")$agb_total,
    94.9167 * pi^1.0840 * 1.1773 / 1000
  )
  expect_equal(
    agb_flade2020(pi, plant_group = "combined", variant = "nls")$agb_total,
    128.8020 * pi^0.9790 / 1000
  )
})

test_that("Flade alternative predictors reproduce the pooled NLS equations", {
  group <- c("shrub", "shrub", "shrub", "tree", "tree", "combined")
  predictor <- c(
    "stem_length",
    "max_basal_diameter",
    "basal_area",
    "stem_length",
    "diameter_at_0_3m",
    "stem_length"
  )
  y <- mapply(
    function(g, p) {
      agb_flade2020(
        2,
        plant_group = g,
        predictor = p,
        variant = "nls"
      )$agb_total
    },
    group,
    predictor,
    USE.NAMES = FALSE
  )
  expect_equal(
    y,
    c(192.186, 203.796, 177.614, 45.8224, 59.0721, 142.299) *
      2^c(1.530, 1.486, 0.723, 2.380, 2.479, 1.447) /
      1000
  )

  # The two rounded pooled NLS curves in Table 5 describe the same measurement.
  d <- c(1, 2, 4)
  area <- agb_flade2020(
    pi * (d / 2)^2,
    plant_group = "tree",
    variant = "nls"
  )$agb_total
  diameter <- agb_flade2020(
    d,
    plant_group = "tree",
    predictor = "diameter_at_0_3m",
    variant = "nls"
  )$agb_total
  expect_true(all(abs(area / diameter - 1) < 0.002))
})

test_that("Flade and Lambert-Ung give plausible small black spruce biomass", {
  # Constructed dimensions within Flade Table S2 ranges; not a fidelity benchmark.
  d <- c(1.6, 3.0, 4.9)
  species <- "PICE.MAR"
  national <- agb_lambert_ung(
    c(0.8, 2.0, 3.3),
    c(1.6, 2.5, 3.5),
    species
  )$Btotal
  for (fit in c("llrc", "nls")) {
    flade <- agb_flade2020(
      pi * (d / 2)^2,
      species,
      "tree",
      variant = fit
    )$agb_total
    ratio <- flade / national
    expect_true(all(diff(flade) > 0) && all(diff(national) > 0))
    expect_true(all(ratio > 1 / 3 & ratio < 3))
  }
})

test_that("Flade rejects incompatible fits and ambiguous or invalid inputs", {
  tree <- function(x, species = NULL, ...) {
    agb_flade2020(x, species, "tree", ...)
  }
  expect_error(tree(0), "measurement.*> 0")
  expect_error(tree(Inf), "measurement.*finite")
  expect_error(tree(NA_real_), "measurement.*NA")
  expect_error(tree(matrix(1)), "measurement.*vector")
  expect_error(tree(1, 1), "species.*character vector")
  expect_error(tree(1, NA_character_), "species.*NA")
  expect_error(tree(1, "PINU.BAN"), "Invalid: PINU.BAN")
  expect_error(
    tree(1:3, c("PICE.GLA", "PICE.MAR")),
    "Incompatible input lengths"
  )
  expect_error(tree(1e250, variant = "nls"), "positive, finite biomass")
  expect_error(tree(1, predictor = "shrub_volume"), "predictor")
  expect_error(tree(1, predictor = "stem_length"), "only.*nls")
  expect_error(tree(1, variant = "llr"), "variant")
  expect_error(tree(1, ecozone = "Taiga Plains"), "ecozone.*shrub")
  expect_error(
    tree(1, "PICE.GLA", predictor = "stem_length", variant = "nls"),
    "pooled"
  )
  expect_error(agb_flade2020(1, "PICE.MAR", "combined"), "pooled")
  expect_error(agb_flade2020(1, plant_group = "other"), "plant_group")
  expect_error(
    agb_flade2020(1, "ALNU.SPP", "shrub", ecozone = "Taiga Plains"),
    "either"
  )
  expect_error(
    agb_flade2020(1, plant_group = "shrub", ecozone = "Boreal Plains"),
    "ecozone"
  )
  expect_error(
    agb_flade2020(
      1,
      plant_group = "shrub",
      predictor = "stem_length",
      ecozone = "Taiga Plains",
      variant = "nls"
    ),
    "ecozone.*shrub"
  )
  expect_identical(tree(numeric(), "PICE.GLA")$agb_total, numeric())
  expect_identical(tree(1, character())$agb_total, numeric())
})
test_that("Flade accepts shared ecozone identifiers for regional shrub fits", {
  expected <- agb_flade2020(2, plant_group = "shrub", ecozone = "Taiga Plains")
  for (zone in list(4, "4", "TP", "Taïga des plaines")) {
    expect_equal(agb_flade2020(2, plant_group = "shrub", ecozone = zone), expected)
  }
  expect_identical(
    agb_flade2020(2, plant_group = "shrub", ecozone = "TS"),
    agb_flade2020(2, plant_group = "shrub", ecozone = 5)
  )
  species <- c("ALNU.SPP", "Dasiphora fruticosa")
  expect_identical(
    agb_flade2020(2, factor(species), plant_group = "shrub"),
    agb_flade2020(2, species, plant_group = "shrub")
  )
})

test_that("Flade selects regional shrub fits row by row inside mutate", {
  shrubs <- tibble::tibble(
    volume = c(1, 2, 3),
    zone = c("TP", "5", "Taiga Plains")
  )
  out <- dplyr::mutate(
    shrubs,
    agb = agb_flade2020(volume, plant_group = "shrub", ecozone = zone)
  )
  expect_equal(out$agb$agb_total, c(
    agb_flade2020(1, plant_group = "shrub", ecozone = 4)$agb_total,
    agb_flade2020(2, plant_group = "shrub", ecozone = 5)$agb_total,
    agb_flade2020(3, plant_group = "shrub", ecozone = 4)$agb_total
  ))
  expect_equal(
    agb_flade2020(2, plant_group = "shrub", ecozone = c(4, 5))$agb_total,
    c(
      agb_flade2020(2, plant_group = "shrub", ecozone = 4)$agb_total,
      agb_flade2020(2, plant_group = "shrub", ecozone = 5)$agb_total
    )
  )
  expect_identical(
    agb_flade2020(2, plant_group = "shrub", ecozone = integer())$agb_total,
    numeric()
  )
  expect_error(
    agb_flade2020(1:3, plant_group = "shrub", ecozone = c(4, 5)),
    "ecozone.*length 1 or 3"
  )
  expect_error(
    agb_flade2020(2, plant_group = "shrub", ecozone = c("TP", "Boreal Plains")),
    "No regional shrub-volume fit.*Boreal Plains"
  )
})
