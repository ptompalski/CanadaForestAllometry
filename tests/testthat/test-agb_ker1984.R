test_that("Ker 1984 reproduces Appendix I for all fitted groups", {
  ref <- utils::read.csv(test_path("fixtures", "ker1984-appendix-i.csv"))
  for (variant in c("dbh", "dbh_height")) {
    for (basis in c("oven_dry", "fresh")) {
      x <- ref[ref$variant == variant & ref$weight_basis == basis, ]
      out <- agb_ker1984(
        x$DBH,
        if (variant == "dbh_height") x$height,
        x$species,
        variant,
        basis
      )
      expect_s3_class(out, "tbl_df")
      expect_named(out, c(
        "agb_stem_wood", "agb_stem_bark", "agb_stem", "agb_branches",
        "agb_foliage", "agb_crown", "agb_total"
      ))
      for (component in names(out)) {
        expect_equal(out[[component]], x[[component]], tolerance = 5e-6)
      }
    }
  }
})

test_that("Ker 1984 selects by height and recycles species and tree measurements", {
  species <- c("PICE.RUB", "picemar")
  out <- agb_ker1984(20, 13, species)

  expect_equal(out[1, ], out[2, ])
  expect_equal(out, agb_ker1984(rep(20, 2), 13, species, variant = "dbh_height"))
  expect_false(isTRUE(all.equal(out, agb_ker1984(20, species = species))))
  expect_equal(agb_ker1984(numeric(), species = species[1]), out[0, ])
  expect_equal(agb_ker1984(20, numeric(), species[1]), out[0, ])
  expect_equal(agb_ker1984(20, species = character()), out[0, ])
})

test_that("Ker 1984 rejects invalid inputs and nonrepresentable fits", {
  expect_error(agb_ker1984(0, species = "ABIE.BAL"), "DBH.*> 0")
  expect_error(agb_ker1984(matrix(10), species = "ABIE.BAL"), "must be vectors")
  expect_error(agb_ker1984(10, species = 1), "species.*character")
  expect_error(agb_ker1984(10, species = "PICE.SPP"), "Invalid: PICE.SPP")
  expect_error(agb_ker1984(10, 1.29, "ABIE.BAL"), "height.*>= 1.3")
  expect_error(agb_ker1984(10, species = "ABIE.BAL", variant = "dbh_height"), "height")
  expect_error(agb_ker1984(10, 9, "ABIE.BAL", variant = "dbh"), "does not use")
  expect_error(agb_ker1984(1:3, 5:6, "ABIE.BAL"), "Incompatible input lengths")
  expect_error(agb_ker1984(10, species = "ABIE.BAL", weight_basis = "green"), "weight_basis")
  expect_error(agb_ker1984(1e200, species = "ABIE.BAL"), "positive, finite")
})

test_that("Ker 1984 accepts breast height and factor species in inferred fits", {
  expect_warning(
    inferred <- agb_ker1984(10, 1.3, factor("ABIE.BAL")),
    class = "CanadaForestAllometry_agb_nonphysical_prediction"
  )
  expect_warning(
    explicit <- agb_ker1984(10, 1.3, "ABIE.BAL", variant = "dbh_height"),
    class = "CanadaForestAllometry_agb_nonphysical_prediction"
  )
  expect_identical(inferred, explicit)
})

test_that("Ker 1984 does not clamp nonphysical component predictions", {
  expect_warning(
    out <- agb_ker1984(30, 2, "PICE.GLA", weight_basis = "fresh"),
    class = "CanadaForestAllometry_agb_nonphysical_prediction"
  )
  expect_equal(out$agb_total, 0.2367 * 30^2.0464 * 2^0.3205)
})
