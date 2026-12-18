# Generate comparison values for hd_auger2025 (Auger, DeBlois & Lambert 2025,
# Avis technique SSS-10, doi:10.82204/dcwg-5v65).
#
# Validation tier: plausibility only. The source publishes no worked example
# or table of predicted heights (no fidelity benchmark), and no external
# implementation of the SSS-10 height-diameter coefficients was found.
#
# Output (tmp/hd_auger2025_comparison_values.csv):
#   - "tableau1_means": predictions of the three variants at the Tableau 1
#     (p. 4) calibration means, against the observed mean height.
#   - "grid": self-generated regression grid (all variants, both species);
#     used as regression values, NOT as fidelity evidence.
#   - "cross_model": the same plantation-like scenario evaluated with the
#     other implemented hd_ models covering PICE.MAR / PINU.BAN
#     (hd_auger2016 natural Quebec stands, hd_huang2016 Alberta,
#     hd_sharmaparton2007 northern Ontario).

library(CanadaForestAllometry)
library(dplyr)
library(tibble)
library(tidyr)

output_csv <- file.path("tmp", "hd_auger2025_comparison_values.csv")
options(CanadaForestAllometry.quiet = TRUE)
q <- function(expr) suppressMessages(suppressWarnings(expr))

# --- Tableau 1 means ----------------------------------------------------------
means <- tribble(
  ~species, ~DBH, ~mean_DBH, ~HDOM, ~dominant_DBH, ~expected,
  "PINU.BAN", 9.3, 7.3, 8.0, 10.2, 7.4,
  "PICE.MAR", 6.9, 5.4, 6.3, 8.1, 5.4
)
tab1 <- bind_rows(lapply(seq_len(nrow(means)), function(i) {
  r <- means[i, ]
  tibble(
    source = "tableau1_means",
    species = r$species, DBH = r$DBH,
    variant = c("dbh", "plot_mean_dbh", "dominant"),
    mean_DBH = c(NA, r$mean_DBH, NA),
    HDOM = c(NA, NA, r$HDOM), dominant_DBH = c(NA, NA, r$dominant_DBH),
    expected = r$expected,
    height_pred = c(
      q(hd_auger2025(r$DBH, r$species)$height),
      q(hd_auger2025(r$DBH, r$species, "plot_mean_dbh", DMEAN = r$mean_DBH)$height),
      q(hd_auger2025(r$DBH, r$species, "dominant", HDOM = r$HDOM, DDOM = r$dominant_DBH)$height)
    )
  )
}))

# --- regression grid -------------------------------------------------------------
pred_grid <- function(species, DBH, variant, mean_DBH = NA, HDOM = NA, dominant_DBH = NA) {
  args <- list(DBH = DBH, species = species, variant = variant)
  if (variant == "plot_mean_dbh") args$DMEAN <- mean_DBH
  if (variant == "dominant") {
    args$HDOM <- HDOM
    args$DDOM <- dominant_DBH
  }
  q(do.call(hd_auger2025, args)$height)
}
grid <- bind_rows(
  expand_grid(species = c("PICE.MAR", "PINU.BAN"), DBH = c(1, 5, 10, 15, 20, 25),
              variant = "dbh"),
  expand_grid(species = c("PICE.MAR", "PINU.BAN"), DBH = c(1, 5, 10, 15, 20, 25),
              variant = "plot_mean_dbh", mean_DBH = c(3, 8, 15)),
  expand_grid(species = c("PICE.MAR", "PINU.BAN"), DBH = c(1, 5, 10, 15, 20, 25),
              variant = "dominant", HDOM = c(4, 10, 16), dominant_DBH = c(6, 14, 20))
) |>
  rowwise() |>
  mutate(height_pred = pred_grid(species, DBH, variant, mean_DBH, HDOM, dominant_DBH)) |>
  ungroup() |>
  mutate(source = "grid")

# --- cross-model comparison ---------------------------------------------------
# Plantation-like stand: HDOM 12 m, dominant DBH 14 cm, mean DBH 11 cm,
# QMD 12 cm, BA 20 m2/ha, 2000 stems/ha. Auger 2016 extra predictors set to
# a typical boreal Quebec site (SDOM 5ouest, MP 2, VP RS2, TMOY 1, PTOT 900,
# no disturbance).
scn <- list(HDOM = 12, dominant_DBH = 14, mean_DBH = 11, QMD = 12, BA = 20, TPH = 2000)
d <- c(2, 5, 8, 11, 14, 17, 20, 25)
cross <- bind_rows(lapply(c("PICE.MAR", "PINU.BAN"), function(sp) {
  a16 <- if (sp == "PICE.MAR") {
    q(hd_auger2016(d, sp, BA = scn$BA, QMD = scn$QMD, bioclim_subdomain = "5ouest", physical_env = "2",
                   potential_veg = "RS2", MAT = 1, MAP = 900, disturbance = "aucune")$height)
  } else {
    q(hd_auger2016(d, sp, BA = scn$BA, QMD = scn$QMD, bioclim_subdomain = "5ouest", physical_env = "2",
                   disturbance = "aucune")$height)
  }
  tibble(
    source = "cross_model", species = sp, DBH = d,
    auger2025_dbh = q(hd_auger2025(d, sp)$height),
    auger2025_plot_mean_dbh = q(hd_auger2025(d, sp, "plot_mean_dbh", DMEAN = scn$mean_DBH)$height),
    auger2025_dominant = q(hd_auger2025(d, sp, "dominant", HDOM = scn$HDOM,
                                        DDOM = scn$dominant_DBH)$height),
    auger2016 = a16,
    huang2016 = q(hd_huang2016(d, sp)$height),
    sharmaparton2007 = q(hd_sharmaparton2007(d, sp, scn$HDOM, scn$BA, scn$TPH)$height)
  )
})) |>
  pivot_longer(-c(source, species, DBH), names_to = "model", values_to = "height_pred")

out <- bind_rows(tab1, grid, cross) |>
  relocate(source, model, species, variant, DBH, mean_DBH, HDOM, dominant_DBH,
           expected, height_pred)
write.csv(out, output_csv, row.names = FALSE)

print(tab1, n = Inf)
print(
  cross |> pivot_wider(names_from = model, values_from = height_pred) |>
    mutate(across(where(is.numeric), \(x) round(x, 2))),
  n = Inf, width = Inf
)
