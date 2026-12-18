# Generate comparison values for si_nigh2009.
#
# Model 1 (base) reproduces the Saskatchewan SAS reference macros SI_Nigh_2009 /
# HT_Nigh_2009. This grid records the R implementation's outputs for all three
# variants for regression comparison. The independent SAS-equation check for
# variant 1 is in test-si_nigh2009.R, not in this generated CSV.
# Reference to adapt: tmp/generate_si_nigh2002_comparison_values.R

library(CanadaForestAllometry)
library(dplyr)
library(tibble)

fn_name <- "si_nigh2009"
output_csv <- file.path("tmp", "si_nigh2009_comparison_values.csv")

# model1/model2 are global; model3 requires a zone. Encode as (model, zone).
combos <- rbind(
  data.frame(model = 1L, bec_zone = NA_character_),
  data.frame(model = 2L, bec_zone = NA_character_),
  data.frame(model = 3L, bec_zone = c("ICH", "IDF", "SBS"))
)

grid <- expand.grid(
  combo = seq_len(nrow(combos)),
  age = c(10, 25, 50, 80, 120),
  si = c(8, 14, 20, 26),
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
input_grid <- cbind(
  combos[grid$combo, , drop = FALSE],
  grid[, c("age", "si")]
) |>
  as_tibble() |>
  mutate(row_id = row_number(), .before = 1)

run_one <- function(i) {
  z <- input_grid$bec_zone[i]
  args <- list(
    age = input_grid$age[i],
    si = input_grid$si[i],
    variant = input_grid$model[i]
  )
  if (!is.na(z)) {
    args$bec_zone <- z
  }
  tryCatch(
    do.call(si_nigh2009, args) |>
      transmute(height = height, status = "ok", error_message = NA_character_),
    error = function(e) {
      tibble(
        height = NA_real_, status = "error",
        error_message = conditionMessage(e)
      )
    }
  )
}

out <- lapply(seq_len(nrow(input_grid)), run_one) |> bind_rows()
comparison_values <- bind_cols(input_grid, out)

dir.create(dirname(output_csv), showWarnings = FALSE, recursive = TRUE)
old <- getOption("digits")
options(digits = 17)
utils::write.csv(
  comparison_values, output_csv,
  row.names = FALSE, na = "", quote = TRUE, fileEncoding = "UTF-8"
)
options(digits = old)

cat("Wrote", nrow(comparison_values), "rows to", output_csv, "\n")
