# One row per fit, from the stored comparison tables (agent_notes/count_options.md
# "Summary and recommendation"). Run after 02_compare.R, 03_count_zeta0.R and
# 04_inferred_check.R on the same fits.
#
# Usage, from the project root:
#   Rscript extras/count_options/05_summary_table.R <out_dir> <fit_id> ...
# The first fit id is the reference (M0). Writes <out_dir>/tables/summary_all_fits.csv
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
fit_ids <- args[-1]
ref <- fit_ids[1]
tab_dir <- file.path(out_dir, "tables")
focal <- c("arabiensis", "funestus", "gambiae")

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
})
rd <- function(name) read.csv(file.path(tab_dir, paste0(name, ".csv")))

# fit minutes from the queue's status files. In 20261126, M4's status says
# failed: its script was edited while it ran and failed after the fit was
# saved (64 min). A fit without a status file (the production fit used as
# the full-length reference) takes its minutes from the fit's timing.
fit_minutes <- function(id){
  f <- file.path(out_dir, "runs/status", paste0("fit_", id, ".status"))
  if (!file.exists(f)) {
    m <- readRDS(file.path(out_dir, "fits", paste0(id, ".rds")))$timing$minutes
    return(if (is.null(m)) NA_real_ else m)
  }
  s <- readLines(f)
  start <- as.POSIXct(sub("start ", "", grep("^start", s, value = TRUE)[1]))
  if (id == "M4" && basename(normalizePath(out_dir)) == "20261126") {
    return(64)
  }
  end <- as.POSIXct(sub("end ", "", grep("^end", s, value = TRUE)[1]))
  as.numeric(
    difftime(
      end,
      start,
      units = "mins"
    )
  )
}

elpd <- rd("elpd_diff_vs_M0")
elpd_col <- function(sub, name){
  elpd |>
    filter(subset == sub) |>
    transmute(
      fit,
      !!name := sprintf("%+.0f (%.0f)", elpd_diff, se)
    )
}

# elpd at reported positives and zeros, by data type, against the reference
rows <- bind_rows(
  lapply(
    fit_ids,
    function(id){
      readRDS(file.path(out_dir, "fits", paste0(id, "_score.rds")))$rows |>
        filter(data_type %in% c("count", "pa")) |>
        transmute(
          fit = id,
          data_type,
          y0 = n == 0,
          elpd_loo
        )
    }
  )
)
split <- rows |>
  group_by(fit, data_type, y0) |>
  summarise(elpd = sum(elpd_loo), .groups = "drop")
split <- split |>
  left_join(
    split |>
      filter(fit == ref) |>
      select(data_type, y0, elpd_ref = elpd),
    by = c("data_type", "y0")
  ) |>
  transmute(
    fit,
    col = paste0("elpd_", data_type, ifelse(y0, "_zero", "_pos")),
    d = elpd - elpd_ref
  ) |>
  pivot_wider(names_from = col, values_from = d)

out <- tibble(
  fit = fit_ids,
  minutes = round(sapply(fit_ids, fit_minutes))
) |>
  left_join(
    rd("convergence") |>
      filter(group == "all") |>
      select(fit, rhat_max = rhat_rank_max, n_rhat_over_1.1 = n_rhat_rank_over_1.1, ess_bulk_min),
    by = "fit"
  ) |>
  left_join(elpd_col("count", "elpd_count"), by = "fit") |>
  left_join(elpd_col("count, excluding counts >= 1000", "elpd_count_lt1000"), by = "fit") |>
  left_join(elpd_col("pa", "elpd_pa"), by = "fit") |>
  left_join(elpd_col("po", "elpd_po"), by = "fit") |>
  left_join(split, by = "fit") |>
  left_join(
    rd("count_metrics_zeta0_by_species") |>
      filter(zeta == "0", species == "all species") |>
      select(fit, share_pos_zeta0 = pred_share_pos, cov90_zeta0 = coverage_90, cov99_zeta0 = coverage_99, pit_resid_zeta0 = pit_resid_mean),
    by = "fit"
  ) |>
  left_join(
    rd("count_metrics_big_counts") |>
      filter(subset == "counts >= 1000") |>
      select(fit, big_counts_cov99 = coverage_99),
    by = "fit"
  ) |>
  left_join(
    rd("inferred_records_by_species") |>
      filter(data_type == "pa") |>
      group_by(fit) |>
      summarise(inferred_pa_p = weighted.mean(pred_share_pos, n_records)),
    by = "fit"
  ) |>
  left_join(
    rd("abundance_ratio_vs_M0") |>
      group_by(fit) |>
      summarise(
        lambda_ratio_min = 10^min(log10_ratio_median),
        lambda_ratio_max = 10^max(log10_ratio_median),
        log10_spread_90_max = max(log10_ratio_spread_90)
      ),
    by = "fit"
  ) |>
  left_join(
    rd("range_change_vs_M0") |>
      group_by(fit) |>
      summarise(
        n_ranges_beyond_x2 = sum(range_ratio < 0.5 | range_ratio > 2),
        jaccard_min = min(jaccard),
        jaccard_focal_min = min(jaccard[species %in% focal])
      ),
    by = "fit"
  ) |>
  left_join(
    rd("count_resid_by_source_summary") |>
      select(fit, source_resid_sd = sd_source_mean_resid, sources_abs_resid_over_1 = share_sources_abs_mean_over_1),
    by = "fit"
  )

readr::write_csv(out, file.path(tab_dir, "summary_all_fits.csv"))
options(width = 300)
print(as.data.frame(out), digits = 3)
