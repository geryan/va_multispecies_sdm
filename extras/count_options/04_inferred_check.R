# What each fit predicts at the inferred records (all zeros: species not
# reported by a location-date that reported others). The common-row scoring
# leaves them out, because M1a drops them; this is the one place they are
# looked at. For M1a (and its combinations) the records are held out; for
# every other fit they were fitted (M1b at weight 0.1), so the comparison is
# one-sided. Reported here as the predicted share above 0 (counts) or
# P(present) (PA), not as elpd: they are not rows common to all fits.
#
# Usage, from the project root:
#   Rscript extras/count_options/04_inferred_check.R <out_dir> <fit_id> ...
# The inferred records and their design rows come from fits/M0.rds; each
# fit's draws are evaluated on them with that fit's likelihood, at weight 1
# and with each source's own zeta. Caches <out_dir>/fits/<fit_id>_inferred.rds;
# writes <out_dir>/tables/inferred_records_by_species.csv.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
fit_ids <- args[-1]
fits_dir <- file.path(out_dir, "fits")
tab_dir <- file.path(out_dir, "tables")
n_draws <- 400

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
})
source("extras/count_options/co_score.R")

host <- readRDS(file.path(fits_dir, "M0.rds"))
inf_recs <- host$records |>
  filter(inferred)
host$draws <- NULL
host$check <- NULL
gc()

one_fit <- function(id){
  cache <- file.path(fits_dir, paste0(id, "_inferred.rds"))
  if (file.exists(cache)) {
    return(readRDS(cache))
  }
  message(id, " ", format(Sys.time()))
  fit <- readRDS(file.path(fits_dir, paste0(id, ".rds")))
  stopifnot(
    identical(colnames(fit$x_all), colnames(host$x_all)),
    isTRUE(all.equal(fit$beta_scale, host$beta_scale)),
    identical(fit$target_species, host$target_species),
    identical(fit$sampling_methods, host$sampling_methods),
    identical(fit$count_sids, host$count_sids)
  )
  pars <- co_pars(
    fit,
    n_draws = n_draws
  )
  h <- host
  h$settings <- fit$settings
  rm(fit)
  gc()
  ev <- co_eval(
    h,
    pars,
    inf_recs,
    weighted = FALSE
  )
  res <- bind_rows(
    tibble(
      species = ev$count$recs$species,
      data_type = "count",
      p_pos = rowMeans(1 - ev$count$p0)
    ),
    tibble(
      species = ev$pa$recs$species,
      data_type = "pa",
      p_pos = rowMeans(ev$pa$p)
    )
  ) |>
    group_by(data_type, species) |>
    summarise(
      n_records = n(),
      pred_share_pos = mean(p_pos),
      share_p_above_0.5 = mean(p_pos > 0.5),
      .groups = "drop"
    ) |>
    mutate(fit = id, .before = 1)
  rm(ev, pars, h)
  gc()
  saveRDS(res, cache)
  res
}

out <- bind_rows(lapply(fit_ids, one_fit))
readr::write_csv(out, file.path(tab_dir, "inferred_records_by_species.csv"))
options(width = 200)
print(
  out |>
    group_by(fit, data_type) |>
    summarise(
      pred_share_pos = weighted.mean(pred_share_pos, n_records),
      n_records = sum(n_records),
      .groups = "drop"
    )
)
message("done ", format(Sys.time()))
