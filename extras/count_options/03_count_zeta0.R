# Count metrics at reported (non-inferred) counts with every source effect zeta
# set to 0, i.e. what lambda itself predicts for a count from a new source,
# next to the same metrics with each source's own fitted zeta (as scored). A
# variant whose count gain sits in zeta rather than in lambda improves the
# fit to the records but not the map. Also per chain: the signed mean of zeta
# over sources and the predicted share of counts above 0, to see whether
# unconverged chains agree.
#
# Usage, from the project root:
#   Rscript extras/count_options/03_count_zeta0.R <out_dir> <fit_id> ...
# Caches <out_dir>/fits/<fit_id>_zeta0.rds (a fit is not recomputed once
# cached); writes <out_dir>/tables/count_metrics_zeta0_by_species.csv and
# <out_dir>/tables/count_zeta0_by_chain.csv for the fits named.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
fit_ids <- args[-1]
fits_dir <- file.path(out_dir, "fits")
tab_dir <- file.path(out_dir, "tables")

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
})
source("extras/count_options/co_score.R")

# per-record predictive summaries and per-draw share above 0
count_summ <- function(
    fit,
    pars,
    recs
){
  ev <- co_eval(
    fit,
    pars,
    recs,
    weighted = FALSE
  )$count
  # the same record-tied uniforms as score_fit.R
  set.seed(1)
  u_all <- runif(max(fit$records$row_id, 1e6))
  u <- u_all[ev$recs$row_id]
  cdf_y <- rowMeans(ev$cdf_y)
  cdf_ym1 <- rowMeans(ev$cdf_ym1)
  pit <- cdf_ym1 + u * (cdf_y - cdf_ym1)
  list(
    rows = tibble(
      species = ev$recs$species,
      n = ev$recs$n,
      p_pos = rowMeans(1 - ev$p0),
      pit = pit,
      pit_resid = qnorm(
        pmin(
          pmax(pit, 1e-12),
          1 - 1e-12
        )
      )
    ),
    share_pos_draw = colMeans(1 - ev$p0)
  )
}

by_species <- function(rows){
  bind_rows(
    rows |>
      mutate(species = "all species"),
    rows
  ) |>
    group_by(species) |>
    summarise(
      n_records = n(),
      obs_share_pos = mean(n > 0),
      pred_share_pos = mean(p_pos),
      coverage_50 = mean(abs(pit - 0.5) <= 0.25),
      coverage_90 = mean(abs(pit - 0.5) <= 0.45),
      coverage_99 = mean(abs(pit - 0.5) <= 0.495),
      pit_resid_mean = mean(pit_resid),
      .groups = "drop"
    )
}

one_fit <- function(id){
  cache <- file.path(fits_dir, paste0(id, "_zeta0.rds"))
  if (file.exists(cache)) {
    return(readRDS(cache))
  }
  message(id, " ", format(Sys.time()))
  fit <- readRDS(file.path(fits_dir, paste0(id, ".rds")))
  pars <- co_pars(
    fit,
    n_draws = 1000
  )
  recs <- fit$records |>
    filter(
      data_type == "count",
      !inferred
    )
  own <- count_summ(fit, pars, recs)
  zeta_own <- pars$zeta
  pars$zeta[] <- 0
  zero <- count_summ(fit, pars, recs)

  res <- list(
    species = bind_rows(
      by_species(own$rows) |>
        mutate(zeta = "own"),
      by_species(zero$rows) |>
        mutate(zeta = "0")
    ) |>
      mutate(fit = id, .before = 1),
    chain = tibble(
      fit = id,
      chain = pars$chain,
      zeta_sd = pars$zeta_sd,
      zeta_mean = rowMeans(zeta_own),
      share_pos_own = own$share_pos_draw,
      share_pos_zeta0 = zero$share_pos_draw
    ) |>
      group_by(fit, chain) |>
      summarise(
        across(everything(), mean),
        .groups = "drop"
      ) |>
      mutate(obs_share_pos = mean(recs$n > 0))
  )
  saveRDS(res, cache)
  rm(fit, pars, own, zero)
  gc()
  res
}

res <- lapply(fit_ids, one_fit)
sp <- bind_rows(lapply(res, `[[`, "species"))
ch <- bind_rows(lapply(res, `[[`, "chain"))
readr::write_csv(sp, file.path(tab_dir, "count_metrics_zeta0_by_species.csv"))
readr::write_csv(ch, file.path(tab_dir, "count_zeta0_by_chain.csv"))

options(width = 200)
print(
  sp |>
    filter(species == "all species") |>
    select(fit, zeta, pred_share_pos, coverage_90, coverage_99, pit_resid_mean),
  n = Inf
)
print(
  ch |>
    group_by(fit) |>
    summarise(
      zeta_mean_min = min(zeta_mean),
      zeta_mean_max = max(zeta_mean),
      share_own_min = min(share_pos_own),
      share_own_max = max(share_pos_own),
      share_zeta0_min = min(share_pos_zeta0),
      share_zeta0_max = max(share_pos_zeta0)
    )
)
message("done ", format(Sys.time()))
