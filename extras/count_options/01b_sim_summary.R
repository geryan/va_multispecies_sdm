# Recovery of identified quantities in the simulation checks (01_sim_check.R).
# alpha alone is not identified apart from the land-cover coefficients (the
# nine class proportions sum to nearly 1), so this compares the linear
# predictor itself: log lambda' at every simulated record, per species, and the
# implied share of count records above 0 and of PA presences.
#
# Usage: Rscript extras/count_options/01b_sim_summary.R <simcheck_dir> <family>
args <- commandArgs(trailingOnly = TRUE)
d <- args[1]
family <- args[2]
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
})
source("extras/count_options/co_score.R")

res <- readRDS(file.path(d, paste0("simcheck_", family, ".rds")))
tmpl <- readRDS(file.path(d, paste0("template_", family, ".rds")))
fit <- readRDS(file.path(d, paste0("simfit_", family, ".rds")))
pars <- co_pars(fit, n_draws = 400)
recs <- fit$records |>
  filter(data_type %in% c("count", "pa"))
ev_fit <- co_eval(fit, pars, recs, weighted = FALSE)
ev_true <- co_eval(tmpl, res$truth, tmpl$records |> filter(data_type %in% c("count", "pa")), weighted = FALSE)

# log lambda' (count: log mu minus zeta; the same thing, near enough) per record
lev <- function(e_fit, e_true, type){
  r <- e_fit[[type]]$recs
  q_fit <- if (type == "count") e_fit$count$log_mu else qlogis(pmin(pmax(e_fit$pa$p, 1e-12), 1 - 1e-12))
  q_true <- if (type == "count") e_true$count$log_mu[, 1] else qlogis(pmin(pmax(e_true$pa$p[, 1], 1e-12), 1 - 1e-12))
  p_fit <- if (type == "count") 1 - e_fit$count$p0 else e_fit$pa$p
  p_true <- if (type == "count") 1 - e_true$count$p0[, 1] else e_true$pa$p[, 1]
  bind_rows(
    lapply(
      unique(r$species),
      function(sp){
        i <- r$species == sp
        sp_mean_draws <- colMeans(q_fit[i, , drop = FALSE])
        share_draws <- colMeans(p_fit[i, , drop = FALSE])
        tibble(
          species = sp,
          type = type,
          what = if (type == "count") "log mu" else "logit P(present)",
          n = sum(i),
          true_mean = mean(q_true[i]),
          post_mean = mean(sp_mean_draws),
          q05 = unname(quantile(sp_mean_draws, 0.05)),
          q95 = unname(quantile(sp_mean_draws, 0.95)),
          cor_records = cor(rowMeans(q_fit[i, , drop = FALSE]), q_true[i]),
          true_share_pos = mean(p_true[i]),
          post_share_pos = mean(share_draws),
          share_q05 = unname(quantile(share_draws, 0.05)),
          share_q95 = unname(quantile(share_draws, 0.95)),
          observed_share_pos = mean(r$n[i] > 0)
        )
      }
    )
  )
}
out <- bind_rows(
  lev(ev_fit, ev_true, "count"),
  lev(ev_fit, ev_true, "pa")
)
res$identified <- out
saveRDS(res, file.path(d, paste0("simcheck_", family, ".rds")))
options(width = 220)
print(out, n = Inf)
