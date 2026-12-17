# Score one fit of the count-model comparison (agent_notes/count_options.md):
# convergence, per-record scores on the records every fit shares, parameter
# summaries and 10 km maps. Run by the queue after each fit, in its own process.
#
# Usage, from the project root:
#   Rscript extras/count_options/score_fit.R <fit_id> [<fits_dir>]
# Writes <fits_dir>/<fit_id>_score.rds and <fits_dir>/maps/<fit_id>_*.tif
#
# Common records: non-inferred counts, non-inferred presence-absence records,
# presence-only records and background points (each background point once per
# species), keyed by input row and species. Scored with weights off (only M1b
# has weights, and only on inferred records, which are not scored).
args <- commandArgs(trailingOnly = TRUE)
fit_id <- args[1]
fits_dir <- if (length(args) >= 2) args[2] else "outputs/model_comparison/20261126/fits"
n_draws <- 1000
n_map_draws <- 200

Sys.setenv(TAR_CONFIG = "outputs/model_comparison/20261126/runs/_targets_scratch.yaml")
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(terra)
})
source("R/make_designmat_interactions.R")
source("R/add_expert_offset.R")
source("R/mask_landcover_and_expert_offset.R")
source("R/maxsss_thresholds.R")
source("R/binarise_by_threshold.R")
source("R/gelman_rhat.R")
source("extras/count_options/co_score.R")

t0 <- Sys.time()
fit <- readRDS(file.path(fits_dir, paste0(fit_id, ".rds")))
fam <- fit$settings$count_family
S <- length(fit$target_species)
message("scoring ", fit_id, " (", fam, ") ", format(t0))

############ convergence (all traced parameters, all draws)
arr <- posterior::as_draws_array(fit$draws)
conv <- posterior::summarise_draws(
  arr,
  mean,
  ~quantile(.x, c(0.05, 0.95)),
  rhat_rank = posterior::rhat,
  ess_bulk = posterior::ess_bulk,
  ess_tail = posterior::ess_tail
) |>
  mutate(
    group = sub("\\[.*", "", variable)
  )
# the pipeline's gelman_rhat(), identical to coda::gelman.diag() without its
# per-chain covariance matrices (~21 GB at 40 chains; over R's 16 GB limit)
classic <- gelman_rhat(
  fit$draws,
  autoburnin = FALSE
)$psrf[, 1]
conv$rhat_classic <- classic[conv$variable]
rm(arr)
message("convergence done ", format(Sys.time()))

############ per-record scores on the common records
pars <- co_pars(fit, n_draws = n_draws)
D <- nrow(pars$alpha)
recs <- fit$records |>
  filter(
    data_type %in% c("po", "bg") | !inferred
  )
ev <- co_eval(fit, pars, recs, weighted = FALSE)

key_of <- function(r) paste(r$data_type, r$row_id, r$species, sep = ":")

ll <- cbind(t(ev$count$loglik), t(ev$pa$loglik), t(ev$pobg$loglik))
rows <- bind_rows(
  ev$count$recs,
  ev$pa$recs,
  ev$pobg$recs
) |>
  mutate(key = key_of(pick(everything())))
stopifnot(ncol(ll) == nrow(rows), all(is.finite(ll)))

r_eff <- loo::relative_eff(
  exp(ll),
  chain_id = pars$chain,
  cores = 4
)
lo <- loo::loo(
  ll,
  r_eff = r_eff,
  cores = 4
)
lpd <- apply(ll, 2, function(x) max(x) + log(mean(exp(x - max(x)))))
rows <- rows |>
  mutate(
    lpd = lpd,
    elpd_loo = lo$pointwise[, "elpd_loo"],
    p_loo = lo$pointwise[, "p_loo"],
    pareto_k = lo$diagnostics$pareto_k
  )
rm(ll)
message("loo done ", format(Sys.time()))

# counts: posterior predictive P(y > 0), cdf at y and y - 1, mean; randomised
# PIT with uniforms tied to the record, so every fit uses the same ones
cnt <- ev$count
u_rec <- {
  set.seed(1)
  u_all <- runif(max(fit$records$row_id, 1e6))
  u_all[cnt$recs$row_id]
}
count_rows <- tibble(
  key = key_of(cnt$recs),
  p_pos = rowMeans(1 - cnt$p0),
  cdf_y = rowMeans(cnt$cdf_y),
  cdf_ym1 = rowMeans(cnt$cdf_ym1),
  pred_mean = rowMeans(cnt$mean),
  log_mu_mean = rowMeans(cnt$log_mu),
  u = u_rec
) |>
  mutate(
    pit = cdf_ym1 + u * (cdf_y - cdf_ym1),
    pit_resid = qnorm(pmin(pmax(pit, 1e-12), 1 - 1e-12))
  )

pa_rows <- tibble(
  key = key_of(ev$pa$recs),
  p_mean = rowMeans(ev$pa$p)
)

rows <- rows |>
  left_join(count_rows, by = "key") |>
  left_join(pa_rows, by = "key")
rm(ev, cnt)
gc()

############ parameters
q <- function(x) c(mean = mean(x), q05 = unname(quantile(x, 0.05)), q95 = unname(quantile(x, 0.95)))
par_tab <- function(name, m, labels){
  t(apply(m, 2, q)) |>
    as_tibble() |>
    mutate(parameter = name, label = labels, .before = 1)
}
disp_name <- switch(fam, nb1 = "gamma_nb", nb2 = "k", hurdle_nb1 = "gamma_nb")
params <- bind_rows(
  par_tab("alpha", pars$alpha, fit$target_species),
  par_tab(disp_name, pars$disp, fit$target_species),
  par_tab("sampling_re", pars$sampling_re, fit$sampling_methods),
  par_tab("gamma", pars$gamma, fit$target_species),
  par_tab("delta", matrix(pars$delta), "delta"),
  par_tab("zeta_sd", matrix(if (is.null(pars$zeta_sd)) NA else pars$zeta_sd), "zeta_sd"),
  par_tab("zeta_abs_mean", matrix(rowMeans(abs(pars$zeta))), "mean |zeta|")
)
zeta_tab <- par_tab(
  "zeta",
  pars$zeta,
  as.character(fit$sid_lookup$source_id[match(fit$count_sids, fit$sid_lookup$sid)])
)

############ maps at 10 km: indoor human landing catch, as predict_lambda()
inp_dir <- "outputs/model_comparison/20261126/inputs"
cov_r <- rast(file.path(inp_dir, "covariate_rast_10.tif"))
off_r <- rast(file.path(inp_dir, "offsets_avg_10.tif"))
expert_r <- rast(file.path(inp_dir, "expert_offset_maps_10.tif"))
bare_r <- rast(file.path(inp_dir, "landcover_bare_10.tif"))

vals <- values(cov_r)
naidx <- is.na(vals[, 1])
x_pred <- vals[!naidx, fit$target_covariate_names]
x_all_pred <- cbind(
  x_pred,
  make_designmat_interactions(
    x_pred,
    vals[!naidx, fit$bioregion_names]
  )
)
rm(vals)
off_vals <- values(off_r)[!naidx, 1]
mpars <- co_pars(fit, n_draws = n_map_draws)
sre_hlc <- mpars$sampling_re[, match("human_landing_catch_ind", fit$sampling_methods)]

r_lambda <- rep(cov_r[[1]], times = S)
names(r_lambda) <- fit$target_species
r_p <- r_lambda
for (s in seq_len(S)) {
  eta <- x_all_pred %*% t(mpars$beta[, , s])
  eta <- sweep(eta, 2, mpars$alpha[, s] + sre_hlc, FUN = "+")
  lam <- exp(eta)
  r_lambda[[s]][!naidx] <- apply(lam, 1, median)
  lam_off <- lam * off_vals
  p <- if (fam == "nb2") {
    k <- matrix(mpars$disp[, s], nrow = nrow(lam), ncol = ncol(lam), byrow = TRUE)
    -expm1(-k * log1p(lam_off / k))
  } else {
    -expm1(-lam_off)
  }
  r_p[[s]][!naidx] <- rowMeans(p)
}
rm(x_all_pred, eta, lam, lam_off, p)
p_masked <- mask_landcover_and_expert_offset(
  p = r_p,
  expert = expert_r,
  bare = bare_r
)
thresholds <- maxsss_thresholds(
  p_masked,
  readRDS(file.path(inp_dir, "inputs.rds"))$model_data_spatial_cx
)
range_r <- binarise_by_threshold(p_masked, thresholds)

map_dir <- file.path(fits_dir, "maps")
dir.create(map_dir, showWarnings = FALSE)
writeRaster(r_lambda, file.path(map_dir, paste0(fit_id, "_lambda.tif")), overwrite = TRUE)
writeRaster(p_masked, file.path(map_dir, paste0(fit_id, "_p_masked.tif")), overwrite = TRUE)
writeRaster(range_r, file.path(map_dir, paste0(fit_id, "_range.tif")), overwrite = TRUE)
message("maps done ", format(Sys.time()))

saveRDS(
  list(
    fit_id = fit_id,
    settings = fit$settings,
    timing = fit$timing,
    n_draws_scored = D,
    rows = rows,
    loo_estimates = lo$estimates,
    conv = conv,
    params = params,
    zeta = zeta_tab,
    thresholds = thresholds,
    score_time = c(start = t0, end = Sys.time())
  ),
  file.path(fits_dir, paste0(fit_id, "_score.rds"))
)
message("score saved ", format(Sys.time()))
