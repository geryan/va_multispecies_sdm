# Per-record predictive values for the residual maps and the inferred-zero
# audit, and 10 km maps of expected catch per indoor human landing catch (HLC),
# for one fit of the count-model comparison (agent_notes/count_followup.md).
# It loads the fit, so run it in its own process.
#
# Usage, from the project root:
#   Rscript extras/count_options/07_followup_eval.R <fit_id> <fits_dir> <out_dir>
# Writes <out_dir>/cache/<fit_id>_records.rds and
# <out_dir>/maps/<fit_id>_{catch_hlc,catch_hlc_mean,lambda_offset_hlc}.tif.
# Adds files only: it stops if any of them exists.
#
# The records and their design rows come from <fits_dir>/M0.rds, as in
# 04_inferred_check.R; each fit's draws are evaluated with its own likelihood,
# at weight 1. Every randomised PIT uses the record-tied uniforms of
# score_fit.R, so all fits share them.
#   inferred zeros (counts and PA), each source's own zeta: P(y = 0), PIT;
#   reported counts with every zeta set to 0: P(y > 0), E[y], PIT;
#   presence-only and background points: P(y = 0), P(y = 1), PIT.
# Catch per indoor HLC from an average source (zeta = 0) at the average
# offset, lambda' = lambda (indoor HLC effect in) * offset:
#   NB1:    E[y] = lambda'
#   hurdle: E[y] = (1 - exp(-lambda')) * lambda' / (1 - q0),
#           q0 = (1 + gamma)^(-lambda' / gamma), the NB1 P(0) at mean lambda'
# posterior median and mean per pixel; also the median of lambda' itself.
args <- commandArgs(trailingOnly = TRUE)
fit_id <- args[1]
fits_dir <- args[2]
out_dir <- args[3]
n_draws <- 400
n_map_draws <- 200

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(terra)
})
source("R/make_designmat_interactions.R")
source("extras/count_options/co_score.R")

t0 <- Sys.time()
message(fit_id, " start ", format(t0))
for (d in c("cache", "maps")) {
  dir.create(
    file.path(out_dir, d),
    recursive = TRUE,
    showWarnings = FALSE
  )
}
out_rec <- file.path(out_dir, "cache", paste0(fit_id, "_records.rds"))
out_maps <- file.path(
  out_dir,
  "maps",
  paste0(fit_id, c("_catch_hlc.tif", "_catch_hlc_mean.tif", "_lambda_offset_hlc.tif"))
)
stopifnot(!any(file.exists(c(out_rec, out_maps))))

host <- readRDS(file.path(fits_dir, "M0.rds"))
host$draws <- NULL
host$check <- NULL
fit <- readRDS(file.path(fits_dir, paste0(fit_id, ".rds")))
stopifnot(
  identical(colnames(fit$x_all), colnames(host$x_all)),
  isTRUE(all.equal(fit$beta_scale, host$beta_scale)),
  identical(fit$target_species, host$target_species),
  identical(fit$sampling_methods, host$sampling_methods),
  identical(fit$count_sids, host$count_sids),
  isTRUE(all.equal(fit$log_offset, host$log_offset)),
  isTRUE(all.equal(fit$log_z, host$log_z)),
  isTRUE(all.equal(fit$sm_prop, host$sm_prop))
)
fam <- fit$settings$count_family
pars <- co_pars(
  fit,
  n_draws = n_draws
)
mpars <- co_pars(
  fit,
  n_draws = n_map_draws
)
h <- host
h$settings <- fit$settings
target_covariate_names <- fit$target_covariate_names
bioregion_names <- fit$bioregion_names
sampling_methods <- fit$sampling_methods
target_species <- fit$target_species
rm(fit)
gc()

set.seed(1)
u_all <- runif(max(host$records$row_id, 1e6))
to_resid <- function(pit){
  qnorm(
    pmin(
      pmax(pit, 1e-12),
      1 - 1e-12
    )
  )
}
row_median <- function(m){
  if (requireNamespace("matrixStats", quietly = TRUE)) {
    matrixStats::rowMedians(m)
  } else {
    apply(m, 1, median)
  }
}

############ inferred zeros
inf_recs <- host$records |>
  filter(
    data_type %in% c("count", "pa"),
    inferred
  )
stopifnot(all(inf_recs$n == 0))
ev <- co_eval(
  h,
  pars,
  inf_recs,
  weighted = FALSE
)
inf_rows <- bind_rows(
  ev$count$recs |>
    mutate(p_zero = rowMeans(ev$count$p0)),
  ev$pa$recs |>
    mutate(p_zero = 1 - rowMeans(ev$pa$p))
) |>
  mutate(
    set = "inferred",
    pit = u_all[row_id] * p_zero
  )
rm(ev)
gc()
message("inferred done ", format(Sys.time()))

############ reported counts, every zeta at 0
cnt_recs <- host$records |>
  filter(
    data_type == "count",
    !inferred
  )
pars0 <- pars
pars0$zeta[] <- 0
ev0 <- co_eval(
  h,
  pars0,
  cnt_recs,
  weighted = FALSE
)$count
cnt0 <- ev0$recs |>
  mutate(
    set = "count_zeta0",
    p_zero = rowMeans(ev0$p0),
    cdf_y = rowMeans(ev0$cdf_y),
    cdf_ym1 = rowMeans(ev0$cdf_ym1),
    mean_y = rowMeans(ev0$mean),
    median_mean_y = row_median(ev0$mean),
    pit = cdf_ym1 + u_all[row_id] * (cdf_y - cdf_ym1)
  )
rm(ev0, pars0)
gc()
message("counts at zeta = 0 done ", format(Sys.time()))

############ presence-only and background points
pobg_recs <- host$records |>
  filter(data_type %in% c("po", "bg"))
stopifnot(
  all(pobg_recs$n[pobg_recs$data_type == "po"] == 1),
  all(pobg_recs$n[pobg_recs$data_type == "bg"] == 0)
)
evp <- co_eval(
  h,
  pars,
  pobg_recs,
  weighted = FALSE
)$pobg
pobg <- evp$recs |>
  mutate(
    set = "pobg",
    p_zero = rowMeans(exp(-evp$mu)),
    p_one = rowMeans(evp$mu * exp(-evp$mu)),
    mu_mean = rowMeans(evp$mu),
    pit = if_else(
      data_type == "bg",
      u_all[row_id] * p_zero,
      p_zero + u_all[row_id] * p_one
    )
  )
rm(evp)
gc()
message("po and bg done ", format(Sys.time()))

records <- bind_rows(
  inf_rows,
  cnt0,
  pobg
) |>
  mutate(
    fit = fit_id,
    key = paste(data_type, row_id, species, sep = ":"),
    pit_resid = to_resid(pit)
  )

############ catch per indoor HLC at 10 km
inp_dir <- "outputs/model_comparison/20261126/inputs"
cov_r <- rast(file.path(inp_dir, "covariate_rast_10.tif"))
off_r <- rast(file.path(inp_dir, "offsets_avg_10.tif"))
vals <- values(cov_r)
naidx <- is.na(vals[, 1])
x_pred <- vals[!naidx, target_covariate_names]
x_all_pred <- cbind(
  x_pred,
  make_designmat_interactions(
    x_pred,
    vals[!naidx, bioregion_names]
  )
)
rm(vals, x_pred)
off_vals <- values(off_r)[!naidx, 1]
sre_hlc <- mpars$sampling_re[, match("human_landing_catch_ind", sampling_methods)]
S <- length(target_species)
r_med <- rep(cov_r[[1]], times = S)
names(r_med) <- target_species
r_mean <- r_med
r_lam <- r_med
for (s in seq_len(S)) {
  eta <- x_all_pred %*% t(mpars$beta[, , s])
  eta <- sweep(eta, 2, mpars$alpha[, s] + sre_hlc, FUN = "+")
  lam_off <- pmax(exp(eta) * off_vals, .Machine$double.xmin)
  rm(eta)
  catch <- if (fam == "hurdle_nb1") {
    g <- mpars$disp[, s]
    log_q0 <- -sweep(lam_off, 2, g, FUN = "/") *
      matrix(log1p(g), nrow = nrow(lam_off), ncol = ncol(lam_off), byrow = TRUE)
    -expm1(-lam_off) * lam_off / -expm1(log_q0)
  } else if (fam == "nb1") {
    lam_off
  } else {
    stop("catch per HLC is not written for ", fam)
  }
  stopifnot(all(is.finite(catch)))
  r_med[[s]][!naidx] <- row_median(catch)
  r_mean[[s]][!naidx] <- rowMeans(catch)
  r_lam[[s]][!naidx] <- row_median(lam_off)
  rm(catch, lam_off)
  gc()
}
writeRaster(r_med, out_maps[1])
writeRaster(r_mean, out_maps[2])
writeRaster(r_lam, out_maps[3])
message("maps done ", format(Sys.time()))

saveRDS(
  list(
    fit_id = fit_id,
    count_family = fam,
    n_draws = nrow(pars$alpha),
    n_map_draws = nrow(mpars$alpha),
    records = records,
    time = c(start = t0, end = Sys.time())
  ),
  out_rec
)
message(fit_id, " saved ", format(Sys.time()))
