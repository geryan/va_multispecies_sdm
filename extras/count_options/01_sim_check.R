# Simulation check for M3 (NB2) and M4 (hurdle): simulate every record of three
# species (real locations, covariates, methods and sources) from known
# parameters, fit co_fit_model() to the simulated data, and compare the
# posterior with the truth.
#
# Usage, from the project root:
#   Rscript extras/count_options/01_sim_check.R <family> <out_dir> \
#     <n_burnin> <n_samples> <n_chains>
# family: nb2 | hurdle_nb1
#
# Truth: beta, sampling_re, delta from the current fit's posterior means
# (outputs/draws/coef_draws.rds); alpha that plus the level shift, and the
# dispersion, the cheap check found for each species under that family
# (model B for NB2, D for the hurdle); zeta 0.1 * N(0, 1). Count and
# presence-absence records are simulated; presence-only and background
# records are kept as observed (their likelihood is the same in every variant).
args <- commandArgs(trailingOnly = TRUE)
family <- args[1]
out_dir <- args[2]
n_burnin <- as.integer(args[3])
n_samples <- as.integer(args[4])
n_chains <- as.integer(args[5])
stopifnot(family %in% c("nb2", "hurdle_nb1"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

Sys.setenv(TAR_CONFIG = "outputs/model_comparison/20261126/runs/_targets_scratch.yaml")
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(greta)
})
source("R/make_designmat_interactions.R")
source("R/logit_icloglog_safe.R")
source("extras/count_options/co_fit_model.R")
source("extras/count_options/co_score.R")

set.seed(20261126)
sp <- c("arabiensis", "funestus", "gambiae")
inp <- readRDS("outputs/model_comparison/20261126/inputs/inputs.rds")
dat <- inp$model_data_spatial_cx |>
  filter(data_type == "bg" | species %in% sp)

fit_args <- list(
  target_covariate_names = inp$target_covariate_names,
  target_species = sp,
  bioregion_names = inp$bioregion_names,
  count_family = family,
  n_cores = 8
)

# 1. a one-draw fit, only for its design and records (as co_fit_model builds them)
tmpl_file <- file.path(out_dir, paste0("template_", family, ".rds"))
do.call(
  co_fit_model,
  c(
    fit_args,
    list(
      model_data_spatial = dat,
      output_file = tmpl_file,
      n_burnin = 1,
      n_samples = 1,
      n_chains = 1
    )
  )
)
tmpl <- readRDS(tmpl_file)

# 2. the truth
cd <- readRDS("outputs/draws/coef_draws.rds")
si <- match(sp, cd$target_species)
cc <- readRDS("outputs/model_comparison/20261126/cheap_check/cheap_check_family.rds") |>
  filter(model == if (family == "nb2") "B" else "D") |>
  dplyr::slice(match(sp, species))
shift <- cc$c
mi <- match(tmpl$sampling_methods, cd$sampling_methods)
Z <- length(tmpl$count_sids)
truth <- list(
  alpha = matrix(colMeans(cd$alpha)[si] + shift, nrow = 1),
  beta = array(apply(cd$beta[, , si], c(2, 3), mean), dim = c(1, dim(cd$beta)[2], length(sp))),
  sampling_re = matrix(colMeans(cd$sampling_re)[mi], nrow = 1),
  zeta = matrix(0.1 * rnorm(Z), nrow = 1),
  gamma = matrix(colMeans(cd$gamma)[si], nrow = 1),
  delta = mean(cd$delta),
  disp = matrix(cc$disp, nrow = 1)
)

# 3. simulate every record
ev <- co_eval(tmpl, truth, tmpl$records, weighted = FALSE)
sim_count <- function(e){
  n <- nrow(e$recs)
  if (family == "nb2") {
    k <- truth$disp[1, e$recs$species_id]
    return(rnbinom(n, size = k, mu = e$log_mu[, 1] |> exp()))
  }
  g <- truth$disp[1, e$recs$species_id]
  mu <- exp(e$log_mu[, 1])
  size <- mu / g
  prob <- 1 / (1 + g)
  occ <- rbinom(n, 1, 1 - e$p0[, 1])
  q0 <- dnbinom(0, size = size, prob = prob)
  # zero-truncated NB1 by inverting the cdf above P(0)
  u <- q0 + runif(n) * (1 - q0)
  ypos <- pmax(1, qnbinom(u, size = size, prob = prob))
  ifelse(occ == 1, ypos, 0)
}
y_count <- sim_count(ev$count)
y_pa <- rbinom(nrow(ev$pa$recs), 1, ev$pa$p[, 1])

# presence-only and background records stay as observed: their likelihood is
# the same in every variant, and the free bias intercept gamma takes their level
sim <- bind_rows(
  tibble(row_id = ev$count$recs$row_id, n_sim = y_count),
  tibble(row_id = ev$pa$recs$row_id, n_sim = y_pa)
)
dat_fit <- dat |>
  mutate(row_id = row_number()) |>
  left_join(sim, by = "row_id") |>
  mutate(n = ifelse(data_type %in% c("count", "pa"), n_sim, n)) |>
  select(-row_id, -n_sim)
stopifnot(!anyNA(dat_fit$n[dat_fit$data_type %in% c("count", "pa")]))
message(
  "simulated: count > 0 share ", round(mean(y_count > 0), 3),
  ", pa present share ", round(mean(y_pa), 3)
)

# 4. fit and compare. Starting values as in run_fit.R (co_initials()), except
# that the dispersion starts at its prior mean, not at the truth
n_cov <- length(inp$target_covariate_names)
beta_scale <- c(rep(sqrt(1 / 0.1), n_cov), rep(0.1, dim(cd$beta)[2] - n_cov))
inits <- co_initials(
  alpha0 = truth$alpha[1, ],
  beta_raw0 = truth$beta[1, , ] / beta_scale,
  disp0 = rep(if (family == "nb2") exp(-2) else exp(3), length(sp)),
  gamma0 = colMeans(cd$gamma)[si] - shift,
  delta0 = mean(cd$delta),
  sampling_re0 = truth$sampling_re[1, ],
  count_family = family,
  n_chains = n_chains,
  seed = 2
)

fit_file <- file.path(out_dir, paste0("simfit_", family, ".rds"))
do.call(
  co_fit_model,
  c(
    fit_args,
    list(
      model_data_spatial = dat_fit,
      output_file = fit_file,
      n_burnin = n_burnin,
      n_samples = n_samples,
      n_chains = n_chains,
      initial_values = inits
    )
  )
)
fit <- readRDS(fit_file)
pars <- co_pars(fit, n_draws = 1000)

summ <- function(name, draws, true){
  tibble(
    parameter = name,
    true = true,
    mean = colMeans(draws),
    q05 = apply(draws, 2, quantile, 0.05),
    q95 = apply(draws, 2, quantile, 0.95)
  ) |>
    mutate(covered_90 = true >= q05 & true <= q95)
}
disp_name <- if (family == "nb2") "log_k" else "log_gamma_nb"
tab <- bind_rows(
  summ(paste0("alpha[", sp, "]"), pars$alpha, truth$alpha[1, ]),
  summ(paste0(disp_name, "[", sp, "]"), log(pars$disp), log(truth$disp[1, ])),
  summ(paste0("sampling_re[", fit$sampling_methods, "]"), pars$sampling_re,
       truth$sampling_re[1, match(fit$sampling_methods, tmpl$sampling_methods)]),
  summ(paste0("zeta[", seq_len(5), "]"), pars$zeta[, 1:5], truth$zeta[1, 1:5])
)
# beta: correlation of posterior means with the truth, per species
beta_cor <- sapply(
  seq_along(sp),
  function(s) cor(colMeans(pars$beta[, , s]), truth$beta[1, , s])
)
names(beta_cor) <- sp

# fit-level check: R-hat of the reported parameters
rh <- coda::gelman.diag(fit$draws, multivariate = FALSE, autoburnin = FALSE)$psrf[, 1]

res <- list(
  family = family,
  truth = truth,
  table = tab,
  beta_cor = beta_cor,
  rhat_max = max(rh, na.rm = TRUE),
  rhat_named = rh[grep("^(alpha|log_k|log_gamma_nb)", names(rh))],
  sim_summary = c(
    count_pos_share = mean(y_count > 0),
    pa_present_share = mean(y_pa)
  ),
  timing = fit$timing
)
saveRDS(res, file.path(out_dir, paste0("simcheck_", family, ".rds")))
options(width = 200)
print(tab, n = Inf)
print(round(beta_cor, 3))
message("max R-hat ", round(res$rhat_max, 3))
