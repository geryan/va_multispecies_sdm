# Fit one count-model variant (agent_notes/count_options.md) and save it.
#
# Usage, from the project root:
#   Rscript extras/count_options/run_fit.R <fit_id> <variant> <n_burnin> <n_samples> \
#     <n_chains> <seed> <check_draws> [<out_dir>]
# Saves <out_dir>/<fit_id>.rds (default out_dir: outputs/model_comparison/20261126/fits).
# Reads the model data exported from the laptop store (inputs.rds); never the store.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 7)
fit_id <- args[1]
variant <- args[2]
n_burnin <- as.integer(args[3])
n_samples <- as.integer(args[4])
n_chains <- as.integer(args[5])
seed <- as.integer(args[6])
check_draws <- as.integer(args[7])
out_dir <- if (length(args) >= 8) args[8] else "outputs/model_comparison/20261126/fits"

# any targets call goes to a scratch store, never _targets/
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

# each variant is one change against M0; combinations list both changes
variants <- list(
  M0 = list(),
  M1a = list(inferred = "drop"),
  M1b = list(inferred = "weight", inferred_weight = 0.1),
  M2 = list(zeta_sd = "estimated"),
  M3 = list(count_family = "nb2"),
  M4 = list(count_family = "hurdle_nb1"),
  M2_M4 = list(zeta_sd = "estimated", count_family = "hurdle_nb1"),
  M2_M3 = list(zeta_sd = "estimated", count_family = "nb2"),
  M1a_M4 = list(inferred = "drop", count_family = "hurdle_nb1"),
  M1a_M3 = list(inferred = "drop", count_family = "nb2"),
  M1b_M4 = list(inferred = "weight", inferred_weight = 0.1, count_family = "hurdle_nb1")
)
if (!variant %in% names(variants)) {
  stop("unknown variant ", variant)
}

inp <- readRDS("outputs/model_comparison/20261126/inputs/inputs.rds")
dat <- inp$model_data_spatial_cx
message(
  "fit ", fit_id, " variant ", variant, " ", n_burnin, "+", n_samples, " x ", n_chains,
  " seed ", seed, " rows ", nrow(dat), " start ", format(Sys.time())
)

# starting values (co_initials()): the full fit's posterior means, plus the
# cheap check's level shift and dispersion for NB2 (model B) and the hurdle (D)
v <- variants[[variant]]
fam <- if (is.null(v$count_family)) "nb1" else v$count_family
cd <- readRDS("outputs/draws/coef_draws.rds")
si <- match(inp$target_species, cd$target_species)
stopifnot(!anyNA(si))
n_cov <- length(inp$target_covariate_names)
beta_scale <- c(rep(sqrt(1 / 0.1), n_cov), rep(0.1, dim(cd$beta)[2] - n_cov))
beta_raw0 <- apply(cd$beta[, , si], c(2, 3), mean) / beta_scale
cc <- readRDS("outputs/model_comparison/20261126/cheap_check/cheap_check_family.rds")
cc_of <- function(m) cc[cc$model == m, ][match(inp$target_species, cc$species[cc$model == m]), ]
shift <- switch(fam, nb1 = 0, nb2 = cc_of("B")$c, hurdle_nb1 = cc_of("D")$c)
disp0 <- switch(
  fam,
  nb1 = colMeans(cd$gamma_nb)[si],
  nb2 = cc_of("B")$disp,
  hurdle_nb1 = cc_of("D")$disp
)
# the fit orders methods as table() does: sorted names of the methods present
sampling_methods_fit <- sort(unique(na.omit(dat$sampling_method)))
stopifnot(all(sampling_methods_fit %in% cd$sampling_methods))
inits <- co_initials(
  alpha0 = colMeans(cd$alpha)[si] + shift,
  beta_raw0 = beta_raw0,
  disp0 = disp0,
  gamma0 = colMeans(cd$gamma)[si] - shift,
  delta0 = mean(cd$delta),
  sampling_re0 = colMeans(cd$sampling_re)[match(sampling_methods_fit, cd$sampling_methods)],
  count_family = fam,
  n_chains = n_chains,
  seed = seed,
  # zeta's SD, where estimated, starts at M0's fixed value
  zeta_sd0 = if (identical(v$zeta_sd, "estimated")) 0.1 else NULL
)

do.call(
  co_fit_model,
  c(
    list(
      model_data_spatial = dat,
      target_covariate_names = inp$target_covariate_names,
      target_species = inp$target_species,
      bioregion_names = inp$bioregion_names,
      output_file = file.path(out_dir, paste0(fit_id, ".rds")),
      n_burnin = n_burnin,
      n_samples = n_samples,
      n_chains = n_chains,
      n_cores = 8,
      seed = seed,
      check_draws = check_draws,
      initial_values = inits
    ),
    variants[[variant]]
  )
)
message("finished ", format(Sys.time()))
