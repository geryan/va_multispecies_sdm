# The reference for the full-length fits: the production fit (model_fit,
# 2026-11-22: M0 at 40 chains x 2000 + 1000, on the same model_data_spatial_cx
# as inputs.rds), from its 1,000 stored draws (outputs/draws/coef_draws.rds,
# 25 per chain), so no third full-length fit is needed and the 6.75 GB image
# is not loaded. The draws are put in the layout of a co_fit_model() fit: the
# data objects (records, x_all, log_offset, ...) are the reduced M0's, which
# were built from the same inputs; the draws become an mcmc.list of 40 chains
# x 25 iterations with the reduced M0's column names. co_pars(n_draws = 1000)
# then returns all 1,000 draws, the same thinning it gives a full-length
# variant. Convergence computed from these thinned draws is rough; the
# production fit's own R-hats are in the store's resids_and_rhats.
#
# Usage, from the project root:
#   Rscript extras/count_options/06_reference_from_production.R <out_dir>
# Writes <out_dir>/fits/M0.rds.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]

f <- readRDS("outputs/model_comparison/20261126/fits/M0.rds")
cd <- readRDS("outputs/draws/coef_draws.rds")

# the production fit and the reduced M0 must index everything the same way
stopifnot(
  identical(cd$target_species, f$target_species),
  identical(cd$target_covariate_names, f$target_covariate_names),
  identical(cd$bioregion_names, f$bioregion_names),
  identical(cd$sampling_methods, f$sampling_methods),
  isTRUE(all.equal(as.numeric(cd$count_sids), as.numeric(f$count_sids))),
  isTRUE(all.equal(cd$zeta_regularised_sd, f$zeta_regularised_sd)),
  isTRUE(all.equal(cd$sm_prop, f$sm_prop)),
  dim(cd$beta)[2] == ncol(f$x_all),
  dim(cd$zeta)[2] == length(f$count_sids),
  f$settings$count_family == "nb1",
  f$settings$inferred == "keep",
  f$settings$zeta_sd == "fixed"
)

cn <- colnames(f$draws[[1]])
par <- sub("[[].*", "", cn)
idx <- lapply(
  regmatches(cn, regexpr("[0-9]+(,[0-9]+)*", cn)),
  function(x) as.integer(strsplit(x, ",")[[1]])
)
has_idx <- grepl("[[]", cn)
idx_all <- vector("list", length(cn))
idx_all[has_idx] <- idx

D <- length(cd$chain)
val <- matrix(NA_real_, nrow = D, ncol = length(cn), dimnames = list(NULL, cn))
for (j in seq_along(cn)) {
  i <- idx_all[[j]]
  val[, j] <- switch(
    par[j],
    alpha = cd$alpha[, i[1]],
    beta_raw = cd$beta[, i[1], i[2]] / f$beta_scale[i[1]],
    gamma = cd$gamma[, i[1]],
    gamma_nb = cd$gamma_nb[, i[1]],
    sampling_re = cd$sampling_re[, i[1]],
    zeta_raw = cd$zeta[, i[1]] / cd$zeta_regularised_sd,
    delta = cd$delta,
    sampling_re_sd = cd$sampling_re_sd,
    # hyperparameters coef_draws does not keep (alpha_mean, alpha_sd,
    # gamma_mean, gamma_sd): dropped below; the scoring does not use them
    rep(NA_real_, D)
  )
}
missing <- colSums(is.na(val)) == D
message("columns without stored draws, dropped: ", paste(unique(par[missing]), collapse = ", "))
stopifnot(!anyNA(val[, !missing]))
val <- val[, !missing, drop = FALSE]

chains <- sort(unique(cd$chain))
n_per <- table(cd$chain)
stopifnot(length(chains) == 40, all(n_per == n_per[1]))
draws <- coda::mcmc.list(
  lapply(
    chains,
    function(k){
      i <- which(cd$chain == k)
      i <- i[order(cd$iteration[i])]
      coda::mcmc(val[i, , drop = FALSE])
    }
  )
)

ref <- f
ref$draws <- draws
ref$check <- NULL
ref$timing <- list(
  source = "production model_fit 2026-11-22 (9.1 h); draws from outputs/draws/coef_draws.rds",
  minutes = 32714.622 / 60
)
ref$settings$n_burnin <- 2000
ref$settings$n_samples <- 1000
ref$settings$n_chains <- 40
ref$settings$seed <- NA
ref$draws_source <- "outputs/draws/coef_draws.rds (production model_fit, 2026-11-22; 25 draws per chain)"
dir.create(file.path(out_dir, "fits"), showWarnings = FALSE, recursive = TRUE)
saveRDS(ref, file.path(out_dir, "fits", "M0.rds"))
message("saved ", file.path(out_dir, "fits", "M0.rds"), ": ", length(draws), " chains x ", nrow(draws[[1]]), " draws")
