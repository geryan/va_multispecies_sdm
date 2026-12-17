# Cheap check for M3: NB2 or Poisson-lognormal (PLN), each with its matching
# presence-absence link, before fitting either. Read-only; uses the 2026-11-22
# fit's draws (outputs/draws/coef_draws.rds) and the store's model data.
#
# Each record's log lambda' (lambda x e^sampling_re; counts also x e^zeta) is
# held at its posterior mean. Per species, a level shift c (shared by the PA and
# count records, as alpha is) and the dispersion are chosen to maximise the
# joint PA + count log-likelihood, under:
#   A  M0:        PA cloglog,            counts NB1(mu, gamma)
#   B  NB2:       PA 1-(1+l/k)^-k,       counts NB2(mu, k)
#   C  PLN:       PA 1-E[exp(-l e^e)],   counts Poisson(mu e^e), e ~ N(-s^2/2, s^2)
#   D  hurdle1:   PA cloglog,            counts: occurrence cloglog, positives ZT-NB1
#   E  hurdle2:   PA cloglog,            counts: occurrence cloglog, positives ZT-NB2
# The spatial shape stays M0's, so this ranks the families; it doesn't predict a refit.
#
# Usage: Rscript extras/count_options/00_cheap_check_family.R <outdir>
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
})
args <- commandArgs(trailingOnly = TRUE)
outdir <- args[1]
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

source("R/make_designmat_interactions.R")
source("R/cv_designmat.R")

dat <- readRDS("outputs/model_comparison/20261126/inputs/inputs.rds")$model_data_spatial_cx
fit <- readRDS("outputs/draws/coef_draws.rds")

# 200 draws, evenly spaced, to bound memory. log lambda' is built directly (as
# os_record_loglik() builds it), not by inverting p, which rounds to 1 for large lambda'
keep <- round(seq(1, length(fit$chain), length.out = 200))
D <- length(keep)
design <- cv_designmat(
  dat = dat,
  target_covariate_names = fit$target_covariate_names,
  bioregion_names = fit$bioregion_names
)
recs <- dat |>
  filter(data_type %in% c("count", "pa")) |>
  mutate(
    location_id = match(paste(latitude, longitude, model_date), design$unique_locatenate),
    species_id = match(species, fit$target_species),
    sampling_method_id = match(sampling_method, fit$sampling_methods),
    sid = fit$sid_lookup$sid[match(source_id, fit$sid_lookup$source_id)],
    zeta_col = match(sid, fit$count_sids)
  )
stopifnot(!anyNA(recs$location_id), !anyNA(recs$species_id), !anyNA(recs$sampling_method_id))
recs$log_l <- NA_real_
for (s in seq_len(fit$n_species)) {
  eta <- design$x_all %*% t(fit$beta[keep, , s])
  eta <- sweep(eta, 2, fit$alpha[keep, s], FUN = "+") + design$log_offset[, 1]
  in_s <- which(recs$species_id == s)
  ll_s <- eta[recs$location_id[in_s], , drop = FALSE] +
    t(fit$sampling_re[keep, recs$sampling_method_id[in_s], drop = FALSE])
  is_c <- recs$data_type[in_s] == "count"
  ll_s[is_c, ] <- ll_s[is_c, , drop = FALSE] +
    t(fit$zeta[keep, recs$zeta_col[in_s][is_c], drop = FALSE])
  recs$log_l[in_s] <- rowMeans(ll_s)
}
stopifnot(all(is.finite(recs$log_l)))
pa <- recs |>
  filter(data_type == "pa") |>
  mutate(y = n)
cnt <- recs |>
  filter(data_type == "count") |>
  mutate(y = n)

############ distributions
gh_phys <- function(n){
  J <- matrix(0, n, n)
  off <- sqrt(seq_len(n - 1) / 2)
  J[cbind(1:(n - 1), 2:n)] <- off
  J[cbind(2:n, 1:(n - 1))] <- off
  e <- eigen(J, symmetric = TRUE)
  list(t = e$values, v = sqrt(pi) * e$vectors[1, ]^2)
}
ghp <- gh_phys(20)
lse_rows <- function(m){
  mx <- apply(m, 1, max)
  mx + log(rowSums(exp(m - mx)))
}
# PLN log pmf, adaptive Gauss-Hermite (as extras/count_misfit/04_distributions.R)
ll_pln <- function(y, mu, s){
  a <- log(mu) - s^2 / 2
  s2 <- s^2
  eps <- s2 * (log(y + 0.5) - a) / (s2 + 1 / (y + 0.5))
  for (i in 1:60) {
    f <- y - exp(a + eps) - eps / s2
    fp <- -exp(a + eps) - 1 / s2
    step <- pmax(pmin(f / fp, 2), -2)
    eps <- eps - step
    if (max(abs(step)) < 1e-10) break
  }
  tau <- 1 / sqrt(exp(a + eps) + 1 / s2)
  e_j <- sweep(outer(tau, sqrt(2) * ghp$t), 1, eps, "+")
  g <- y * (a + e_j) - exp(a + e_j) - lgamma(y + 1) -
    e_j^2 / (2 * s2) - log(s * sqrt(2 * pi))
  log(sqrt(2) * tau) + lse_rows(sweep(g, 2, log(ghp$v) + ghp$t^2, "+"))
}
log1mexp <- function(x) ifelse(x > -0.693, log(-expm1(x)), log1p(-exp(x)))  # log(1 - e^x), x < 0

# log P(0) under each family, given log mean
lp0 <- list(
  pois = function(lm, d) -exp(lm),
  nb1 = function(lm, d) -exp(lm) / d * log1p(d),
  nb2 = function(lm, d) -d * log1p(exp(lm) / d),
  pln = function(lm, d) ll_pln(rep(0, length(lm)), exp(lm), d)
)
# full log pmf
lpmf <- list(
  nb1 = function(y, lm, d) dnbinom(y, size = exp(lm) / d, prob = 1 / (1 + d), log = TRUE),
  nb2 = function(y, lm, d) dnbinom(y, size = d, mu = exp(lm), log = TRUE),
  pln = function(y, lm, d) ll_pln(y, exp(lm), d)
)
# Bernoulli log-lik of presence (y = 1) or absence (y = 0) given log P(0)
bern <- function(y, l0) ifelse(y > 0, log1mexp(pmin(l0, -1e-300)), l0)

models <- list(
  A = list(pa = "pois", count = "nb1", hurdle = FALSE),
  B = list(pa = "nb2", count = "nb2", hurdle = FALSE),
  C = list(pa = "pln", count = "pln", hurdle = FALSE),
  D = list(pa = "pois", count = "nb1", hurdle = TRUE),
  E = list(pa = "pois", count = "nb2", hurdle = TRUE)
)

# per-record log-lik given c and dispersion d
rec_ll <- function(m, pa_s, cnt_s, c, d){
  l_pa <- bern(pa_s$y, lp0[[m$pa]](pa_s$log_l + c, d))
  lm <- cnt_s$log_l + c
  if (!m$hurdle) {
    l_ct <- lpmf[[m$count]](cnt_s$y, lm, d)
  } else {
    occ <- bern(cnt_s$y, lp0$pois(lm))
    pos <- cnt_s$y > 0
    l_ct <- occ
    l_ct[pos] <- occ[pos] + lpmf[[m$count]](cnt_s$y[pos], lm[pos], d) -
      log1mexp(lp0[[m$count]](lm[pos], d))
  }
  list(pa = l_pa, count = l_ct)
}

fit_one <- function(mname, sp){
  m <- models[[mname]]
  pa_s <- filter(pa, species == sp)
  cnt_s <- filter(cnt, species == sp)
  negll <- function(par){
    r <- rec_ll(m, pa_s, cnt_s, par[1], exp(par[2]))
    v <- -(sum(r$pa) + sum(r$count))
    if (!is.finite(v)) 1e12 else v
  }
  start_d <- switch(m$count, nb1 = log(50), nb2 = log(0.3), pln = log(2.5))
  best <- NULL
  for (c0 in c(-1, 1, 3)) {
    o <- optim(c(c0, start_d), negll, method = "Nelder-Mead", control = list(maxit = 2000, reltol = 1e-10))
    if (is.null(best) || o$value < best$value) best <- o
  }
  r <- rec_ll(m, pa_s, cnt_s, best$par[1], exp(best$par[2]))
  # predicted P(y > 0) on reported count records
  lm <- cnt_s$log_l + best$par[1]
  l0 <- if (m$hurdle) lp0$pois(lm) else lp0[[m$count]](lm, exp(best$par[2]))
  rep_idx <- !cnt_s$inferred
  tibble(
    species = sp, model = mname, c = best$par[1], disp = exp(best$par[2]),
    ll_total = -best$value, ll_pa = sum(r$pa), ll_count = sum(r$count),
    ll_count_reported = sum(r$count[rep_idx]),
    n_pa = nrow(pa_s), n_count = nrow(cnt_s), n_count_reported = sum(rep_idx),
    obs_ppos_reported = mean(cnt_s$y[rep_idx] > 0),
    pred_ppos_reported = mean(-expm1(l0[rep_idx])),
    obs_ppos_pa = mean(pa_s$y > 0),
    pred_ppos_pa = mean(-expm1(lp0[[m$pa]](pa_s$log_l + best$par[1], exp(best$par[2]))))
  )
}

res <- expand_grid(model = names(models), species = sort(unique(cnt$species))) |>
  purrr::pmap(function(model, species) fit_one(model, species)) |>
  bind_rows()
saveRDS(res, file.path(outdir, "cheap_check_family.rds"))

tot <- res |>
  group_by(model) |>
  summarise(across(c(ll_total, ll_pa, ll_count, ll_count_reported), sum),
            obs_ppos_reported = weighted.mean(obs_ppos_reported, n_count_reported),
            pred_ppos_reported = weighted.mean(pred_ppos_reported, n_count_reported))
options(width = 200, pillar.sigfig = 4)
cat("\nTotals over species (log-likelihoods; higher is better)\n")
print(tot)
cat("\nFocal species\n")
print(res |> filter(species %in% c("arabiensis", "funestus", "gambiae")) |>
        select(species, model, c, disp, ll_total, ll_pa, ll_count, obs_ppos_reported, pred_ppos_reported, obs_ppos_pa, pred_ppos_pa), n = 30)
cat("\nll_total by species and model\n")
print(res |> select(species, model, ll_total) |> pivot_wider(names_from = model, values_from = ll_total), n = 20)
