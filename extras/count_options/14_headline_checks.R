# Two checks behind the headline of agent_notes/count_followup.md, section 4:
#
# a. Does the size of a catch follow lambda'? The slope of log(positive count)
#    on M4's log lambda' within source x species, and within source x species x
#    method, for all positive counts and for those where M4's P(y > 0) < 0.5 or
#    < 0.3 (where occurrence is far from saturated, so lambda' is better
#    determined by it).
# b. Proposal A at the single-collection HLC records, in-sample: M4's chance of
#    a catch times the mean catch given a catch from the log-series with method
#    and duration on log gamma (S0b of 12_size_occurrence_profiles.R, refitted
#    here the same way). Observed / predicted and the share of catches above
#    their predictive median given a catch, beside M4's.
# c. What S0b's terms on log gamma do to the mean catch given a catch, at each
#    focal species' indoor-HLC, 0.5-month gamma.
#
# Usage, from the project root:
#   Rscript extras/count_options/14_headline_checks.R <out_dir> <full_dir>
# Reads <full_dir>/fits/M4_score.rds and <out_dir>/cache/M4_records.rds.
# Writes <out_dir>/tables/headline_*.csv; stops rather than overwrite.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
full_dir <- args[2]
tab_dir <- file.path(out_dir, "tables")
focal <- c("arabiensis", "funestus", "gambiae")
hlc <- c("human_landing_catch_ind", "human_landing_catch_out", "human_landing_catch_unk")
ref_method <- "human_landing_catch_ind"

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
})
options(width = 220)
wcsv <- function(x, name){
  f <- file.path(tab_dir, paste0("headline_", name, ".csv"))
  stopifnot(!file.exists(f))
  readr::write_csv(x, f)
}
show <- function(x, digits = 3){
  print(as.data.frame(x), digits = digits)
}
within_slope <- function(y, x, g){
  yd <- y - ave(y, g)
  xd <- x - ave(x, g)
  m <- lm(yd ~ xd - 1)
  s <- summary(m)$coefficients
  tibble(
    slope = s[1, 1],
    se = s[1, 2],
    n = length(y),
    n_groups_varying = length(unique(g[abs(xd) > 1e-9])),
    sd_x_within = sd(xd[abs(xd) > 1e-9])
  )
}

sc <- readRDS(file.path(full_dir, "fits", "M4_score.rds"))$rows

############ a. size against lambda', away from saturation
pos <- sc |>
  filter(data_type == "count", n > 0) |>
  mutate(log_count = log(n))
slopes <- bind_rows(lapply(c(1, 0.5, 0.3), function(cut){
  d <- pos |>
    filter(p_pos < cut)
  bind_rows(
    within_slope(d$log_count, d$log_mu_mean, paste(d$source_id, d$species)) |>
      mutate(within = "source x species"),
    within_slope(d$log_count, d$log_mu_mean, paste(d$source_id, d$species, d$sampling_method)) |>
      mutate(within = "source x species x method")
  ) |>
    mutate(records = if (cut == 1) "all positive counts" else paste0("M4 P(y > 0) < ", cut), .before = 1)
}))
wcsv(slopes, "size_vs_lambda_unsaturated")
cat("\n== log(positive count) on M4's log lambda', within groups\n")
show(slopes)

############ b. proposal A at single-collection HLC records (in-sample)
ll_logseries <- function(y, log_g){
  y * (log_g - log1p(exp(log_g))) - log(y) - log(log1p(exp(log_g)))
}
pos_all <- pos |>
  filter(!is.na(study_months)) |>
  mutate(
    L = log(study_months / 0.5),
    method = relevel(factor(sampling_method), ref = ref_method)
  )
spp <- sort(unique(pos_all$species))
Xm <- model.matrix(~ method, data = pos_all)[, -1, drop = FALSE]
si <- match(pos_all$species, spp)
mean_by_sp <- tapply(pos_all$n, factor(pos_all$species, levels = spp), mean)
nll <- function(par){
  a <- par[seq_along(spp)]
  nu <- par[length(spp) + seq_len(ncol(Xm))]
  de <- par[length(par)]
  s <- -sum(ll_logseries(pos_all$n, a[si] + drop(Xm %*% nu) + de * pos_all$L))
  if (!is.finite(s)) 1e300 else s
}
start <- c(log(pmax(mean_by_sp * log(mean_by_sp + 1), 2)), rep(0, ncol(Xm)), 0)
o <- optim(start, nll, method = "BFGS", control = list(maxit = 5000, reltol = 1e-12))
o2 <- optim(o$par, nll, method = "Nelder-Mead", control = list(maxit = 20000))
if (o2$value < o$value) {
  o <- optim(o2$par, nll, method = "BFGS", control = list(maxit = 5000, reltol = 1e-12))
}
a_s <- setNames(o$par[seq_along(spp)], spp)
nu <- setNames(o$par[length(spp) + seq_len(ncol(Xm))], sub("^method", "", colnames(Xm)))
de <- o$par[length(o$par)]
cat("S0b refitted: log-lik", -o$value, "; duration", de, "; indoor CDC light trap", nu[["cdc_lt_ind"]], "\n")
log_gamma_of <- function(species, method, months){
  a_s[species] + ifelse(method == ref_method, 0, nu[method]) + de * log(months / 0.5)
}

set.seed(1)
u_all <- runif(1e6)
rec <- readRDS(file.path(out_dir, "cache", "M4_records.rds"))$records |>
  filter(set == "count_zeta0", sampling_method %in% hlc, study_months %in% 0.5) |>
  mutate(
    log_g = unname(log_gamma_of(species, sampling_method, study_months)),
    size_mean_A = exp(log_g) / log1p(exp(log_g)),
    mean_A = (1 - p_zero) * size_mean_A
  )
stopifnot(!anyNA(rec$mean_A))
# randomised PIT of the size given a catch, under A's log-series
pit_c <- rep(NA_real_, nrow(rec))
for (i in which(rec$n > 0)) {
  y <- rec$n[i]
  cdf <- cumsum(exp(ll_logseries(seq_len(y), rec$log_g[i])))
  lo <- if (y == 1) 0 else cdf[y - 1]
  pit_c[i] <- lo + u_all[rec$row_id[i]] * (cdf[y] - lo)
}
rec$pit_c_A <- pit_c
# M4's own, from its posterior-mean CDFs (as in 13_size_cv.R)
rec <- rec |>
  mutate(
    fc_y = (cdf_y - p_zero) / (1 - p_zero),
    fc_ym1 = pmax(0, (cdf_ym1 - p_zero) / (1 - p_zero)),
    pit_c_M4 = if_else(n > 0, fc_ym1 + u_all[row_id] * (fc_y - fc_ym1), NA_real_)
  )
top1 <- quantile(rec$n, 0.99)
a_tab <- bind_rows(
  rec |>
    mutate(subset = "HLC with study_months 0.5"),
  rec |>
    filter(n <= top1) |>
    mutate(subset = "HLC with study_months 0.5, top 1% dropped"),
  rec |>
    filter(species %in% focal) |>
    mutate(subset = paste0("HLC with study_months 0.5: ", species)),
  rec |>
    filter(sampling_method == ref_method) |>
    mutate(subset = "indoor HLC with study_months 0.5")
) |>
  group_by(subset) |>
  summarise(
    n_records = n(),
    obs_share_pos = mean(n > 0),
    pred_share_pos_M4 = mean(1 - p_zero),
    obs_mean = mean(n),
    pred_mean_M4 = mean(mean_y),
    pred_mean_A = mean(mean_A),
    obs_over_pred_M4 = sum(n) / sum(mean_y),
    obs_over_pred_A = sum(n) / sum(mean_A),
    size_share_above_median_M4 = mean(pit_c_M4[n > 0] > 0.5),
    size_share_above_median_A = mean(pit_c_A[n > 0] > 0.5),
    .groups = "drop"
  )
wcsv(a_tab, "proposal_A_single_collection_hlc")
cat("\n== proposal A (in-sample) at single-collection HLC records, beside M4\n")
show(a_tab)

############ c. S0b's terms as factors on the mean catch given a catch
ls_mean <- function(lg) exp(lg) / log1p(exp(lg))
fac <- bind_rows(lapply(focal, function(s){
  lg0 <- a_s[[s]]
  tibble(
    species = s,
    term = c(paste0("method: ", names(nu)), "duration 0.5 -> 12 months"),
    factor_on_gamma = exp(c(nu, de * log(24))),
    factor_on_mean_catch = ls_mean(lg0 + c(nu, de * log(24))) / ls_mean(lg0),
    mean_catch_reference = ls_mean(lg0)
  )
}))
wcsv(fac, "s0b_factors_on_mean_catch")
cat("\n== S0b's terms: factors on gamma and on the mean catch given a catch (indoor HLC, 0.5 months reference)\n")
show(fac)

message("done ", format(Sys.time()))
