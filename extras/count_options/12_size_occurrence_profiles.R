# Cheap profile checks for the alternatives in agent_notes/count_followup.md,
# by maximum likelihood on values already computed (no greta, no fit images).
#
# 1. The size of a catch (the hurdle's positive part), on the reported positive
#    counts with a study duration. All species are fitted jointly, so method
#    and duration effects are shared:
#      S0   log-series per species (M4's positive part: size = mu / gamma -> 0)
#      S0b  S0 with method and log duration on log gamma
#      S1   zero-truncated NB2 per species (a mean and a shape)
#      S2   S1 + method on the log mean
#      S3   S2 + log duration on the log mean
#      S4   S3 + M4's log lambda' (centred per species) on the log mean
#    with the mean catch, given a catch, for an indoor HLC over 0.5 study
#    months, against the observed positive HLC counts, and with and without
#    each species' largest count.
# 2. Duration in the occurrence part: with M4's chance of a catch held at its
#    posterior mean, P(y > 0) = 1 - exp(-lambda_eff * exp(c + delta * L)),
#    lambda_eff = -log(1 - P_M4), L = log(study_months / 0.5), fitted to the
#    reported counts, the reported PA records and the inferred zeros, alone and
#    together, and each set's change in log-likelihood at the joint fit.
#    (A profile with the rest held fixed: for direction, not size.)
#
# Usage, from the project root:
#   Rscript extras/count_options/12_size_occurrence_profiles.R <out_dir> <full_dir>
# Reads <full_dir>/fits/M4_score.rds and <out_dir>/cache/M4_records.rds.
# Writes <out_dir>/tables/profile_*.csv; stops rather than overwrite.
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
  f <- file.path(tab_dir, paste0("profile_", name, ".csv"))
  stopifnot(!file.exists(f))
  readr::write_csv(x, f)
}
show <- function(x, digits = 3){
  print(as.data.frame(x), digits = digits)
}

sc <- readRDS(file.path(full_dir, "fits", "M4_score.rds"))$rows

############ 1. size of a catch
pos_all <- sc |>
  filter(data_type == "count", n > 0, !is.na(study_months)) |>
  mutate(
    L = log(study_months / 0.5),
    method = relevel(factor(sampling_method), ref = ref_method)
  ) |>
  group_by(species) |>
  mutate(lam_c = log_mu_mean - mean(log_mu_mean)) |>
  ungroup()
spp <- sort(unique(pos_all$species))
methods <- levels(pos_all$method)
cat("positive counts with a duration:", nrow(pos_all), "; species", length(spp), "\n")

# log pmfs
ll_logseries <- function(y, log_g){
  y * (log_g - log1p(exp(log_g))) - log(y) - log(log1p(exp(log_g)))
}
ll_ztnb2 <- function(y, log_mu, log_k){
  k <- exp(log_k)
  mu <- exp(log_mu)
  log_p0 <- -k * log1p(mu / k)
  dnbinom(y, size = k, mu = mu, log = TRUE) - log(-expm1(log_p0))
}
ztnb2_mean <- function(log_mu, log_k){
  k <- exp(log_k)
  mu <- exp(log_mu)
  mu / -expm1(-k * log1p(mu / k))
}
ztnb2_median <- function(log_mu, log_k){
  k <- exp(log_k)
  mu <- exp(log_mu)
  p0 <- exp(-k * log1p(mu / k))
  qnbinom(p0 + 0.5 * (1 - p0), size = k, mu = mu)
}
logseries_median <- function(log_g){
  g <- exp(log_g)
  y <- 1:5e6
  cdf <- cumsum(exp(ll_logseries(y, log_g)))
  y[which(cdf >= 0.5)[1]]
}

# design pieces
X_method <- model.matrix(~ method, data = pos_all)[, -1, drop = FALSE]
sp_idx <- match(pos_all$species, spp)
n_sp <- length(spp)
n_m <- ncol(X_method)

fit_size <- function(d, model){
  y <- d$n
  si <- match(d$species, spp)
  Xm <- model.matrix(~ method, data = d)[, -1, drop = FALSE]
  stopifnot(identical(colnames(Xm), colnames(X_method)))
  mean_by_sp <- tapply(y, factor(d$species, levels = spp), mean)
  # starting values: the log-series MLE ignores everything but the mean
  lg0 <- log(pmax(mean_by_sp * log(mean_by_sp + 1), 2))
  unpack <- function(par){
    i <- 0
    take <- function(n){
      out <- par[i + seq_len(n)]
      i <<- i + n
      out
    }
    a <- take(n_sp)
    lk <- if (model %in% c("S1", "S2", "S3", "S4")) take(n_sp) else NULL
    nu <- if (model %in% c("S0b", "S2", "S3", "S4")) take(n_m) else rep(0, n_m)
    de <- if (model %in% c("S0b", "S3", "S4")) take(1) else 0
    th <- if (model == "S4") take(1) else 0
    list(a = a, lk = lk, nu = nu, de = de, th = th)
  }
  lin <- function(p) p$a[si] + drop(Xm %*% p$nu) + p$de * d$L + p$th * d$lam_c
  nll <- function(par){
    p <- unpack(par)
    eta <- lin(p)
    v <- if (model %in% c("S0", "S0b")) ll_logseries(y, eta) else ll_ztnb2(y, eta, p$lk[si])
    s <- -sum(v)
    if (!is.finite(s)) 1e300 else s
  }
  start <- c(
    if (model %in% c("S0", "S0b")) lg0 else log(mean_by_sp),
    if (model %in% c("S1", "S2", "S3", "S4")) rep(log(0.2), n_sp),
    if (model %in% c("S0b", "S2", "S3", "S4")) rep(0, n_m),
    if (model %in% c("S0b", "S3", "S4")) 0,
    if (model == "S4") 0
  )
  o <- optim(start, nll, method = "BFGS", control = list(maxit = 5000, reltol = 1e-12))
  o2 <- optim(o$par, nll, method = "Nelder-Mead", control = list(maxit = 20000))
  if (o2$value < o$value) {
    o <- optim(o2$par, nll, method = "BFGS", control = list(maxit = 5000, reltol = 1e-12))
  }
  list(model = model, par = unpack(o$par), loglik = -o$value, k = length(start), convergence = o$convergence)
}

models <- c("S0", "S0b", "S1", "S2", "S3", "S4")
fits <- lapply(setNames(models, models), function(m) fit_size(pos_all, m))
cmp <- tibble(
  model = models,
  description = c(
    "log-series per species (M4's positive part)",
    "log-series, method + log duration on log gamma",
    "zero-truncated NB2 per species (mean, shape)",
    "ZT-NB2 + method on the log mean",
    "ZT-NB2 + method + log duration on the log mean",
    "ZT-NB2 + method + log duration + M4's log lambda' on the log mean"
  ),
  n_par = sapply(fits, `[[`, "k"),
  loglik = sapply(fits, `[[`, "loglik"),
  convergence = sapply(fits, `[[`, "convergence")
) |>
  mutate(
    aic = -2 * loglik + 2 * n_par,
    delta_aic_vs_S0 = aic - aic[model == "S0"]
  )
wcsv(cmp, "size_models")
cat("\n== size of a catch: model comparison (", nrow(pos_all), "positives)\n")
show(cmp)
coefs <- bind_rows(lapply(fits, function(f){
  tibble(
    model = f$model,
    term = c(paste0("method: ", sub("^method", "", colnames(X_method))), "log duration (per log unit)", "log lambda' (M4)"),
    estimate = c(f$par$nu, f$par$de, f$par$th)
  )
})) |>
  filter(model %in% c("S0b", "S3", "S4"))
wcsv(coefs, "size_coefficients")
show(coefs |> pivot_wider(names_from = model, values_from = estimate))

# the mean and median catch, given a catch, for an indoor HLC over 0.5 months
obs_hlc <- pos_all |>
  filter(method %in% hlc, study_months == 0.5) |>
  group_by(species) |>
  summarise(
    n_pos_hlc_0.5 = n(),
    obs_mean_pos_hlc_0.5 = mean(n),
    obs_median_pos_hlc_0.5 = median(n),
    .groups = "drop"
  )
pred_size <- function(f, label){
  if (f$model %in% c("S0", "S0b")) {
    tibble(
      species = spp,
      what = label,
      mean = exp(f$par$a) / log1p(exp(f$par$a)),
      median = sapply(f$par$a, logseries_median),
      shape_k = NA_real_
    )
  } else {
    tibble(
      species = spp,
      what = label,
      mean = ztnb2_mean(f$par$a, f$par$lk),
      median = ztnb2_median(f$par$a, f$par$lk),
      shape_k = exp(f$par$lk)
    )
  }
}
# without each species' largest count (refit with that one record removed)
drop_max <- pos_all |>
  group_by(species) |>
  filter(row_number() != which.max(n)) |>
  ungroup()
fits_nomax <- lapply(setNames(c("S0", "S3"), c("S0", "S3")), function(m) fit_size(drop_max, m))
sz <- bind_rows(
  pred_size(fits$S0, "S0: log-series, all methods pooled"),
  pred_size(fits$S0b, "S0b: log-series, indoor HLC, 0.5 months"),
  pred_size(fits$S3, "S3: ZT-NB2, indoor HLC, 0.5 months"),
  pred_size(fits_nomax$S0, "S0 without the species' largest count"),
  pred_size(fits_nomax$S3, "S3 without the species' largest count")
) |>
  left_join(obs_hlc, by = "species")
wcsv(sz, "size_hlc_mean_median")
cat("\n== mean and median catch given a catch (indoor HLC, 0.5 months where the model has terms); observed: positive HLC counts over 0.5 months\n")
show(
  sz |>
    filter(species %in% focal) |>
    select(species, what, mean, median, shape_k, n_pos_hlc_0.5, obs_mean_pos_hlc_0.5, obs_median_pos_hlc_0.5)
)
show(
  sz |>
    select(species, what, mean) |>
    pivot_wider(names_from = what, values_from = mean)
)

############ 2. duration in the occurrence part
rec <- readRDS(file.path(out_dir, "cache", "M4_records.rds"))$records
occ <- bind_rows(
  sc |>
    filter(data_type == "count") |>
    transmute(set = "reported counts", species, y = as.numeric(n > 0), p = p_pos, study_months),
  sc |>
    filter(data_type == "pa") |>
    transmute(set = "reported PA", species, y = as.numeric(n > 0), p = p_mean, study_months),
  rec |>
    filter(set == "inferred") |>
    transmute(set = paste0("inferred ", data_type, " zeros"), species, y = 0, p = 1 - p_zero, study_months)
) |>
  filter(!is.na(study_months)) |>
  mutate(
    L = log(study_months / 0.5),
    lam = -log1p(-pmin(p, 1 - 1e-12))
  )
stopifnot(!anyNA(occ$lam), all(occ$lam > 0))
occ_ll <- function(d, c0, de){
  lp <- log(d$lam) + c0 + de * d$L
  ifelse(d$y == 1, log(-expm1(-exp(lp))), -exp(lp))
}
# c = 0: M4's level kept, delta alone; free c: a level shift as well, so delta
# is the slope relative to the 0.5-month records (not for the inferred zeros
# alone, which are all 0)
fit_occ <- function(d, free_c){
  ll0 <- sum(occ_ll(d, 0, 0))
  if (free_c) {
    nll <- function(par) -sum(occ_ll(d, par[1], par[2]))
    o <- optim(c(0, 0), nll, method = "BFGS", control = list(reltol = 1e-12))
    return(list(c = o$par[1], delta = o$par[2], gain = -o$value - ll0))
  }
  o <- optimize(function(x) -sum(occ_ll(d, 0, x)), c(-3, 3), tol = 1e-8)
  list(c = 0, delta = o$minimum, gain = -o$objective - ll0)
}
sets <- list(
  `reported counts` = "reported counts",
  `reported PA` = "reported PA",
  `reported counts + PA` = c("reported counts", "reported PA"),
  `inferred zeros (count + PA)` = c("inferred count zeros", "inferred pa zeros"),
  `all` = unique(occ$set)
)
occ_tab <- bind_rows(lapply(names(sets), function(nm){
  d <- occ |>
    filter(set %in% sets[[nm]])
  f0 <- fit_occ(d, free_c = FALSE)
  f1 <- if (any(d$y == 1)) fit_occ(d, free_c = TRUE) else list(c = NA_real_, delta = NA_real_, gain = NA_real_)
  tibble(
    data = nm,
    n = nrow(d),
    share_y1 = mean(d$y),
    delta_level_kept = f0$delta,
    gain_level_kept = f0$gain,
    level_shift_c = f1$c,
    delta_with_level = f1$delta,
    gain_with_level = f1$gain
  )
}))
wcsv(occ_tab, "occurrence_duration")
cat("\n== occurrence: slope of log lambda' on log(study_months / 0.5), M4 held at its posterior mean\n")
show(occ_tab)
# at the joint fits (level and slope), what each set gains or loses
pick_fit <- function(nm) occ_tab |> filter(data == nm)
f_rep <- pick_fit("reported counts + PA")
f_all <- pick_fit("all")
by_set <- occ |>
  group_by(set) |>
  group_modify(function(d, key){
    base <- sum(occ_ll(d, 0, 0))
    tibble(
      n = nrow(d),
      gain_at_reported_fit = sum(occ_ll(d, f_rep$level_shift_c, f_rep$delta_with_level)) - base,
      gain_at_all_fit = sum(occ_ll(d, f_all$level_shift_c, f_all$delta_with_level)) - base
    )
  }) |>
  ungroup() |>
  mutate(
    reported_fit = sprintf("c %.3f, delta %.3f", f_rep$level_shift_c, f_rep$delta_with_level),
    all_fit = sprintf("c %.3f, delta %.3f", f_all$level_shift_c, f_all$delta_with_level)
  )
wcsv(by_set, "occurrence_duration_by_set")
show(by_set)

message("done ", format(Sys.time()))
