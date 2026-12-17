# Follow-up checks to 12_size_occurrence_profiles.R (agent_notes/count_followup.md):
#
# 1. The size models of 12, scored on held-out sources: grouped 5-fold
#    cross-validation by source, so a term that only separates sources (about
#    half of the size variance is between sources) can't win by fitting them.
#    Scored on held-out positives whose species and method are in the training
#    folds (the same rows for every model); the SE of each difference is over
#    sources.
# 2. The coefficients of the size models refitted without each species'
#    largest count.
# 3. The size anchor like for like: the mean and median catch given a catch,
#    observed at indoor HLC records over 0.5 months, against each model's
#    prediction for those same records.
# 4. The hurdle's two parts at the HLC count records: the share with a catch,
#    predicted against observed, and the size given a catch (randomised PIT of
#    the zero-truncated part alone), for each fit.
# 5. The occurrence profile: the inferred zeros' change in log-likelihood at the
#    level and duration slope fitted to the reported counts alone.
#
# Usage, from the project root:
#   Rscript extras/count_options/13_size_cv.R <out_dir> <full_dir>
# Reads <full_dir>/fits/<fit>_score.rds, <out_dir>/cache/<fit>_records.rds and
# <out_dir>/tables/profile_occurrence_duration.csv. Writes
# <out_dir>/tables/sizecv_*.csv; stops rather than overwrite.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
full_dir <- args[2]
tab_dir <- file.path(out_dir, "tables")
fit_ids <- c("M0", "M4", "M1b_M4")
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
  f <- file.path(tab_dir, paste0("sizecv_", name, ".csv"))
  stopifnot(!file.exists(f))
  readr::write_csv(x, f)
}
show <- function(x, digits = 3){
  print(as.data.frame(x), digits = digits)
}

sc <- readRDS(file.path(full_dir, "fits", "M4_score.rds"))$rows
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
n_sp <- length(spp)
X_method <- model.matrix(~ method, data = pos_all)[, -1, drop = FALSE]
n_m <- ncol(X_method)

############ the size models (as in 12)
ll_logseries <- function(y, log_g){
  y * (log_g - log1p(exp(log_g))) - log(y) - log(log1p(exp(log_g)))
}
ll_ztnb2 <- function(y, log_mu, log_k){
  k <- exp(log_k)
  mu <- exp(log_mu)
  log_p0 <- -k * log1p(mu / k)
  dnbinom(y, size = k, mu = mu, log = TRUE) - log(-expm1(log_p0))
}
mean_logseries <- function(log_g) exp(log_g) / log1p(exp(log_g))
mean_ztnb2 <- function(log_mu, log_k){
  k <- exp(log_k)
  mu <- exp(log_mu)
  mu / -expm1(-k * log1p(mu / k))
}
spec <- list(
  S0 = list(family = "logseries", method = FALSE, duration = FALSE),
  S0m = list(family = "logseries", method = TRUE, duration = FALSE),
  S0b = list(family = "logseries", method = TRUE, duration = TRUE),
  S1 = list(family = "ztnb2", method = FALSE, duration = FALSE),
  S2 = list(family = "ztnb2", method = TRUE, duration = FALSE),
  S3 = list(family = "ztnb2", method = TRUE, duration = TRUE)
)
fit_size <- function(d, model){
  sp <- spec[[model]]
  y <- d$n
  si <- match(d$species, spp)
  Xm <- model.matrix(~ method, data = d)[, -1, drop = FALSE]
  stopifnot(identical(colnames(Xm), colnames(X_method)))
  mean_by_sp <- tapply(y, factor(d$species, levels = spp), mean)
  mean_by_sp[is.na(mean_by_sp)] <- mean(y)
  lg0 <- log(pmax(mean_by_sp * log(mean_by_sp + 1), 2))
  ztnb <- sp$family == "ztnb2"
  unpack <- function(par){
    i <- 0
    take <- function(n){
      out <- par[i + seq_len(n)]
      i <<- i + n
      out
    }
    a <- take(n_sp)
    lk <- if (ztnb) take(n_sp) else NULL
    nu <- if (sp$method) take(n_m) else rep(0, n_m)
    de <- if (sp$duration) take(1) else 0
    list(a = a, lk = lk, nu = nu, de = de)
  }
  nll <- function(par){
    p <- unpack(par)
    eta <- p$a[si] + drop(Xm %*% p$nu) + p$de * d$L
    v <- if (ztnb) ll_ztnb2(y, eta, p$lk[si]) else ll_logseries(y, eta)
    s <- -sum(v)
    if (!is.finite(s)) 1e300 else s
  }
  start <- c(
    if (ztnb) log(mean_by_sp) else lg0,
    if (ztnb) rep(log(0.2), n_sp),
    if (sp$method) rep(0, n_m),
    if (sp$duration) 0
  )
  o <- optim(start, nll, method = "BFGS", control = list(maxit = 5000, reltol = 1e-12))
  o2 <- optim(o$par, nll, method = "Nelder-Mead", control = list(maxit = 20000))
  if (o2$value < o$value) {
    o <- optim(o2$par, nll, method = "BFGS", control = list(maxit = 5000, reltol = 1e-12))
  }
  list(model = model, family = sp$family, par = unpack(o$par), loglik = -o$value, k = length(start))
}
# per-record log density and mean catch given a catch under a fitted model
predict_size <- function(f, d){
  si <- match(d$species, spp)
  Xm <- model.matrix(~ method, data = d)[, -1, drop = FALSE]
  eta <- f$par$a[si] + drop(Xm %*% f$par$nu) + f$par$de * d$L
  if (f$family == "ztnb2") {
    list(ll = ll_ztnb2(d$n, eta, f$par$lk[si]), mean = mean_ztnb2(eta, f$par$lk[si]))
  } else {
    list(ll = ll_logseries(d$n, eta), mean = mean_logseries(eta))
  }
}

############ 1. grouped 5-fold cross-validation by source
set.seed(20261129)
srcs <- sort(unique(pos_all$source_id))
fold_of <- setNames(sample(rep(1:5, length.out = length(srcs))), srcs)
pos_all <- pos_all |>
  mutate(fold = unname(fold_of[as.character(source_id)]))
cv <- bind_rows(lapply(1:5, function(k){
  train <- pos_all |>
    filter(fold != k)
  test <- pos_all |>
    filter(
      fold == k,
      species %in% train$species,
      method %in% train$method
    )
  bind_rows(lapply(names(spec), function(m){
    f <- fit_size(train, m)
    tibble(
      fold = k,
      model = m,
      row = test$key,
      source_id = test$source_id,
      species = test$species,
      ll = predict_size(f, test)$ll
    )
  }))
}))
n_scored <- n_distinct(cv$row)
cat("held-out positives scored:", n_scored, "of", nrow(pos_all), "\n")
cv_tab <- cv |>
  group_by(model) |>
  summarise(
    n = n(),
    heldout_loglik = sum(ll),
    .groups = "drop"
  )
diff_vs <- function(ref){
  cv |>
    select(model, row, source_id, ll) |>
    left_join(
      cv |>
        filter(model == ref) |>
        select(row, ll_ref = ll),
      by = "row"
    ) |>
    group_by(model, source_id) |>
    summarise(d = sum(ll - ll_ref), .groups = "drop") |>
    group_by(model) |>
    summarise(
      diff = sum(d),
      se_over_sources = sd(d) * sqrt(n()),
      .groups = "drop"
    ) |>
    rename_with(~ paste0(.x, "_vs_", ref), c(diff, se_over_sources))
}
cv_tab <- cv_tab |>
  left_join(diff_vs("S0"), by = "model") |>
  left_join(diff_vs("S0m"), by = "model")
wcsv(cv_tab, "heldout_by_model")
cat("\n== size models, held-out log-likelihood (grouped 5-fold by source)\n")
show(cv_tab)
cv_sp <- cv |>
  filter(species %in% focal) |>
  group_by(species, model) |>
  summarise(heldout_loglik = sum(ll), n = n(), .groups = "drop") |>
  pivot_wider(names_from = model, values_from = heldout_loglik)
wcsv(cv_sp, "heldout_focal")
show(cv_sp)

############ 2. coefficients with and without each species' largest count
drop_max <- pos_all |>
  group_by(species) |>
  filter(row_number() != which.max(n)) |>
  ungroup()
full_fits <- lapply(setNames(names(spec), names(spec)), function(m) fit_size(pos_all, m))
nomax_fits <- lapply(setNames(c("S0m", "S0b", "S3"), c("S0m", "S0b", "S3")), function(m) fit_size(drop_max, m))
coef_tab <- bind_rows(
  lapply(c("S0m", "S0b", "S3"), function(m){
    bind_rows(
      tibble(model = m, data = "all positives", term = c(colnames(X_method), "log duration"), estimate = c(full_fits[[m]]$par$nu, full_fits[[m]]$par$de)),
      tibble(model = m, data = "without each species' largest", term = c(colnames(X_method), "log duration"), estimate = c(nomax_fits[[m]]$par$nu, nomax_fits[[m]]$par$de))
    )
  })
) |>
  mutate(term = sub("^method", "method: ", term))
wcsv(coef_tab, "coefficients_with_without_max")
cat("\n== size coefficients (log scale; method against indoor HLC), with and without each species' largest count\n")
show(coef_tab |> pivot_wider(names_from = c(model, data), values_from = estimate))

############ 3. the size anchor, like for like
ind05 <- pos_all |>
  filter(method == ref_method, study_months == 0.5)
hlc05 <- pos_all |>
  filter(method %in% hlc, study_months == 0.5)
anchor <- bind_rows(lapply(c("S0", "S0m", "S0b", "S3"), function(m){
  bind_rows(
    ind05 |>
      mutate(pred = predict_size(full_fits[[m]], ind05)$mean, records = "indoor HLC, 0.5 months"),
    hlc05 |>
      mutate(pred = predict_size(full_fits[[m]], hlc05)$mean, records = "any HLC, 0.5 months")
  ) |>
    mutate(model = m)
})) |>
  group_by(records, model, species) |>
  summarise(
    n_positive = n(),
    obs_mean = mean(n),
    obs_median = median(n),
    pred_mean = mean(pred),
    .groups = "drop"
  ) |>
  filter(species %in% focal)
wcsv(anchor, "anchor_hlc_positive_size")
cat("\n== mean catch given a catch: observed against each model's prediction for the same records\n")
show(anchor |> select(records, species, n_positive, obs_mean, obs_median, model, pred_mean) |> pivot_wider(names_from = model, values_from = pred_mean))

############ 4. the hurdle's two parts at HLC count records
set.seed(1)
u_all <- runif(1e6)
parts <- bind_rows(lapply(fit_ids, function(id){
  readRDS(file.path(out_dir, "cache", paste0(id, "_records.rds")))$records |>
    filter(set == "count_zeta0", sampling_method %in% hlc) |>
    mutate(fit = id)
})) |>
  mutate(
    short = study_months %in% 0.5,
    # zero-truncated (given a catch) randomised PIT at the positives, from the
    # posterior-mean CDFs
    fc_y = (cdf_y - p_zero) / (1 - p_zero),
    fc_ym1 = pmax(0, (cdf_ym1 - p_zero) / (1 - p_zero)),
    pit_c = if_else(n > 0, fc_ym1 + u_all[row_id] * (fc_y - fc_ym1), NA_real_)
  )
parts_sets <- bind_rows(
  parts |>
    mutate(subset = "all HLC"),
  parts |>
    filter(short) |>
    mutate(subset = "HLC with study_months 0.5")
)
parts_tab <- bind_rows(
  parts_sets,
  parts_sets |>
    filter(species %in% focal) |>
    mutate(subset = paste0(subset, ": ", species))
) |>
  group_by(subset, fit) |>
  summarise(
    n_records = n(),
    obs_share_pos = mean(n > 0),
    pred_share_pos = mean(1 - p_zero),
    n_positive = sum(n > 0),
    size_share_above_median = mean(pit_c[n > 0] > 0.5),
    size_resid_mean = mean(qnorm(pmin(pmax(pit_c[n > 0], 1e-12), 1 - 1e-12))),
    .groups = "drop"
  )
wcsv(parts_tab, "hurdle_parts_hlc")
cat("\n== HLC count records: chance of a catch (predicted against observed) and the size given a catch (share above its predictive median; mean residual)\n")
show(parts_tab |> arrange(subset, fit))

############ 5. occurrence: the inferred zeros at the counts-only fit
occ_fit <- readr::read_csv(file.path(tab_dir, "profile_occurrence_duration.csv"), show_col_types = FALSE) |>
  filter(data == "reported counts")
rec4 <- readRDS(file.path(out_dir, "cache", "M4_records.rds"))$records |>
  filter(set == "inferred", !is.na(study_months)) |>
  mutate(
    L = log(study_months / 0.5),
    lam = -log(pmax(p_zero, 1e-300))
  )
ll_zero <- function(c0, de) sum(-rec4$lam * exp(c0 + de * rec4$L))
inf_tab <- tibble(
  fit_used = c("reported counts: level and slope", "reported counts: slope only (level kept)", "reported counts: level only"),
  c = c(occ_fit$level_shift_c, 0, occ_fit$level_shift_c),
  delta = c(occ_fit$delta_with_level, occ_fit$delta_level_kept, 0)
) |>
  rowwise() |>
  mutate(
    n_inferred = nrow(rec4),
    inferred_loglik_change = ll_zero(c, delta) - ll_zero(0, 0)
  ) |>
  ungroup()
wcsv(inf_tab, "inferred_at_counts_fit")
cat("\n== inferred zeros: change in log-likelihood at the fits to the reported counts alone\n")
show(inf_tab)

message("done ", format(Sys.time()))
