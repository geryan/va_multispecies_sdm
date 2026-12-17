# Checks behind agent_notes/count_followup.md, from values already computed
# (no fits loaded):
#   a. how robust the HLC catch-level comparison is to single large records:
#      one-month HLC records only, the top 1% of counts dropped, medians and
#      the mean PIT residual beside the sums;
#   b. the records behind each species' hurdle gamma: the mean positive count,
#      and the log-series gamma it implies, with and without the largest count;
#   c. premise of a count scale or a positive-part scale: does the size of a
#      positive count rise with lambda' (M4's occurrence intensity)? Pooled,
#      with species effects, and within source;
#   d. premise of a duration term: positive counts and M4's residuals at them
#      against log(study_months), within source;
#   e. premise of method effects per species: residual means by species x
#      method, and how much a species x method interaction explains;
#   f. the inferred-zero audit, two tables it lacked: which group was present
#      at the "1 group" zeros' location-dates and whether those location-dates
#      used genetic identification or stated an absence; and the fitted
#      inferred zeros by sampling method.
#
# Usage, from the project root:
#   Rscript extras/count_options/11_checks.R <out_dir> <full_dir>
# Reads <out_dir>/cache/{<fit>_records,residuals,audit_zeros}.rds,
# <full_dir>/fits/<fit>_score.rds and the store read-only
# (model_data_spatial, full_data_records, complex_members). Writes
# <out_dir>/tables/check_*.csv; stops rather than overwrite.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
full_dir <- args[2]
fit_ids <- c("M0", "M4", "M1b_M4")
focal <- c("arabiensis", "funestus", "gambiae")
hlc <- c("human_landing_catch_ind", "human_landing_catch_out", "human_landing_catch_unk")
tab_dir <- file.path(out_dir, "tables")

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
})
options(width = 220)
wcsv <- function(x, name){
  f <- file.path(tab_dir, paste0("check_", name, ".csv"))
  stopifnot(!file.exists(f))
  readr::write_csv(x, f)
}
show <- function(x, digits = 3){
  print(as.data.frame(x), digits = digits)
}
# slope of y on x after removing group means (within-group), with its SE (the
# SE treats records as independent, so it is too small where records cluster)
within_slope <- function(y, x, g){
  yd <- y - ave(y, g)
  xd <- x - ave(x, g)
  m <- lm(yd ~ xd - 1)
  s <- summary(m)$coefficients
  c(
    slope = s[1, 1],
    se = s[1, 2],
    n = length(y),
    n_groups_varying = length(unique(g[abs(xd) > 1e-9]))
  )
}

############ records
recs <- bind_rows(lapply(fit_ids, function(id){
  ca <- readRDS(file.path(out_dir, "cache", paste0(id, "_records.rds")))$records |>
    filter(set == "count_zeta0") |>
    select(key, row_id, species, sampling_method, source_id, n, study_months, p_zero, mean_y, pit_z0 = pit, pit_resid_z0 = pit_resid)
  sc <- readRDS(file.path(full_dir, "fits", paste0(id, "_score.rds")))$rows |>
    filter(data_type == "count") |>
    select(key, pred_mean, log_mu_mean, pit_resid)
  ca |>
    left_join(sc, by = "key") |>
    mutate(fit = id)
}))
stopifnot(!anyNA(recs$pred_mean))

############ a. HLC catch level, robust versions
h <- recs |>
  filter(sampling_method %in% hlc)
top1 <- quantile(h$n[h$fit == "M0"], 0.99)
cat("HLC records:", sum(h$fit == "M0"), "; top 1% of counts is above", top1, "\n")
subsets <- list(
  `all HLC` = function(x) rep(TRUE, nrow(x)),
  `all HLC, top 1% dropped` = function(x) x$n <= top1,
  `HLC with study_months 0.5` = function(x) x$study_months %in% 0.5,
  `HLC with study_months 0.5, top 1% dropped` = function(x) x$study_months %in% 0.5 & x$n <= top1
)
lvl <- bind_rows(lapply(names(subsets), function(nm){
  x <- h[subsets[[nm]](h), ]
  bind_rows(
    x |>
      mutate(species = "all species"),
    x |>
      filter(species %in% focal)
  ) |>
    group_by(fit, species) |>
    summarise(
      n_records = n(),
      obs_mean = mean(n),
      pred_mean_zeta0 = mean(mean_y),
      obs_over_pred = sum(n) / sum(mean_y),
      obs_share_pos = mean(n > 0),
      pred_share_pos = mean(1 - p_zero),
      obs_median = median(n),
      share_above_pred_median_zeta0 = mean(pit_z0 > 0.5),
      pit_resid_mean_zeta0 = mean(pit_resid_z0),
      pit_resid_mean = mean(pit_resid),
      .groups = "drop"
    ) |>
    mutate(subset = nm, .before = 1)
}))
wcsv(lvl, "hlc_level_robust")
cat("\n== HLC catch level: observed / predicted (zeta = 0) | share of records above their predictive median (zeta = 0) | mean PIT residual (zeta = 0)\n")
print(
  lvl |>
    mutate(v = sprintf("%.2f | %.2f | %.2f", obs_over_pred, share_above_pred_median_zeta0, pit_resid_mean_zeta0)) |>
    select(subset, species, n_records, fit, v) |>
    pivot_wider(names_from = fit, values_from = v) |>
    as.data.frame()
)

############ b. the counts behind the hurdle's gamma
# log-series mean m = -p / ((1 - p) log(1 - p)); its MLE matches the sample
# mean; gamma = p / (1 - p)
ls_gamma <- function(m){
  if (m <= 1) {
    return(0)
  }
  f <- function(q) -plogis(q) / (plogis(-q) * log(plogis(-q))) - m
  p <- plogis(uniroot(f, c(-20, 40))$root)
  p / (1 - p)
}
gam <- readRDS(file.path(full_dir, "fits", "M4_score.rds"))$params |>
  filter(parameter == "gamma_nb") |>
  transmute(species = label, gamma_M4 = mean)
pos <- recs |>
  filter(fit == "M0", n > 0)
gb <- pos |>
  group_by(species) |>
  summarise(
    n_pos = n(),
    max_count = max(n),
    max_method = sampling_method[which.max(n)],
    mean_pos = mean(n),
    mean_pos_without_max = mean(n[-which.max(n)]),
    median_pos = median(n),
    .groups = "drop"
  ) |>
  rowwise() |>
  mutate(
    gamma_logseries = ls_gamma(mean_pos),
    gamma_logseries_without_max = ls_gamma(mean_pos_without_max)
  ) |>
  ungroup() |>
  left_join(gam, by = "species")
wcsv(gb, "hurdle_gamma_and_largest_count")
cat("\n== positive counts by species (all methods), and the log-series gamma they imply\n")
show(gb)
hp <- pos |>
  filter(sampling_method %in% hlc) |>
  group_by(species) |>
  summarise(
    n_pos_hlc = n(),
    mean_pos_hlc = mean(n),
    median_pos_hlc = median(n),
    .groups = "drop"
  )
wcsv(hp, "positive_counts_hlc")
show(hp |> filter(species %in% focal))

############ c. does the size of a positive count rise with lambda'?
sz <- recs |>
  filter(n > 0, fit %in% c("M4", "M0")) |>
  select(fit, key, species, source_id, n, log_mu_mean) |>
  pivot_wider(names_from = fit, values_from = log_mu_mean, names_prefix = "log_lambda_") |>
  mutate(log_count = log(n))
size_tab <- bind_rows(lapply(c("log_lambda_M4", "log_lambda_M0"), function(v){
  x <- sz[[v]]
  pooled <- summary(lm(sz$log_count ~ x))$coefficients
  sp <- summary(lm(sz$log_count ~ x + factor(sz$species)))$coefficients
  ws <- within_slope(sz$log_count, x, paste(sz$source_id, sz$species))
  tibble(
    predictor = v,
    n_positive = nrow(sz),
    slope_pooled = pooled[2, 1],
    se_pooled = pooled[2, 2],
    slope_species = sp[2, 1],
    se_species = sp[2, 2],
    slope_within_source_species = ws[["slope"]],
    se_within = ws[["se"]],
    n_groups_varying = ws[["n_groups_varying"]]
  )
}))
wcsv(size_tab, "size_vs_lambda")
cat("\n== log(positive count) against log lambda' (M4: occurrence intensity; M0: the NB1 mean)\n")
show(size_tab)
size_sp <- sz |>
  group_by(species) |>
  filter(n() >= 20) |>
  summarise(
    n_positive = n(),
    slope_M4 = coef(lm(log_count ~ log_lambda_M4))[2],
    slope_M4_within_source = within_slope(log_count, log_lambda_M4, source_id)[["slope"]],
    .groups = "drop"
  )
wcsv(size_sp, "size_vs_lambda_by_species")
show(size_sp)

############ d. duration
cat("\nstudy_months of reported counts: ", paste(round(quantile(recs$study_months[recs$fit == "M0"], c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE), 2), collapse = " / "), "\n")
stopifnot(all(recs$study_months > 0, na.rm = TRUE))
du <- recs |>
  filter(fit == "M4") |>
  mutate(
    log_months = log(study_months),
    months_class = cut(study_months, c(0, 0.5, 1, 3, 12, Inf), labels = c("0.5", "0.5-1", "1-3", "3-12", "12+"))
  )
cat("\ncount records with study_months missing:", sum(is.na(du$study_months)), "of", nrow(du), "\n")
dd <- du |>
  filter(!is.na(study_months))
dpos <- dd |>
  filter(n > 0)
dur_tab <- tibble(
  what = c(
    "log(positive count) ~ log(months), within source x species",
    "M4 residual at positives ~ log(months), within source x species",
    "M4 residual, all reported counts ~ log(months), within source x species",
    "positive (0/1) ~ log(months), within source x species (linear probability)"
  ),
  rbind(
    within_slope(log(dpos$n), dpos$log_months, paste(dpos$source_id, dpos$species)),
    within_slope(dpos$pit_resid, dpos$log_months, paste(dpos$source_id, dpos$species)),
    within_slope(dd$pit_resid, dd$log_months, paste(dd$source_id, dd$species)),
    within_slope(as.numeric(dd$n > 0), dd$log_months, paste(dd$source_id, dd$species))
  ) |>
    as_tibble()
)
wcsv(dur_tab, "duration_within_source")
cat("\n== duration\n")
show(dur_tab)
dur_bins <- dd |>
  group_by(months_class) |>
  summarise(
    n_records = n(),
    share_pos = mean(n > 0),
    pred_share_pos_M4 = mean(1 - p_zero),
    median_positive = median(n[n > 0]),
    M4_resid_mean_positives = mean(pit_resid[n > 0]),
    .groups = "drop"
  )
wcsv(dur_bins, "duration_bins")
show(dur_bins)
# reported presence-absence records: presence and M4's residual against duration
res <- readRDS(file.path(out_dir, "cache", "residuals.rds"))
sc0 <- readRDS(file.path(full_dir, "fits", "M0_score.rds"))$rows
pa_d <- res |>
  filter(set == "pa", fit == "M4") |>
  left_join(
    sc0 |>
      filter(data_type == "pa") |>
      select(row_id, source_id, study_months, sampling_method),
    by = "row_id"
  )
stopifnot(nrow(pa_d) == sum(sc0$data_type == "pa"))
cat("PA records with study_months missing:", sum(is.na(pa_d$study_months)), "of", nrow(pa_d), "\n")
pa_d <- pa_d |>
  filter(!is.na(study_months))
dur_pa <- tibble(
  what = c(
    "PA presence (0/1) ~ log(months), within source x species (linear probability)",
    "M4 PA residual ~ log(months), within source x species"
  ),
  rbind(
    within_slope(as.numeric(pa_d$n > 0), log(pa_d$study_months), paste(pa_d$source_id, pa_d$species)),
    within_slope(pa_d$resid, log(pa_d$study_months), paste(pa_d$source_id, pa_d$species))
  ) |>
    as_tibble()
)
wcsv(dur_pa, "duration_within_source_pa")
show(dur_pa)
dur_pa_bins <- pa_d |>
  mutate(months_class = cut(study_months, c(0, 0.5, 1, 3, 12, Inf), labels = c("0.5", "0.5-1", "1-3", "3-12", "12+"))) |>
  group_by(months_class) |>
  summarise(
    n_records = n(),
    share_present = mean(n > 0),
    M4_resid_mean = mean(resid),
    M4_resid_mean_presences = mean(resid[n > 0]),
    .groups = "drop"
  )
wcsv(dur_pa_bins, "duration_bins_pa")
show(dur_pa_bins)

############ e. method effects per species
# (a species x method interaction in the residuals is confounded with source:
# a method can be used for a species by only a few sources)
sm <- res |>
  filter(set %in% c("count", "pa")) |>
  mutate(fit = as.character(fit))
# method for PA records too: from the score rows
pa_method <- readRDS(file.path(full_dir, "fits", "M0_score.rds"))$rows |>
  filter(data_type %in% c("count", "pa")) |>
  distinct(row_id, sampling_method)
sm <- sm |>
  left_join(pa_method, by = "row_id")
stopifnot(!anyNA(sm$sampling_method))
inter <- sm |>
  group_by(set, fit) |>
  group_modify(function(x, key){
    m1 <- lm(resid ~ species + sampling_method, data = x)
    m2 <- lm(resid ~ species * sampling_method, data = x)
    a <- anova(m1, m2)
    tibble(
      n = nrow(x),
      r2_main = summary(m1)$r.squared,
      r2_interaction = summary(m2)$r.squared,
      f = a$F[2],
      p = a$`Pr(>F)`[2]
    )
  }) |>
  ungroup()
wcsv(inter, "species_method_interaction")
cat("\n== residuals: species x method interaction\n")
show(inter)
cells <- sm |>
  group_by(set, fit, species, sampling_method) |>
  summarise(
    n = n(),
    resid_mean = mean(resid),
    .groups = "drop"
  )
wcsv(cells, "resid_by_species_method")
show(
  cells |>
    filter(fit == "M4", n >= 30) |>
    group_by(set) |>
    arrange(desc(abs(resid_mean)), .by_group = TRUE) |>
    slice_head(n = 8)
)
############ f. inferred-zero audit: two tables it lacked
suppressPackageStartupMessages(library(targets))
zeros <- readRDS(file.path(out_dir, "cache", "audit_zeros.rds"))
mds <- tar_read(model_data_spatial, store = "_targets")
fdr <- tar_read(full_data_records, store = "_targets")
cm <- tar_read(complex_members, store = "_targets")
spp <- sort(unique(mds$species[!is.na(mds$species)]))
group_of <- setNames(spp, spp)
group_of[cm$species[cm$label == "gambiae_complex"]] <- "gambiae complex"
group_of[cm$species[cm$label == "funestus_complex"]] <- "funestus group"
group_of[cm$species[cm$label == "coustani_complex"]] <- "coustani group"
ld_key <- function(x){
  paste(x$source_id, x$start_date, x$sampling_method, x$sampling_method_detailed, x$latitude, x$longitude, x$study_months, sep = "|")
}
ld_groups <- mds |>
  filter(data_type != "bg", !inferred, n > 0) |>
  mutate(
    ld = ld_key(pick(everything())),
    present_group = unname(group_of[species])
  ) |>
  distinct(ld, present_group)
# how each location-date licensed inferred zeros (generate_model_data_records():
# a record with genetic identification, or a stated absence without a presence)
ld_licence <- fdr |>
  mutate(
    ld = ld_key(pick(everything())),
    stated_absence = binary_absence %in% "yes" & !(binary_presence %in% "yes")
  ) |>
  group_by(ld) |>
  summarise(
    genetic_id = any(genetic_id %in% TRUE),
    stated_absence = any(stated_absence),
    .groups = "drop"
  )
fz <- zeros |>
  filter(fitted, inferred)
stopifnot(nrow(fz) == 79749)
one <- fz |>
  filter(zero_class == "inferred: 1 group") |>
  left_join(ld_groups, by = "ld", relationship = "many-to-many") |>
  left_join(ld_licence, by = "ld")
stopifnot(
  nrow(one) == sum(fz$zero_class == "inferred: 1 group"),
  !anyNA(one$present_group),
  all(one$present_group != one$group)
)
cat("\nfitted inferred zeros whose location-date matched full_data_records:", mean(fz$ld %in% ld_licence$ld), "\n")
one_tab <- one |>
  count(group, present_group, name = "n_zeros") |>
  group_by(group) |>
  mutate(share = n_zeros / sum(n_zeros)) |>
  ungroup() |>
  arrange(group, desc(n_zeros))
wcsv(one_tab, "audit_one_group_present_group")
cat("\n== fitted '1 group' inferred zeros: the one group present at the location-date\n")
show(
  one |>
    count(present_group, name = "n_zeros") |>
    mutate(share = n_zeros / sum(n_zeros)) |>
    arrange(desc(n_zeros))
)
show(
  one |>
    group_by(species) |>
    summarise(
      n_zeros = n(),
      share_gambiae_complex_only = mean(present_group == "gambiae complex"),
      share_funestus_group_only = mean(present_group == "funestus group"),
      .groups = "drop"
    )
)
lic <- fz |>
  left_join(ld_licence, by = "ld") |>
  mutate(
    licence = case_when(
      is.na(genetic_id) ~ "location-date not matched",
      genetic_id & stated_absence ~ "genetic ID and stated absence",
      genetic_id ~ "genetic ID",
      stated_absence ~ "stated absence",
      TRUE ~ "neither"
    )
  )
lic_tab <- lic |>
  count(zero_class, licence, name = "n_zeros") |>
  group_by(zero_class) |>
  mutate(share = n_zeros / sum(n_zeros)) |>
  ungroup()
wcsv(lic_tab, "audit_licence_by_class")
cat("\n== fitted inferred zeros: what licensed them, by class\n")
show(lic_tab)
# which groups the genetically identified records at those location-dates
# belong to (complex labels by their members; other species are non-target)
label_group <- c(
  group_of,
  setNames(unname(group_of[cm$species]), cm$label)
)
label_group <- label_group[!duplicated(names(label_group))]
gid <- fdr |>
  filter(genetic_id %in% TRUE) |>
  mutate(
    ld = ld_key(pick(everything())),
    gid_group = coalesce(unname(label_group[species]), "non-target species")
  ) |>
  group_by(ld) |>
  summarise(
    gid_groups = paste(sort(unique(gid_group)), collapse = " + "),
    .groups = "drop"
  )
gid_tab <- one |>
  left_join(gid, by = "ld") |>
  mutate(gid_groups = coalesce(gid_groups, "no genetic ID")) |>
  count(present_group, gid_groups, name = "n_zeros") |>
  group_by(present_group) |>
  mutate(share = n_zeros / sum(n_zeros)) |>
  ungroup() |>
  arrange(desc(n_zeros))
wcsv(gid_tab, "audit_one_group_genetic_id_groups")
cat("\n== '1 group' zeros: groups of the genetically identified records at their location-dates\n")
show(gid_tab |> head(15))

# by sampling method, with each fit's P(y > 0)
ppos <- bind_rows(lapply(fit_ids, function(id){
  readRDS(file.path(out_dir, "cache", paste0(id, "_records.rds")))$records |>
    filter(set == "inferred") |>
    transmute(row_id, fit = id, p_pos = 1 - p_zero)
})) |>
  pivot_wider(names_from = fit, values_from = p_pos, names_prefix = "p_pos_")
by_method <- fz |>
  left_join(ppos, by = "row_id") |>
  group_by(sampling_method) |>
  summarise(
    n_zeros = n(),
    share_counts = mean(data_type == "count"),
    share_1_group = mean(zero_class == "inferred: 1 group"),
    share_source_never_records_group = mean(!source_records_group),
    n_with_3plus_nearby_lists = sum(n_ref >= 3),
    nearby_share_mean = mean(near_share[n_ref >= 3]),
    p_pos_M0 = mean(p_pos_M0),
    p_pos_M4 = mean(p_pos_M4),
    p_pos_M1b_M4 = mean(p_pos_M1b_M4),
    .groups = "drop"
  ) |>
  arrange(desc(n_zeros))
stopifnot(!anyNA(by_method$p_pos_M4))
wcsv(by_method, "audit_by_method")
cat("\n== fitted inferred zeros by sampling method\n")
show(by_method)

message("done ", format(Sys.time()))
