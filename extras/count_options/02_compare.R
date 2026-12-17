# Compare the scored fits of the count-model comparison
# (agent_notes/count_options.md) against the reduced M0, with the M0-to-M0b
# difference (same model, another seed) as the yardstick.
#
# Usage, from the project root:
#   Rscript extras/count_options/02_compare.R <out_dir> <fit_id> ...
# The first fit id is the reference (M0); "M0b" if present is its replicate.
# Reads <out_dir>/fits/<fit_id>_score.rds and the map rasters; writes tables
# (csv) and figures (png) to <out_dir>/tables and <out_dir>/figures.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
fit_ids <- args[-1]
ref <- fit_ids[1]

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(terra)
  library(tidyterra)
})
tab_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
dir.create(tab_dir, showWarnings = FALSE)
dir.create(fig_dir, showWarnings = FALSE)
fits_dir <- file.path(out_dir, "fits")

sc <- lapply(
  fit_ids,
  function(id) readRDS(file.path(fits_dir, paste0(id, "_score.rds")))
)
names(sc) <- fit_ids
fit_levels <- fit_ids
focal <- c("arabiensis", "funestus", "gambiae")
species_order <- sc[[ref]]$params |>
  filter(parameter == "alpha") |>
  pull(label)

wcsv <- function(x, name) readr::write_csv(x, file.path(tab_dir, paste0(name, ".csv")))
wpng <- function(p, name, w = 10, h = 7) ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 150)

# The yardstick: M0b is M0 with another seed, so its difference from M0 is
# what chance alone gives. For a difference column `col` (a variant minus M0,
# within groups `by`), adds `col`_m0b_abs (|M0b's difference| in the same
# group) and `col`_within_m0b (the variant's |difference| is no larger).
yard <- function(d, by, col){
  if (!"M0b" %in% fit_ids) {
    return(d)
  }
  y <- d |>
    filter(fit == "M0b") |>
    select(all_of(by), m0b_value = all_of(col))
  d |>
    left_join(y, by = by) |>
    mutate(
      "{col}_m0b_abs" := abs(m0b_value),
      "{col}_within_m0b" := abs(.data[[col]]) <= abs(m0b_value)
    ) |>
    select(-m0b_value)
}

############ convergence
conv <- bind_rows(
  lapply(
    fit_ids,
    function(id){
      cv <- sc[[id]]$conv
      summ <- function(d) d |>
        summarise(
          n_par = n(),
          rhat_rank_max = max(rhat_rank, na.rm = TRUE),
          n_rhat_rank_over_1.05 = sum(rhat_rank > 1.05, na.rm = TRUE),
          n_rhat_rank_over_1.1 = sum(rhat_rank > 1.1, na.rm = TRUE),
          rhat_classic_max = max(rhat_classic, na.rm = TRUE),
          n_rhat_classic_over_1.1 = sum(rhat_classic > 1.1, na.rm = TRUE),
          ess_bulk_min = min(ess_bulk, na.rm = TRUE),
          ess_bulk_median = median(ess_bulk, na.rm = TRUE),
          ess_tail_min = min(ess_tail, na.rm = TRUE)
        )
      bind_rows(
        summ(cv) |> mutate(group = "all"),
        cv |> group_by(group) |> summ()
      ) |>
        mutate(fit = id, .before = 1)
    }
  )
)
wcsv(conv, "convergence")

############ elpd differences on the common records
key_rows <- function(id) sc[[id]]$rows |>
  select(key, data_type, species, row_id, source_id, sampling_method, n, elpd_loo, pareto_k)
common_keys <- Reduce(intersect, lapply(fit_ids, function(id) sc[[id]]$rows$key))
ref_rows <- key_rows(ref) |>
  filter(key %in% common_keys)
big <- ref_rows$data_type == "count" & ref_rows$n >= 1000

elpd_pairs <- bind_rows(
  lapply(
    setdiff(fit_ids, ref),
    function(id){
      other <- key_rows(id) |>
        filter(key %in% common_keys) |>
        select(key, elpd_other = elpd_loo, k_other = pareto_k)
      ref_rows |>
        inner_join(other, by = "key") |>
        mutate(
          fit = id,
          diff = elpd_other - elpd_loo,
          k_max = pmax(pareto_k, k_other)
        )
    }
  )
) |>
  mutate(
    data_group = ifelse(data_type %in% c("count", "pa"), "count + pa", "po + bg"),
    big_count = data_type == "count" & n >= 1000
  )

sum_diff <- function(d) d |>
  summarise(
    n = n(),
    elpd_diff = sum(diff),
    se = sqrt(n() * var(diff)),
    n_k_over_0.7 = sum(k_max > 0.7),
    .groups = "drop"
  )
elpd_overall <- bind_rows(
  elpd_pairs |> group_by(fit, data_group) |> sum_diff() |> rename(subset = data_group),
  elpd_pairs |> group_by(fit, subset = data_type) |> sum_diff(),
  elpd_pairs |> filter(data_type == "count", !big_count) |> group_by(fit) |> sum_diff() |>
    mutate(subset = "count, excluding counts >= 1000"),
  elpd_pairs |> filter(data_group == "count + pa", !big_count) |> group_by(fit) |> sum_diff() |>
    mutate(subset = "count + pa, excluding counts >= 1000")
) |>
  mutate(fit = factor(fit, fit_levels)) |>
  arrange(subset, fit)
# the yardstick: the M0b row of each subset
if ("M0b" %in% fit_ids) {
  elpd_overall <- elpd_overall |>
    group_by(subset) |>
    mutate(
      m0b_abs_diff = abs(elpd_diff[fit == "M0b"]),
      within_m0b = abs(elpd_diff) <= m0b_abs_diff
    ) |>
    ungroup()
}
wcsv(elpd_overall, "elpd_diff_vs_M0")

elpd_species <- bind_rows(
  elpd_pairs |> group_by(fit, species, data_type) |> sum_diff(),
  elpd_pairs |> filter(data_group == "count + pa") |> group_by(fit, species) |> sum_diff() |>
    mutate(data_type = "count + pa")
) |>
  yard(c("species", "data_type"), "elpd_diff")
wcsv(elpd_species, "elpd_diff_vs_M0_by_species")

pk <- bind_rows(
  lapply(
    fit_ids,
    function(id) sc[[id]]$rows |>
      filter(key %in% common_keys) |>
      group_by(data_type) |>
      summarise(
        n = n(),
        k_over_0.7 = sum(pareto_k > 0.7),
        k_over_1 = sum(pareto_k > 1),
        k_max = max(pareto_k),
        .groups = "drop"
      ) |>
      mutate(fit = id, .before = 1)
  )
)
wcsv(pk, "pareto_k")

p_elpd <- elpd_overall |>
  filter(subset %in% c("count", "pa", "count + pa", "po + bg", "count, excluding counts >= 1000")) |>
  ggplot(aes(x = fit, y = elpd_diff, ymin = elpd_diff - 2 * se, ymax = elpd_diff + 2 * se)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_pointrange() +
  facet_wrap(~subset, scales = "free_y") +
  labs(
    x = NULL,
    y = "elpd (PSIS-LOO) minus reduced M0, ± 2 SE",
    title = "Expected log predictive density against the reduced M0, on records common to all fits"
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
wpng(p_elpd, "elpd_diff_vs_M0")

p_elpd_sp <- elpd_species |>
  filter(data_type %in% c("count", "pa", "count + pa")) |>
  mutate(species = factor(species, species_order)) |>
  ggplot(aes(x = fit, y = elpd_diff, ymin = elpd_diff - 2 * se, ymax = elpd_diff + 2 * se, colour = data_type)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_pointrange(position = position_dodge(width = 0.5), size = 0.2) +
  facet_wrap(~species, scales = "free_y", ncol = 6) +
  labs(x = NULL, y = "elpd minus reduced M0, ± 2 SE", colour = NULL) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), legend.position = "bottom")
wpng(p_elpd_sp, "elpd_diff_vs_M0_by_species", w = 14, h = 9)

############ counts: reported (non-inferred) records
counts <- bind_rows(
  lapply(
    fit_ids,
    function(id) sc[[id]]$rows |>
      filter(key %in% common_keys, data_type == "count") |>
      mutate(fit = id)
  )
) |>
  mutate(fit = factor(fit, fit_levels))

cov_summ <- function(d) d |>
  summarise(
    n_records = n(),
    obs_share_pos = mean(n > 0),
    pred_share_pos = mean(p_pos),
    coverage_50 = mean(abs(pit - 0.5) <= 0.25),
    coverage_90 = mean(abs(pit - 0.5) <= 0.45),
    coverage_99 = mean(abs(pit - 0.5) <= 0.495),
    pit_resid_mean = mean(pit_resid),
    pit_resid_sd = sd(pit_resid),
    share_pit_above_0.99 = mean(pit > 0.99),
    .groups = "drop"
  )
count_species <- bind_rows(
  counts |> group_by(fit, species) |> cov_summ(),
  counts |> group_by(fit) |> cov_summ() |> mutate(species = "all species")
)
# differences from M0, with the yardstick
count_species <- count_species |>
  group_by(species) |>
  mutate(
    pred_share_pos_diff = pred_share_pos - pred_share_pos[fit == ref],
    coverage_90_diff = coverage_90 - coverage_90[fit == ref],
    pit_resid_mean_diff = pit_resid_mean - pit_resid_mean[fit == ref]
  ) |>
  ungroup() |>
  yard("species", "pred_share_pos_diff") |>
  yard("species", "coverage_90_diff") |>
  yard("species", "pit_resid_mean_diff")
wcsv(count_species, "count_metrics_by_species")
# panel titles with each species' number of reported counts, so the species
# with little data are plain to see
n_lab <- count_species |>
  filter(fit == ref) |>
  mutate(lab = paste0(species, " (n = ", n_records, ")"))
species_lab <- function(sp) factor(
  n_lab$lab[match(sp, n_lab$species)],
  n_lab$lab[match(c("all species", species_order), n_lab$species)]
)
count_big <- bind_rows(
  counts |> filter(n >= 1000) |> group_by(fit) |> cov_summ() |> mutate(subset = "counts >= 1000"),
  counts |> filter(n < 1000) |> group_by(fit) |> cov_summ() |> mutate(subset = "counts < 1000")
)
wcsv(count_big, "count_metrics_big_counts")
wcsv(
  counts |>
    filter(n >= 1000) |>
    select(fit, species, n, source_id, sampling_method, p_pos, pred_mean, pit, elpd_loo, pareto_k) |>
    arrange(desc(n), fit),
  "counts_ge_1000_by_record"
)

p_ppos <- count_species |>
  filter(species != "all species") |>
  mutate(species = species_lab(species)) |>
  ggplot(aes(x = fit, y = pred_share_pos)) +
  geom_hline(aes(yintercept = obs_share_pos), colour = "firebrick", linetype = 2) +
  geom_point() +
  facet_wrap(~species, ncol = 6) +
  labs(
    x = NULL,
    y = "predicted share of reported counts above 0 (dashed: observed)"
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))
wpng(p_ppos, "count_p_pos_by_species", w = 14, h = 9)

p_cov <- count_species |>
  pivot_longer(c(coverage_50, coverage_90, coverage_99), names_to = "level", values_to = "coverage") |>
  mutate(
    nominal = as.numeric(sub("coverage_", "", level)) / 100,
    species = species_lab(species)
  ) |>
  ggplot(aes(x = fit, y = coverage, colour = level)) +
  geom_hline(aes(yintercept = nominal, colour = level), linetype = 2) +
  geom_point() +
  facet_wrap(~species, ncol = 6) +
  labs(x = NULL, y = "share of reported counts inside the central predictive interval (dashed: nominal)", colour = NULL) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), legend.position = "bottom")
wpng(p_cov, "count_coverage_by_species", w = 14, h = 10)

p_pit <- counts |>
  ggplot(aes(x = pit)) +
  geom_histogram(breaks = seq(0, 1, 0.05), fill = "grey40") +
  facet_wrap(~fit) +
  labs(x = "randomised PIT, reported counts, all species", y = "records") +
  theme_bw()
wpng(p_pit, "count_pit_hist")

p_pit_focal <- counts |>
  filter(species %in% focal) |>
  ggplot(aes(x = pit)) +
  geom_histogram(breaks = seq(0, 1, 0.05), fill = "grey40") +
  facet_grid(species ~ fit, scales = "free_y") +
  labs(x = "randomised PIT, reported counts", y = "records") +
  theme_bw()
wpng(p_pit_focal, "count_pit_hist_focal", w = 14, h = 6)

# residual structure: by source and by method
by_source <- counts |>
  group_by(fit, source_id) |>
  summarise(n = n(), resid_mean = mean(pit_resid), .groups = "drop")
source_summ <- by_source |>
  filter(n >= 10) |>
  group_by(fit) |>
  summarise(
    n_sources = n(),
    sd_source_mean_resid = sd(resid_mean),
    share_sources_abs_mean_over_1 = mean(abs(resid_mean) > 1),
    .groups = "drop"
  )
by_method <- counts |>
  group_by(fit, sampling_method) |>
  summarise(n = n(), resid_mean = mean(pit_resid), resid_sd = sd(pit_resid), .groups = "drop")
wcsv(source_summ, "count_resid_by_source_summary")
wcsv(by_method, "count_resid_by_method")
wcsv(by_source, "count_resid_by_source")

p_src <- by_source |>
  filter(n >= 10) |>
  ggplot(aes(x = fit, y = resid_mean)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_boxplot(outlier.size = 0.5) +
  labs(x = NULL, y = "mean PIT residual per source (sources with >= 10 reported counts)") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p_meth <- by_method |>
  ggplot(aes(x = fit, y = resid_mean)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_point() +
  facet_wrap(~sampling_method) +
  labs(x = NULL, y = "mean PIT residual, reported counts") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))
wpng(p_src, "count_resid_by_source", w = 8, h = 5)
wpng(p_meth, "count_resid_by_method", w = 12, h = 8)

############ presence-absence: binned calibration (reported records)
pa <- bind_rows(
  lapply(
    fit_ids,
    function(id) sc[[id]]$rows |>
      filter(key %in% common_keys, data_type == "pa") |>
      mutate(fit = id)
  )
) |>
  mutate(fit = factor(fit, fit_levels))
pa_bins <- pa |>
  mutate(bin = cut(p_mean, breaks = seq(0, 1, 0.1), include.lowest = TRUE)) |>
  group_by(fit, bin) |>
  summarise(n_records = n(), pred = mean(p_mean), obs = mean(n), .groups = "drop")
pa_species <- pa |>
  group_by(fit, species) |>
  summarise(
    n_records = n(),
    obs_share = mean(n),
    pred_share = mean(p_mean),
    brier = mean((p_mean - n)^2),
    .groups = "drop"
  )
pa_ece <- pa |>
  mutate(bin = cut(p_mean, breaks = seq(0, 1, 0.1), include.lowest = TRUE)) |>
  group_by(fit, bin) |>
  summarise(n_records = n(), gap = abs(mean(p_mean) - mean(n)), .groups = "drop") |>
  group_by(fit) |>
  summarise(ece = sum(n_records * gap) / sum(n_records), .groups = "drop")
wcsv(pa_bins, "pa_calibration_bins")
wcsv(pa_species, "pa_calibration_by_species")
wcsv(pa_ece, "pa_calibration_ece")
p_cal <- pa_bins |>
  ggplot(aes(x = pred, y = obs)) +
  geom_abline(colour = "grey50") +
  geom_line() +
  geom_point(aes(size = n_records)) +
  facet_wrap(~fit) +
  coord_equal() +
  labs(x = "predicted P(present), binned", y = "observed share present", size = "records") +
  theme_bw()
wpng(p_cal, "pa_calibration")

############ parameters
params <- bind_rows(
  lapply(fit_ids, function(id) sc[[id]]$params |> mutate(fit = id, .before = 1))
) |>
  mutate(fit = factor(fit, fit_levels))
wcsv(params, "parameters")
p_par <- params |>
  filter(parameter %in% c("alpha", "gamma_nb", "k")) |>
  mutate(label = factor(label, species_order)) |>
  ggplot(aes(x = fit, y = mean, ymin = q05, ymax = q95, colour = parameter)) +
  geom_pointrange(size = 0.2) +
  facet_wrap(~label, ncol = 6, scales = "free_y") +
  scale_y_continuous(trans = "identity") +
  labs(x = NULL, y = "posterior mean and 90% interval", colour = NULL) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), legend.position = "bottom")
wpng(p_par, "parameters_by_species", w = 14, h = 9)
p_sre <- params |>
  filter(parameter %in% c("sampling_re", "zeta_sd", "zeta_abs_mean", "delta")) |>
  ggplot(aes(x = fit, y = mean, ymin = q05, ymax = q95)) +
  geom_pointrange(size = 0.2) +
  facet_wrap(~paste(parameter, label), scales = "free_y") +
  labs(x = NULL, y = "posterior mean and 90% interval") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))
wpng(p_sre, "parameters_shared", w = 14, h = 9)

############ maps: abundance ratios and range change against M0
map_dir <- file.path(fits_dir, "maps")
mrast <- function(id, what) rast(file.path(map_dir, paste0(id, "_", what, ".tif")))
lam_ref <- mrast(ref, "lambda")
rng_ref <- mrast(ref, "range")
cell_area <- cellSize(rng_ref[[1]], unit = "km")

range_change <- bind_rows(
  lapply(
    setdiff(fit_ids, ref),
    function(id){
      rng <- mrast(id, "range")
      bind_rows(
        lapply(
          names(rng),
          function(sp){
            a <- rng_ref[[sp]]
            b <- rng[[sp]]
            area <- function(m) global(m * cell_area, "sum", na.rm = TRUE)[[1]]
            tibble(
              fit = id,
              species = sp,
              range_km2_M0 = area(a == 1),
              range_km2 = area(b == 1),
              gained_km2 = area(a == 0 & b == 1),
              lost_km2 = area(a == 1 & b == 0)
            )
          }
        )
      )
    }
  )
) |>
  mutate(
    range_ratio = range_km2 / range_km2_M0,
    jaccard = (range_km2_M0 - lost_km2) / (range_km2_M0 + gained_km2),
    log_range_ratio = log(range_ratio),
    one_minus_jaccard = 1 - jaccard
  ) |>
  yard("species", "log_range_ratio") |>
  yard("species", "one_minus_jaccard")
wcsv(range_change, "range_change_vs_M0")

# abundance ratio (median lambda, indoor HLC), log10, inside M0's range or the
# variant's; "normalised" divides each species' ratio by its median over that
# area, which removes a level shift (M3's lambda is on another scale)
ratio_summ <- list()
for (id in setdiff(fit_ids, ref)) {
  lam <- mrast(id, "lambda")
  rng <- mrast(id, "range")
  lr <- log10(lam / lam_ref)
  inside <- (rng_ref == 1) | (rng == 1)
  lr_in <- mask(lr, inside, maskvalues = c(0, NA))
  med <- global(lr_in, median, na.rm = TRUE)[, 1]
  ratio_summ[[id]] <- tibble(
    fit = id,
    species = names(lr),
    log10_ratio_median = med,
    log10_ratio_q05 = global(lr_in, function(x) quantile(x, 0.05, na.rm = TRUE))[, 1],
    log10_ratio_q95 = global(lr_in, function(x) quantile(x, 0.95, na.rm = TRUE))[, 1]
  )
  lr_norm <- lr_in - med
  for (norm in c(FALSE, TRUE)) {
    r <- if (norm) lr_norm else lr_in
    lim <- if (norm) 1 else max(1, ceiling(max(abs(global(r, range, na.rm = TRUE)), na.rm = TRUE)))
    p <- ggplot() +
      geom_spatraster(data = r) +
      facet_wrap(~lyr, ncol = 6) +
      scale_fill_distiller(
        palette = "RdBu",
        limits = c(-lim, lim),
        oob = scales::squish,
        na.value = "grey90",
        name = if (norm) "log10 ratio,\nminus species median" else "log10 ratio"
      ) +
      labs(
        title = paste0(
          id, " / reduced M0: median lambda (indoor HLC)",
          if (norm) ", each species centred on its median ratio" else ""
        ),
        subtitle = "inside either fit's range"
      ) +
      theme_void()
    wpng(p, paste0("abundance_ratio_", id, if (norm) "_normalised" else ""), w = 14, h = 10)
  }
}
# spread_90: the 5-95% spread of the log10 ratio over the range, i.e. how
# much the pattern changes apart from a level shift (M0b's is chance alone)
wcsv(
  bind_rows(ratio_summ) |>
    mutate(log10_ratio_spread_90 = log10_ratio_q95 - log10_ratio_q05) |>
    yard("species", "log10_ratio_median") |>
    yard("species", "log10_ratio_spread_90"),
  "abundance_ratio_vs_M0"
)

message("comparison written ", format(Sys.time()))
