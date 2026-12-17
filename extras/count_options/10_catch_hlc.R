# Catch per indoor human landing catch (HLC) for the full-length fits
# (agent_notes/count_followup.md).
#
# Under NB1 (the production fit, M0) a record's expected count is lambda' =
# lambda * offset (method effect in, zeta = 0 for an average source), so the
# lambda map is catch per HLC per unit offset. Under the hurdle (M4, M1b_M4)
# lambda' sets only the chance of a catch, P(y > 0) = 1 - exp(-lambda'), and
#   E[y] = P(y > 0) * lambda' / (1 - (1 + gamma)^(-lambda' / gamma)),
# where the second factor is the mean positive catch. When lambda' is small
# against gamma / log(1 + gamma) the zero-truncated NB1 is close to a
# logarithmic distribution with mean gamma / log(1 + gamma), whatever lambda'
# is. This script maps E[y] (07_followup_eval.R made the rasters), compares it
# between fits, measures how far the mean positive catch varies over space,
# and checks E[y] against the counts recorded by HLC.
#
# Usage, from the project root:
#   Rscript extras/count_options/10_catch_hlc.R <out_dir> <full_dir>
# Reads <out_dir>/maps/<fit>_{catch_hlc,lambda_offset_hlc}.tif,
# <out_dir>/cache/<fit>_records.rds, <full_dir>/fits/<fit>_score.rds and
# <full_dir>/fits/maps/<fit>_range.tif, and the 10 km inputs. Writes
# <out_dir>/tables/catch_*.csv and <out_dir>/figures/catch_hlc/*.png; stops
# rather than overwrite.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
full_dir <- args[2]
fit_ids <- c("M0", "M4", "M1b_M4")
hurdle_ids <- c("M4", "M1b_M4")
focal <- c("arabiensis", "funestus", "gambiae")
hlc <- c("human_landing_catch_ind", "human_landing_catch_out", "human_landing_catch_unk")
fig_dir <- file.path(out_dir, "figures", "catch_hlc")
tab_dir <- file.path(out_dir, "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(terra)
  library(tidyterra)
})
source("R/add_expert_offset.R")
source("R/mask_landcover_and_expert_offset.R")
options(width = 220)

wcsv <- function(x, name){
  f <- file.path(tab_dir, paste0("catch_", name, ".csv"))
  stopifnot(!file.exists(f))
  readr::write_csv(x, f)
}
wpng <- function(p, name, w, h){
  f <- file.path(fig_dir, paste0(name, ".png"))
  stopifnot(!file.exists(f))
  ggsave(
    filename = f,
    plot = p,
    width = w,
    height = h,
    dpi = 150,
    bg = "white"
  )
}
mrast <- function(id, what){
  rast(file.path(out_dir, "maps", paste0(id, "_", what, ".tif")))
}
inp_dir <- "outputs/model_comparison/20261126/inputs"
expert_r <- rast(file.path(inp_dir, "expert_offset_maps_10.tif"))
bare_r <- rast(file.path(inp_dir, "landcover_bare_10.tif"))
range_r <- lapply(
  setNames(fit_ids, fit_ids),
  function(id) rast(file.path(full_dir, "fits", "maps", paste0(id, "_range.tif")))
)
catch <- lapply(setNames(fit_ids, fit_ids), mrast, what = "catch_hlc")
lam_off <- lapply(setNames(fit_ids, fit_ids), mrast, what = "lambda_offset_hlc")
spp <- names(catch$M0)
stopifnot(identical(names(catch$M4), spp), identical(names(range_r$M0), spp))
gam <- bind_rows(lapply(hurdle_ids, function(id){
  readRDS(file.path(full_dir, "fits", paste0(id, "_score.rds")))$params |>
    filter(parameter == "gamma_nb") |>
    transmute(fit = id, species = label, gamma = mean)
}))

############ 1. maps compared: inside either fit's range, as 02_compare.R
summ <- list()
for (id in hurdle_ids) {
  inside <- (range_r$M0 == 1) | (range_r[[id]] == 1)
  lr <- mask(log10(catch[[id]] / catch$M0), inside, maskvalues = c(0, NA))
  ll <- mask(log10(lam_off[[id]] / lam_off$M0), inside, maskvalues = c(0, NA))
  q <- function(r, p) global(r, function(x) quantile(x, p, na.rm = TRUE))[, 1]
  rho <- sapply(spp, function(s){
    v <- cbind(
      values(mask(catch[[id]][[s]], inside[[s]], maskvalues = c(0, NA)))[, 1],
      values(catch$M0[[s]])[, 1]
    )
    v <- v[complete.cases(v), , drop = FALSE]
    cor(v[, 1], v[, 2], method = "spearman")
  })
  summ[[id]] <- tibble(
    fit = id,
    species = spp,
    catch_ratio_median = 10^q(lr, 0.5),
    catch_ratio_q05 = 10^q(lr, 0.05),
    catch_ratio_q95 = 10^q(lr, 0.95),
    lambda_ratio_median = 10^q(ll, 0.5),
    spearman_catch_vs_M0 = unname(rho)
  )
  lim <- max(1, ceiling(max(abs(global(lr, range, na.rm = TRUE)), na.rm = TRUE)))
  p <- ggplot() +
    geom_spatraster(data = lr) +
    facet_wrap(~lyr, ncol = 6) +
    scale_fill_distiller(
      palette = "RdBu",
      direction = 1,
      limits = c(-lim, lim),
      oob = scales::squish,
      na.value = "grey90",
      name = "log10 ratio"
    ) +
    labs(
      title = paste0(id, " / production: expected catch per indoor HLC (average source, average offset)"),
      subtitle = "inside either fit's range; blue = more catch than the production fit"
    ) +
    theme_void()
  wpng(p, paste0("catch_ratio_", id), w = 14, h = 10)
}
summ <- bind_rows(summ) |>
  left_join(gam, by = c("fit", "species"))
wcsv(summ, "ratio_vs_production")
cat("\n== catch per HLC against the production fit, inside either fit's range\n")
print(as.data.frame(summ), digits = 3)

############ 2. how much the mean positive catch varies over space (hurdle)
pos <- bind_rows(lapply(hurdle_ids, function(id){
  bind_rows(lapply(spp, function(s){
    g <- gam$gamma[gam$fit == id & gam$species == s]
    inside <- range_r[[id]][[s]] == 1
    l <- values(mask(lam_off[[id]][[s]], inside, maskvalues = c(0, NA)))[, 1]
    l <- l[!is.na(l)]
    m <- l / -expm1(-(l / g) * log1p(g))
    tibble(
      fit = id,
      species = s,
      gamma = g,
      logseries_mean = g / log1p(g),
      lambda_q05 = quantile(l, 0.05),
      lambda_q50 = quantile(l, 0.5),
      lambda_q95 = quantile(l, 0.95),
      pos_mean_q05 = quantile(m, 0.05),
      pos_mean_q50 = quantile(m, 0.5),
      pos_mean_q95 = quantile(m, 0.95),
      p_pos_q05 = quantile(-expm1(-l), 0.05),
      p_pos_q95 = quantile(-expm1(-l), 0.95)
    )
  }))
}))
wcsv(pos, "hurdle_positive_mean_over_range")
cat("\n== hurdle fits, inside each fit's range: lambda' (median over draws), the mean positive catch at it\n")
print(as.data.frame(pos), digits = 3)

############ 3. E[y] against the counts recorded by HLC
recs <- bind_rows(lapply(fit_ids, function(id){
  ca <- readRDS(file.path(out_dir, "cache", paste0(id, "_records.rds")))$records |>
    filter(set == "count_zeta0") |>
    select(key, species, sampling_method, n, study_months, p_pos0 = p_zero, mean_y0 = mean_y)
  sc <- readRDS(file.path(full_dir, "fits", paste0(id, "_score.rds")))$rows |>
    filter(data_type == "count") |>
    select(key, p_pos_own = p_pos, mean_own = pred_mean)
  ca |>
    left_join(sc, by = "key") |>
    mutate(
      fit = id,
      p_pos0 = 1 - p_pos0
    )
})) |>
  filter(sampling_method %in% hlc)
stopifnot(!anyNA(recs$mean_own))
cmp <- bind_rows(
  recs |>
    mutate(species = "all species"),
  recs
) |>
  group_by(fit, species) |>
  summarise(
    n_records = n(),
    obs_share_pos = mean(n > 0),
    pred_share_pos_zeta0 = mean(p_pos0),
    obs_mean = mean(n),
    pred_mean_zeta0 = mean(mean_y0),
    pred_mean_own = mean(mean_own),
    obs_median = median(n),
    obs_mean_positive = mean(n[n > 0]),
    obs_over_pred_zeta0 = sum(n) / sum(mean_y0),
    .groups = "drop"
  )
wcsv(cmp, "hlc_records_observed_vs_predicted")
cat("\n== reported HLC counts: observed against predicted (zeta = 0, and each source's own zeta)\n")
print(
  as.data.frame(
    cmp |>
      filter(species %in% c("all species", focal) | n_records >= 30)
  ),
  digits = 3
)
cat("study_months of HLC count records: ", paste(round(quantile(recs$study_months[recs$fit == "M0"], c(0, .25, .5, .75, 1), na.rm = TRUE), 2), collapse = " / "), "\n")

# calibration: deciles of predicted E[y] (zeta = 0), all HLC count records
cal <- recs |>
  group_by(fit) |>
  mutate(bin = ntile(mean_y0, 10)) |>
  group_by(fit, bin) |>
  summarise(
    pred = mean(mean_y0),
    obs = mean(n),
    obs_share_pos = mean(n > 0),
    pred_share_pos = mean(p_pos0),
    n_records = n(),
    .groups = "drop"
  )
wcsv(cal, "hlc_calibration_deciles")
p <- cal |>
  mutate(fit = factor(fit, levels = fit_ids)) |>
  ggplot(aes(x = pred, y = obs)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60") +
  geom_point() +
  geom_line() +
  scale_x_log10() +
  scale_y_log10() +
  facet_wrap(~fit) +
  labs(
    x = "predicted mean catch (zeta = 0), decile of records",
    y = "observed mean catch",
    title = "Reported HLC counts: observed against predicted mean catch, by decile of the prediction",
    subtitle = "the grey line is equality"
  ) +
  theme_bw()
wpng(p, "hlc_calibration", w = 12, h = 4.5)

############ 4. maps of catch per indoor HLC, scaled as pred_lambda is
lim <- c(-4, 3)
for (id in fit_ids) {
  r <- log10(
    mask_landcover_and_expert_offset(
      p = catch[[id]],
      expert = expert_r,
      bare = bare_r
    )
  )
  p <- ggplot() +
    geom_spatraster(data = r) +
    facet_wrap(~lyr, ncol = 6) +
    scale_fill_viridis_c(
      limits = lim,
      oob = scales::squish,
      na.value = "grey90",
      name = "log10 catch\nper HLC"
    ) +
    labs(
      title = paste0(id, ": expected catch per indoor HLC (average source, average offset), scaled by the expert offset and 1 - bare"),
      subtitle = "squished at 10^-4 and 10^3"
    ) +
    theme_void()
  wpng(p, paste0("catch_hlc_", id), w = 14, h = 10)
}
foc <- lapply(fit_ids, function(id){
  r <- log10(
    mask_landcover_and_expert_offset(
      p = catch[[id]][[focal]],
      expert = expert_r,
      bare = bare_r
    )
  )
  names(r) <- paste(id, focal, sep = ": ")
  r
})
p <- ggplot() +
  geom_spatraster(data = rast(foc)) +
  facet_wrap(~lyr, ncol = 3, dir = "v") +
  scale_fill_viridis_c(
    limits = lim,
    oob = scales::squish,
    na.value = "grey90",
    name = "log10 catch\nper HLC"
  ) +
  labs(title = "Expected catch per indoor HLC: production, M4, M1b_M4 (columns)") +
  theme_void()
wpng(p, "catch_hlc_focal", w = 12, h = 12)

message("done ", format(Sys.time()))
