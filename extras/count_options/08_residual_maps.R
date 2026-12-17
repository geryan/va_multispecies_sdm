# Spatial residual maps for the full-length fits of the count-model comparison
# (agent_notes/count_followup.md): the production fit (M0, from its stored
# draws), M4 and M1b_M4. Drawn as the pipeline's validation_and_checking()
# draws them (points per species; green = over-prediction, purple =
# under-prediction), but every fit's residuals here are computed the same way:
# randomised PIT residuals on the normal scale, from the posterior predictive
# distribution, with uniforms tied to each record so all fits share them. (The
# pipeline's own maps, outputs/figures/validation/20261014/redids_*_spatial.png,
# use DHARMa's 100 simulations instead, so they differ in detail.)
#
# Sets of records:
#   count:        reported counts, each source's own zeta (as fitted)
#   count_zeta0:  reported counts with every zeta at 0 (what the map predicts)
#   pa:           reported presence-absence records
#   inferred:     inferred zeros (counts and presence-absence)
#   po:           presence-only points, in the summary only (background points
#                 left out: zeros of a Poisson with an area weight)
#
# Usage, from the project root:
#   Rscript extras/count_options/08_residual_maps.R <out_dir> <score_dir>
# Reads <score_dir>/<fit>_score.rds, <out_dir>/cache/<fit>_records.rds and the
# store read-only (atlas_country_boundaries). Writes
# <out_dir>/figures/residual_maps/*.png, <out_dir>/tables/resid_*.csv and
# <out_dir>/cache/residuals.rds; stops rather than overwrite.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
score_dir <- args[2]
fit_ids <- c("M0", "M4", "M1b_M4")
fit_labels <- c(M0 = "production (M0)", M4 = "M4", M1b_M4 = "M1b_M4")
focal <- c("arabiensis", "funestus", "gambiae")
fig_dir <- file.path(out_dir, "figures", "residual_maps")
tab_dir <- file.path(out_dir, "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
out_cache <- file.path(out_dir, "cache", "residuals.rds")
stopifnot(!file.exists(out_cache))

suppressPackageStartupMessages({
  library(targets)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(terra)
  library(tidyterra)
})
options(width = 220)

wcsv <- function(x, name){
  f <- file.path(tab_dir, paste0("resid_", name, ".csv"))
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
to_resid <- function(pit){
  qnorm(
    pmin(
      pmax(pit, 1e-12),
      1 - 1e-12
    )
  )
}

############ records and coordinates
md <- readRDS("outputs/model_comparison/20261126/inputs/inputs.rds")$model_data_spatial_cx |>
  mutate(row_id = row_number()) |>
  select(row_id, species_md = species, latitude, longitude, n_md = n)
set.seed(1)
u_all <- runif(max(md$row_id, 1e6))

res <- bind_rows(lapply(fit_ids, function(id){
  sc <- readRDS(file.path(score_dir, paste0(id, "_score.rds")))$rows
  ca <- readRDS(file.path(out_dir, "cache", paste0(id, "_records.rds")))$records
  bind_rows(
    sc |>
      filter(data_type == "count") |>
      transmute(set = "count", data_type, row_id, species, n, pit),
    sc |>
      filter(data_type == "pa") |>
      transmute(
        set = "pa",
        data_type,
        row_id,
        species,
        n,
        pit = if_else(
          n == 0,
          u_all[row_id] * (1 - p_mean),
          (1 - p_mean) + u_all[row_id] * p_mean
        )
      ),
    ca |>
      filter(set %in% c("inferred", "count_zeta0")) |>
      select(set, data_type, row_id, species, n, pit),
    ca |>
      filter(set == "pobg", data_type == "po") |>
      transmute(set = "po", data_type, row_id, species, n, pit)
  ) |>
    mutate(fit = id)
})) |>
  mutate(resid = to_resid(pit)) |>
  left_join(md, by = "row_id")
stopifnot(
  all(res$species == res$species_md),
  all(res$n == res$n_md),
  !anyNA(res$resid)
)
res <- res |>
  select(-species_md, -n_md) |>
  mutate(
    fit = factor(fit_labels[fit], levels = fit_labels),
    set = factor(set, levels = c("count", "count_zeta0", "pa", "inferred", "po"))
  )
# the same records in every fit
stopifnot(
  res |>
    count(set, fit) |>
    group_by(set) |>
    summarise(same = n_distinct(n) == 1) |>
    pull(same) |>
    all()
)
print(res |> count(set, fit) |> pivot_wider(names_from = fit, values_from = n))

############ summaries
summ <- res |>
  group_by(set, fit, species) |>
  summarise(
    n = n(),
    resid_mean = mean(resid),
    share_above_2 = mean(resid > 2),
    share_below_minus2 = mean(resid < -2),
    .groups = "drop"
  )
summ_all <- res |>
  group_by(set, fit) |>
  summarise(
    n = n(),
    resid_mean = mean(resid),
    share_above_2 = mean(resid > 2),
    share_below_minus2 = mean(resid < -2),
    .groups = "drop"
  )
wcsv(summ, "summary_by_species")
wcsv(summ_all, "summary")
cat("\n== residual summary (normal scale; 'above 2' = strongly under-predicted)\n")
print(as.data.frame(summ_all), digits = 3)

# Moran's I with each record's 8 nearest records of the same species and set
# (row-standardised; records at the same coordinates count as neighbours)
hav_km <- function(lat1, lon1, lat2, lon2){
  p <- pi / 180
  a <- sin(outer(lat1, lat2, "-") * p / 2)^2 +
    outer(cos(lat1 * p), cos(lat2 * p)) * sin(outer(lon1, lon2, "-") * p / 2)^2
  2 * 6371 * asin(pmin(sqrt(a), 1))
}
knn_index <- function(lat, lon, k = 8){
  d <- hav_km(lat, lon, lat, lon)
  diag(d) <- Inf
  t(apply(d, 1, function(x) order(x)[seq_len(k)]))
}
moran_knn <- function(r, nb){
  z <- r - mean(r)
  sum(z * rowMeans(matrix(z[nb], nrow = nrow(nb)))) / sum(z^2)
}
mor <- res |>
  filter(set != "po") |>
  group_by(set, species) |>
  group_modify(function(x, key){
    recs <- x |>
      filter(fit == fit_labels[1]) |>
      arrange(row_id)
    if (nrow(recs) < 30 || nrow(recs) > 8000) {
      return(tibble())
    }
    nb <- knn_index(recs$latitude, recs$longitude)
    x |>
      group_by(fit) |>
      arrange(row_id, .by_group = TRUE) |>
      summarise(
        n = n(),
        moran_i = moran_knn(resid, nb),
        .groups = "drop"
      )
  }) |>
  ungroup()
wcsv(mor, "moran_knn8_by_species")
cat("\n== Moran's I (8 nearest records), median over species with 30-8000 records\n")
print(
  mor |>
    group_by(set, fit) |>
    summarise(
      n_species = n(),
      moran_median = median(moran_i),
      moran_min = min(moran_i),
      moran_max = max(moran_i),
      .groups = "drop"
    ) |>
    as.data.frame(),
  digits = 3
)
print(
  mor |>
    filter(species %in% focal) |>
    select(set, species, fit, moran_i) |>
    pivot_wider(names_from = fit, values_from = moran_i) |>
    as.data.frame(),
  digits = 3
)

############ maps
ol <- as.polygons(
  rast("outputs/model_comparison/20261126/inputs/covariate_rast_10.tif")[[1]] * 0,
  dissolve = TRUE
)
borders <- tar_read(atlas_country_boundaries, store = "_targets")
set_titles <- c(
  count = "reported counts, each source's own zeta",
  count_zeta0 = "reported counts, every zeta at 0 (as mapped)",
  pa = "reported presence-absence records",
  inferred = "inferred zeros (counts and presence-absence)",
  po = "presence-only points"
)
base_map <- function(){
  list(
    geom_spatvector(data = ol, fill = "white", colour = "grey55", linewidth = 0.2),
    geom_spatvector(data = borders, fill = NA, colour = "grey80", linewidth = 0.1),
    scale_colour_gradient2(
      low = "forestgreen",
      mid = "grey85",
      high = "purple",
      midpoint = 0,
      limits = c(-3, 3),
      oob = scales::squish,
      name = "residual\n(normal scale,\nsquished at 3)"
    ),
    coord_sf(expand = FALSE),
    theme_bw(),
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank()
    ),
    labs(x = NULL, y = NULL)
  )
}
# presence-only points are left out of the maps: every one comes out strongly
# under-predicted in every fit (see the summary), because the per-point
# Poisson mean of a thinned point process is tiny
for (s in c("count", "count_zeta0", "pa", "inferred")) {
  for (f in if (s == "count_zeta0") character(0) else levels(res$fit)) {
    d <- res |>
      filter(set == s, fit == f) |>
      arrange(abs(resid))
    p <- ggplot() +
      base_map() +
      geom_point(
        data = d,
        aes(x = longitude, y = latitude, colour = resid),
        size = if (s == "inferred") 0.4 else 0.8
      ) +
      facet_wrap(~species, ncol = 6) +
      ggtitle(
        paste0(f, ": ", set_titles[s]),
        "green = over-prediction, purple = under-prediction; randomised PIT residuals"
      )
    wpng(p, paste0("resid_", s, "_", names(fit_labels)[fit_labels == f]), w = 16, h = 10)
  }
  d <- res |>
    filter(set == s, species %in% focal) |>
    arrange(abs(resid))
  if (nrow(d) > 0) {
    p <- ggplot() +
      base_map() +
      geom_point(
        data = d,
        aes(x = longitude, y = latitude, colour = resid),
        size = if (s == "inferred") 0.5 else 1
      ) +
      facet_grid(species ~ fit) +
      ggtitle(
        paste0("Focal species: ", set_titles[s]),
        "green = over-prediction, purple = under-prediction; randomised PIT residuals"
      )
    wpng(p, paste0("resid_", s, "_focal"), w = 13, h = 10.5)
  }
}

saveRDS(res, out_cache)
message("done ", format(Sys.time()))
