# Inferred-zero audit (agent_notes/count_followup.md): which inferred zeros
# can be trusted, judged from the data, and what each fit predicts at them.
#
# An inferred zero is a target species with no record at a location-date
# (source x method x detailed method x location x start date x duration)
# that used genetic identification or stated an absence
# (generate_model_data_records()). drop_contradicted_inferred_zeros() then
# removed those at locations where the species, or a complex containing it,
# was recorded present at any time ("covered"); the rest are the inferred
# zeros the fits saw.
#
# Groups: gambiae complex (arabiensis, coluzzii, gambiae, melas, merus,
# quadriannulatus), funestus group (funestus, leesoni, rivulorum), coustani
# group (coustani, ziemanni); every other target species is its own group.
#
# Classes of inferred zero, by what its location-date recorded present:
#   own group:   a species of the zero's own group;
#   2+ groups:   none of its own group, species of two or more other groups;
#   1 group:     none of its own group, species of one other group only;
#   none:        no species recorded present (only zeros or absences).
# And by its source: whether the source recorded any species of the zero's
# group present at any of its location-dates ("source records the group").
#
# Checks against other sources' data:
#   covered:  as _cx (same coordinates, any time, any source);
#   nearby:   complete lists (location-dates recording species of two or more
#             groups present) of other sources within 50 km, any date: the
#             share that recorded the species present.
# Model-based: P(y > 0) at the inferred zeros the fits saw, from
# 07_followup_eval.R.
#
# Usage, from the project root:
#   Rscript extras/count_options/09_inferred_audit.R <out_dir> [<fit_id> ...]
# Reads the store read-only (full_data_records, model_data_spatial,
# model_data_spatial_cx, complex_members, atlas_country_boundaries), the 10 km
# expert offset and <out_dir>/cache/<fit_id>_records.rds. Writes
# <out_dir>/tables/audit_*.csv, <out_dir>/cache/audit_zeros.rds and
# <out_dir>/figures/audit_*.png; stops rather than overwrite.
args <- commandArgs(trailingOnly = TRUE)
out_dir <- args[1]
fit_ids <- if (length(args) >= 2) args[-1] else c("M0", "M4", "M1b_M4")
near_km <- 50
tab_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
cache_dir <- file.path(out_dir, "cache")
for (d in c(tab_dir, fig_dir, cache_dir)) {
  dir.create(
    d,
    recursive = TRUE,
    showWarnings = FALSE
  )
}
out_cache <- file.path(cache_dir, "audit_zeros.rds")
stopifnot(!file.exists(out_cache))

suppressPackageStartupMessages({
  library(targets)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(terra)
})
options(width = 220)

wcsv <- function(x, name){
  f <- file.path(tab_dir, paste0("audit_", name, ".csv"))
  stopifnot(!file.exists(f))
  readr::write_csv(x, f)
}
wpng <- function(p, name, w, h){
  f <- file.path(fig_dir, paste0("audit_", name, ".png"))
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
show <- function(x, digits = 3){
  print(as.data.frame(x), digits = digits)
}
hav_km <- function(lat1, lon1, lat2, lon2){
  p <- pi / 180
  a <- sin(outer(lat1, lat2, "-") * p / 2)^2 +
    outer(cos(lat1 * p), cos(lat2 * p)) * sin(outer(lon1, lon2, "-") * p / 2)^2
  2 * 6371 * asin(pmin(sqrt(a), 1))
}

mds <- tar_read(model_data_spatial, store = "_targets")
cx <- tar_read(model_data_spatial_cx, store = "_targets")
fdr <- tar_read(full_data_records, store = "_targets")
cm <- tar_read(complex_members, store = "_targets")
countries <- tar_read(atlas_country_boundaries, store = "_targets")

############ groups
spp <- sort(unique(mds$species[!is.na(mds$species)]))
group_of <- setNames(spp, spp)
group_of[cm$species[cm$label == "gambiae_complex"]] <- "gambiae complex"
group_of[cm$species[cm$label == "funestus_complex"]] <- "funestus group"
group_of[cm$species[cm$label == "coustani_complex"]] <- "coustani group"

############ location-dates, sources, locations
recs <- mds |>
  mutate(mds_row = row_number()) |>
  filter(data_type != "bg") |>
  mutate(
    ld = paste(source_id, start_date, sampling_method, sampling_method_detailed, latitude, longitude, study_months, sep = "|"),
    loc = paste(latitude, longitude, sep = "|"),
    present = n > 0,
    group = unname(group_of[species])
  )
ld_present <- recs |>
  filter(!inferred, present) |>
  distinct(ld, species, group)
ld_summ <- recs |>
  filter(!inferred) |>
  group_by(ld) |>
  summarise(
    k_present = n_distinct(species[present]),
    n_groups_present = n_distinct(group[present]),
    .groups = "drop"
  )
source_groups <- recs |>
  filter(!inferred, present) |>
  distinct(source_id, group) |>
  mutate(source_records_group = TRUE)
source_summ <- recs |>
  group_by(source_id) |>
  summarise(
    source_n_ld = n_distinct(ld),
    source_n_groups = n_distinct(group[!inferred & present]),
    .groups = "drop"
  )
loc_summ <- recs |>
  group_by(loc) |>
  summarise(
    n_ld_loc = n_distinct(ld),
    n_source_loc = n_distinct(source_id),
    .groups = "drop"
  )

############ covered, as drop_contradicted_inferred_zeros()
present_records <- fdr |>
  mutate(
    present = case_when(
      occurrence_n > 0 ~ TRUE,
      occurrence_n == 0 ~ FALSE,
      binary_presence == "yes" ~ TRUE,
      binary_absence == "yes" ~ FALSE,
      .default = TRUE
    )
  ) |>
  filter(present) |>
  distinct(
    label = species,
    latitude,
    longitude
  )
covered <- bind_rows(
  present_records |>
    transmute(
      species = label,
      latitude,
      longitude
    ),
  present_records |>
    inner_join(
      cm,
      by = "label",
      relationship = "many-to-many"
    ) |>
    select(
      species,
      latitude,
      longitude
    )
) |>
  distinct() |>
  mutate(covered = TRUE)

############ every zero: inferred, or recorded (zero count or stated absence)
zeros <- recs |>
  filter(data_type %in% c("count", "pa"), !present) |>
  left_join(
    covered,
    by = c("species", "latitude", "longitude")
  ) |>
  mutate(covered = covered %in% TRUE) |>
  left_join(ld_summ, by = "ld") |>
  left_join(loc_summ, by = "loc") |>
  left_join(source_summ, by = "source_id") |>
  left_join(source_groups, by = c("source_id", "group")) |>
  left_join(
    ld_present |>
      distinct(ld, group) |>
      mutate(own_group_present = TRUE),
    by = c("ld", "group")
  ) |>
  mutate(
    k_present = coalesce(k_present, 0L),
    n_groups_present = coalesce(n_groups_present, 0L),
    own_group_present = own_group_present %in% TRUE,
    source_records_group = source_records_group %in% TRUE,
    n_other_groups = n_groups_present - own_group_present,
    zero_class = case_when(
      !inferred ~ "recorded zero",
      own_group_present ~ "inferred: own group",
      n_other_groups >= 2 ~ "inferred: 2+ groups",
      n_other_groups == 1 ~ "inferred: 1 group",
      TRUE ~ "inferred: none present"
    ),
    zero_class = factor(
      zero_class,
      levels = c("recorded zero", "inferred: own group", "inferred: 2+ groups", "inferred: 1 group", "inferred: none present")
    )
  )

# _cx check: the covered inferred zeros are exactly the rows _cx dropped
kept <- mds |>
  mutate(mds_row = row_number()) |>
  filter(!mds_row %in% zeros$mds_row[zeros$inferred & zeros$covered])
stopifnot(
  isTRUE(all.equal(
    as.data.frame(kept |> select(-mds_row)),
    as.data.frame(cx)
  ))
)
# the fits' row_id is the row number in model_data_spatial_cx
zeros <- zeros |>
  left_join(
    kept |>
      transmute(mds_row, row_id = row_number()),
    by = "mds_row"
  ) |>
  mutate(fitted = !inferred | !covered)
message(
  "inferred zeros ", sum(zeros$inferred), ", covered (dropped by _cx) ",
  sum(zeros$inferred & zeros$covered), "; recorded zeros ", sum(!zeros$inferred)
)

############ expert range (9 species have a map) and country
expert <- rast("outputs/model_comparison/20261126/inputs/expert_offset_maps_10.tif")
stopifnot(terra::is.lonlat(expert))
xy <- zeros |>
  distinct(longitude, latitude)
ev <- terra::extract(
  expert,
  as.matrix(xy[, c("longitude", "latitude")])
)
ev <- ev[, names(expert), drop = FALSE]
ex <- bind_cols(xy, as_tibble(ev)) |>
  pivot_longer(
    -c(longitude, latitude),
    names_to = "species",
    values_to = "expert_offset"
  )
cty <- terra::extract(
  countries,
  vect(
    as.matrix(xy[, c("longitude", "latitude")]),
    crs = "EPSG:4326"
  )
)
xy$country <- coalesce(cty$COUNTRY[match(seq_len(nrow(xy)), cty$id.y)], "outside the 50 atlas countries")
zeros <- zeros |>
  left_join(ex, by = c("longitude", "latitude", "species")) |>
  left_join(xy, by = c("longitude", "latitude")) |>
  mutate(
    range_class = case_when(
      !species %in% names(expert) ~ "no map",
      is.na(expert_offset) ~ "off the grid",
      expert_offset >= 0.999 ~ "inside",
      expert_offset >= 0.8 ~ "within 200 km",
      TRUE ~ "beyond 200 km"
    )
  )

############ nearby complete lists of other sources
ref <- ld_summ |>
  filter(n_groups_present >= 2) |>
  inner_join(
    recs |>
      distinct(ld, source_id, latitude, longitude),
    by = "ld"
  )
zl <- zeros |>
  distinct(latitude, longitude) |>
  mutate(zl = row_number())
dm <- hav_km(zl$latitude, zl$longitude, ref$latitude, ref$longitude)
idx <- which(dm <= near_km, arr.ind = TRUE)
pairs <- tibble(
  zl = idx[, 1],
  ref_ld = ref$ld[idx[, 2]],
  ref_source = ref$source_id[idx[, 2]]
)
rm(dm, idx)
near <- zeros |>
  left_join(zl, by = c("latitude", "longitude")) |>
  distinct(zl, source_id, species) |>
  inner_join(pairs, by = "zl", relationship = "many-to-many") |>
  filter(ref_source != source_id) |>
  left_join(
    ld_present |>
      transmute(ref_ld = ld, species, s_present = TRUE),
    by = c("ref_ld", "species")
  ) |>
  group_by(zl, source_id, species) |>
  summarise(
    n_ref = n_distinct(ref_ld),
    n_ref_present = n_distinct(ref_ld[s_present %in% TRUE]),
    .groups = "drop"
  )
zeros <- zeros |>
  left_join(zl, by = c("latitude", "longitude")) |>
  left_join(near, by = c("zl", "source_id", "species")) |>
  mutate(
    n_ref = coalesce(n_ref, 0L),
    n_ref_present = coalesce(n_ref_present, 0L),
    near_share = if_else(n_ref > 0, n_ref_present / n_ref, NA_real_)
  )

############ 1. composition of the inferred zeros the fits saw
fz <- zeros |>
  filter(inferred, !covered)
comp <- fz |>
  count(species, zero_class) |>
  group_by(species) |>
  mutate(share = n / sum(n)) |>
  ungroup()
wcsv(comp, "fitted_inferred_by_species_class")
cat("\n== fitted inferred zeros by species and class\n")
print(
  comp |>
    mutate(v = sprintf("%d (%.0f%%)", n, 100 * share)) |>
    select(species, zero_class, v) |>
    pivot_wider(names_from = zero_class, values_from = v, values_fill = "0") |>
    as.data.frame()
)
comp_src <- fz |>
  group_by(species) |>
  summarise(
    n = n(),
    share_source_never_records_group = mean(!source_records_group),
    share_1group_and_source_never = mean(zero_class == "inferred: 1 group" & !source_records_group),
    .groups = "drop"
  )
wcsv(comp_src, "fitted_inferred_by_species_source_records_group")
cat("\n== fitted inferred zeros whose source never recorded the zero's group\n")
show(comp_src)

############ 2. nearby complete lists of other sources (zeros with 3+ of them)
near_tab <- function(x, ...){
  x |>
    filter(n_ref >= 3) |>
    group_by(...) |>
    summarise(
      n_zeros = n(),
      near_share_mean = mean(near_share),
      share_near_ge_0.5 = mean(near_share >= 0.5),
      .groups = "drop"
    )
}
nt <- bind_rows(
  near_tab(zeros |> filter(fitted), zero_class) |>
    mutate(subset = "all fitted zeros"),
  near_tab(zeros |> filter(fitted, range_class == "inside"), zero_class) |>
    mutate(subset = "inside the expert range"),
  near_tab(zeros |> filter(fitted, inferred), source_records_group) |>
    mutate(subset = "fitted inferred zeros, by source records the group")
)
wcsv(nt, "nearby_complete_lists_by_class")
cat("\n== share of other sources' complete lists within", near_km, "km recording the species present\n")
show(nt)
nt_sp <- near_tab(
  zeros |> filter(fitted),
  species,
  zero_class
)
wcsv(nt_sp, "nearby_complete_lists_by_species_class")
nt_sp_src <- near_tab(
  zeros |> filter(fitted, inferred),
  species,
  source_records_group
)
wcsv(nt_sp_src, "nearby_complete_lists_by_species_source_records_group")
print(
  nt_sp_src |>
    mutate(v = sprintf("%.2f (%d)", near_share_mean, n_zeros)) |>
    select(species, source_records_group, v) |>
    pivot_wider(names_from = source_records_group, values_from = v, names_prefix = "source records group: ") |>
    as.data.frame()
)

############ 3. covered (how _cx acted), for reference
cov_tab <- zeros |>
  group_by(zero_class) |>
  summarise(
    n_zeros = n(),
    covered_rate = mean(covered),
    .groups = "drop"
  )
wcsv(cov_tab, "covered_by_class")
cat("\n== covered (same coordinates, any time): the _cx rule\n")
show(cov_tab)

############ 3b. sources that never record a group where other sources find it
# For each source and species with fitted inferred zeros, the presences the
# source would be expected to record if its location-dates were like the
# complete lists of other sources nearby: the sum of near_share over its
# zeros with 3+ such lists (an upper-leaning guide: complete lists, as
# defined, hold more species than an average location-date).
src_sp <- fz |>
  filter(n_ref >= 3) |>
  group_by(source_id, species, source_records_group) |>
  summarise(
    n_zeros = n(),
    expected_presences = sum(near_share),
    .groups = "drop"
  )
wcsv(src_sp, "source_species_expected_presences")
src_flag <- fz |>
  left_join(
    src_sp |>
      select(source_id, species, expected_presences),
    by = c("source_id", "species")
  ) |>
  mutate(
    expected_presences = coalesce(expected_presences, 0),
    flag = case_when(
      source_records_group ~ "source records the group",
      expected_presences >= 10 ~ "never records it; 10+ expected",
      expected_presences >= 3 ~ "never records it; 3-10 expected",
      TRUE ~ "never records it; under 3 expected"
    )
  ) |>
  count(species, flag) |>
  group_by(species) |>
  mutate(share = n / sum(n)) |>
  ungroup()
wcsv(src_flag, "fitted_inferred_by_species_source_flag")
cat("\n== fitted inferred zeros by whether their source records the group, and the presences expected from nearby complete lists\n")
print(
  src_flag |>
    mutate(v = sprintf("%d (%.0f%%)", n, 100 * share)) |>
    select(species, flag, v) |>
    pivot_wider(names_from = flag, values_from = v, values_fill = "0") |>
    as.data.frame()
)

############ 4. what the fits predict at the fitted inferred zeros
pp <- bind_rows(lapply(fit_ids, function(id){
  f <- file.path(cache_dir, paste0(id, "_records.rds"))
  if (!file.exists(f)) {
    message("no cache for ", id)
    return(NULL)
  }
  readRDS(f)$records |>
    filter(set == "inferred") |>
    transmute(
      fit = id,
      data_type,
      row_id,
      species,
      p_pos = 1 - p_zero
    )
}))
rule_tab <- NULL
if (nrow(pp) > 0) {
  fi <- fz |>
    select(data_type, row_id, species, zero_class, source_records_group, range_class, country, source_id, n_ref, near_share) |>
    inner_join(pp, by = c("data_type", "row_id", "species"))
  stopifnot(nrow(fi) == nrow(fz) * n_distinct(pp$fit))
  pp_class <- fi |>
    group_by(fit, zero_class) |>
    summarise(
      n = n(),
      p_pos_mean = mean(p_pos),
      share_above_0.5 = mean(p_pos > 0.5),
      .groups = "drop"
    )
  wcsv(pp_class, "fitted_inferred_ppos_by_class")
  cat("\n== mean P(y > 0) at the fitted inferred zeros, by class\n")
  show(pp_class)
  # beside the share of nearby complete lists recording the species
  pp_near <- fi |>
    filter(n_ref >= 3) |>
    group_by(species, source_records_group, fit) |>
    summarise(
      n = n(),
      near_share_mean = mean(near_share),
      p_pos_mean = mean(p_pos),
      .groups = "drop"
    ) |>
    pivot_wider(names_from = fit, values_from = p_pos_mean, names_prefix = "p_pos_")
  wcsv(pp_near, "fitted_inferred_ppos_vs_nearby_by_species")
  cat("\n== zeros with 3+ nearby complete lists: their share recording the species, and the fits' P(y > 0)\n")
  show(pp_near)
  pp_src <- fi |>
    group_by(fit, source_records_group) |>
    summarise(
      n = n(),
      p_pos_mean = mean(p_pos),
      .groups = "drop"
    )
  wcsv(pp_src, "fitted_inferred_ppos_by_source_records_group")
  show(pp_src)
  wcsv(
    fi |>
      group_by(fit, species, zero_class) |>
      summarise(
        n = n(),
        p_pos_mean = mean(p_pos),
        .groups = "drop"
      ),
    "fitted_inferred_ppos_by_species_class"
  )
  wcsv(
    fi |>
      group_by(fit, range_class) |>
      summarise(
        n = n(),
        p_pos_mean = mean(p_pos),
        .groups = "drop"
      ),
    "fitted_inferred_ppos_by_range"
  )

  # by source and by country
  by_source <- fi |>
    group_by(source_id, fit) |>
    summarise(
      n = n(),
      share_1group = mean(zero_class == "inferred: 1 group"),
      share_source_never_records_group = mean(!source_records_group),
      p_pos_mean = mean(p_pos),
      .groups = "drop"
    ) |>
    pivot_wider(names_from = fit, values_from = p_pos_mean, names_prefix = "p_pos_") |>
    left_join(source_summ, by = "source_id") |>
    arrange(desc(n))
  wcsv(by_source, "fitted_inferred_by_source")
  cat("\n== the 15 sources with most fitted inferred zeros\n")
  show(head(by_source, 15))
  by_country <- fi |>
    group_by(country, fit) |>
    summarise(
      n = n(),
      share_1group = mean(zero_class == "inferred: 1 group"),
      share_source_never_records_group = mean(!source_records_group),
      p_pos_mean = mean(p_pos),
      .groups = "drop"
    ) |>
    pivot_wider(names_from = fit, values_from = p_pos_mean, names_prefix = "p_pos_") |>
    arrange(desc(n))
  wcsv(by_country, "fitted_inferred_by_country")
  cat("\n== countries\n")
  show(head(by_country, 25))

  ############ 5. candidate rules
  rules <- list(
    `R1: drop 1-group zeros whose source never records the group` =
      function(x) x$zero_class == "inferred: 1 group" & !x$source_records_group,
    `R2: drop zeros whose source never records the group` =
      function(x) !x$source_records_group,
    `R3: drop 1-group zeros` =
      function(x) x$zero_class == "inferred: 1 group"
  )
  rule_tab <- bind_rows(lapply(names(rules), function(nm){
    drop <- rules[[nm]](fz)
    fz |>
      mutate(drop = drop) |>
      group_by(species) |>
      summarise(
        n_inferred = n(),
        n_dropped = sum(drop),
        share_dropped = mean(drop),
        near_share_dropped = mean(near_share[drop & n_ref >= 3]),
        near_share_kept = mean(near_share[!drop & n_ref >= 3]),
        .groups = "drop"
      ) |>
      mutate(rule = nm, .before = 1)
  }))
  rule_pp <- bind_rows(lapply(names(rules), function(nm){
    fi |>
      mutate(drop = rules[[nm]](fi)) |>
      group_by(fit, drop) |>
      summarise(
        n = n(),
        p_pos_mean = mean(p_pos),
        .groups = "drop"
      ) |>
      mutate(rule = nm, .before = 1)
  }))
  wcsv(rule_tab, "rules_by_species")
  wcsv(rule_pp, "rules_ppos")
  cat("\n== candidate rules\n")
  show(rule_tab |> select(rule, species, n_inferred, n_dropped, share_dropped, near_share_dropped, near_share_kept))
  show(rule_pp)

  p2 <- fi |>
    group_by(fit, species, zero_class) |>
    summarise(
      p_pos_mean = mean(p_pos),
      .groups = "drop"
    ) |>
    ggplot(aes(x = zero_class, y = p_pos_mean, colour = fit, group = fit)) +
    geom_point(position = position_dodge(width = 0.5)) +
    facet_wrap(~species, ncol = 6) +
    labs(
      x = NULL,
      y = "mean P(y > 0) at the inferred zeros the fits saw",
      colour = NULL,
      title = "What each fit predicts at the inferred zeros, by what the location-date recorded present"
    ) +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  wpng(p2, "fitted_inferred_ppos_by_species_class", w = 16, h = 9)
}

############ figures
p1 <- nt_sp |>
  filter(n_zeros >= 20) |>
  ggplot(aes(x = zero_class, y = near_share_mean)) +
  geom_col(aes(fill = zero_class == "recorded zero")) +
  geom_text(aes(label = n_zeros), vjust = -0.3, size = 2.5) +
  facet_wrap(~species, ncol = 6) +
  scale_fill_manual(values = c(`TRUE` = "grey40", `FALSE` = "steelblue"), guide = "none") +
  scale_y_continuous(limits = c(0, 1.05)) +
  labs(
    x = NULL,
    y = paste0("share of other sources' complete lists within ", near_km, " km recording the species"),
    title = "Fitted zeros with 3+ complete lists of other sources nearby: recorded zeros (grey) and inferred zeros by class",
    subtitle = "complete list: a location-date recording species of two or more groups present; numbers: zeros (classes with 20+ shown)"
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
wpng(p1, "nearby_complete_lists_by_species_class", w = 16, h = 9)

ol <- as.polygons(
  rast("outputs/model_comparison/20261126/inputs/covariate_rast_10.tif")[[1]] * 0,
  dissolve = TRUE
)
p3 <- fz |>
  mutate(
    class = case_when(
      zero_class == "inferred: 1 group" & !source_records_group ~ "1 group, source never records the group",
      zero_class == "inferred: 1 group" ~ "1 group, source records the group elsewhere",
      TRUE ~ as.character(zero_class)
    )
  ) |>
  distinct(species, longitude, latitude, class) |>
  ggplot() +
  tidyterra::geom_spatvector(data = ol, fill = "grey95", colour = "grey60", linewidth = 0.2) +
  geom_point(aes(x = longitude, y = latitude, colour = class), size = 0.5) +
  facet_wrap(~species, ncol = 6) +
  scale_colour_manual(
    values = c(
      `inferred: own group` = "#1b9e77",
      `inferred: 2+ groups` = "#7570b3",
      `1 group, source records the group elsewhere` = "#e6ab02",
      `1 group, source never records the group` = "#d95f02",
      `inferred: none present` = "grey30"
    )
  ) +
  guides(colour = guide_legend(override.aes = list(size = 3))) +
  coord_sf(expand = FALSE) +
  labs(x = NULL, y = NULL, colour = NULL, title = "Inferred zeros the fits saw, by what the location-date and its source recorded") +
  theme_bw() +
  theme(legend.position = "bottom", axis.text = element_blank(), axis.ticks = element_blank())
wpng(p3, "fitted_inferred_class_map", w = 16, h = 11)

saveRDS(zeros, out_cache)
message("done ", format(Sys.time()))
