# Outputs, figures and atlases

Read when working on plots, the atlases, output paths, side targets, disk
space or the country extracts.

## Paths

- fit image `outputs/images/model_fit.RData`
- raw prediction rasters `outputs/rasters/multispecies_pp{,_p,_p_cv}.tif`
- the rasters the maps are drawn from (`map_rasters`, since 2026-12-08):
  `outputs/rasters/africa/vector_atlas_{abundance,distribution,cv}.tif`,
  expert-masked and zero north of the Sahara (`maps.md`); the country rasters
  are crops of them
- abundance cubes `outputs/rasters/abundance_cubes_masked/`
- plots `outputs/figures/distribution_plots/distn_<run_tag>/`, including
  `vector_atlas_species_atlas.pdf`, `vector_atlas_country_atlas.pdf`,
  `country_pages/<ISO3>/`, `country_atlases/vector_atlas_<ISO3>_<Country>.pdf`,
  `response_curves/`, `bioregion_multipliers/`
- validation `outputs/figures/validation/<run_tag>/`
- country rasters `outputs/rasters/countries/<ISO3>/vector_atlas_{abundance,
  distribution,cv,traveltime}.tif`
- The `vector_atlas_` prefix on the handed-out rasters and the atlas PDFs is
  the user's request (2026-12-09): the `prefix` argument of
  `write_map_rasters()`, `write_country_rasters()` and
  `make_single_country_atlas()`, and the file names in the
  `species_atlas_pdf` / `country_atlas_pdf` targets. `make_country_pages()`
  finds the country files by the layer name they end in, so it works with or
  without the prefix. The page PDFs (`country_pages/`,
  `species_atlas_pages/`) are not prefixed: they are atlas parts, and
  `make_atlas_pdf()` reads the atlas structure from their names
- coefficient draws `outputs/draws/coef_draws.rds`; tables `outputs/tables/`
- `outputs/README.txt` (`data_readme`, `write_data_readme()`, 2026-12-09): a
  short navigation guide for the Figshare release, which the user lays out by
  hand (`pdfs/`, `rasters/`, and the names `vector_atlas_all_country_atlas.pdf`
  and `individual_country_atlases/`, which differ from the pipeline's). The
  user wants it short, for navigation only ("details ... will be in a paper").
  If the release layout changes, edit the text in the function.
- **Figshare uploads** (2026-12-09): in the user's other browser every file
  failed ("Something went wrong", even the 1.5 kB README); Chrome works. Hidden
  `.DS_Store` files in the release folder were deleted before upload too

They come from five targets: `run_tag` (dates the plot and validation
folders), `fit_image`, `pred_prefix`, `validation_dir`, `plot_dir`. The fit
depends on `fit_image` alone, so a new `run_tag` does not refit. `run_tag` is
`20261208` (since 2026-12-08: the Iris maps of the 2026-11-22 fit);
`distn_20261014` holds that fit's maps in the old navy / orchid colours.

## Plot targets

- Per-species maps; panels (3×6 grid; featured landscape and portrait; since
  2026-11-18 the four main vectors alone, 2×2, probability only,
  `plot_pred_panel_main_vectors`); dominant species (also masked to
  `expert_maps_buffer_1000`); maxSSS binary ranges (`thresholds_maxsss`,
  `pred_binary`); the RGB main-vector map (`rel_abund_rgb`).
- **One species with country borders** (2026-11-25,
  `R/make_distribution_plot_borders.R`): `distplot()` plus the outlines of
  `atlas_country_boundaries` (cropped to the raster), written as
  `distribution_borders_<species>.png`. Made for coluzzii; not wired into
  `_targets.R`. Until 2026-12-08 the atlas countries left out Egypt, Libya,
  Tunisia, Morocco and Western Sahara, so maps drawn then miss some North
  African borders.
- **coluzzii without the expert mask** (2026-12-01,
  `extras/plot_coluzzii_no_expert.R`, ~6 s, reads the store; not in the
  pipeline): `pred_dist_not_masked` × (1 − bare), plain and with borders, in
  `outputs/figures/distribution_plots/coluzzii_no_expert/`. Rerun after a
  refit.
- **Map colours: Iris** (since 2026-12-08), from the idpalette package
  (`idpalette::iris_violet()`, `iris_periwinkle()`, `iris_mulberry()`, 25
  stops each, via `iris_ramp(guide)`); the stops are not stored in this repo.
  `distplot()` colscheme `iris` (the default; the old `va`, `orchid`, `brick`
  and others remain as options) picks the ramp by guide:
  - probability: Iris Violet, **square root** 0 to 1 (`sqrt_scale = TRUE`,
    probability only), legend 0, 0.01, 0.1, 0.25, 0.5, 1 on a taller bar
    (`legend.key.height` 0.75 cm);
  - abundance: Iris Periwinkle, **capped linear** as before (0 to >=5 on the
    continent, `abundance_limits()`). The user's call on 2026-12-08,
    overriding the square root chosen on 2026-12-03: don't switch it back;
  - CV: Iris Mulberry, capped linear 0 to >=1.
  - Zero cells are the paper colour (`#F5E2C4`); a thin ink (`#120E2D`)
    outline of the land (`land_outline()`, `distplot(land = )`; NA draws
    none). Country pages draw the grey30 country border instead.
  - Binary maps (`binaryplotlist()`): Present Iris Violet's 75% stop
    (`#462D7C`), Absent the paper, with the land outline.
  - Points (alpha 0.7): detected cadetblue2, undetected mid grey `#8C8C8C`
    (was yellow, which vanishes on the paper): the defaults of
    `make_distribution_plots()`, `make_distribution_panels()` and
    `render_species_pages()`. The user chose them on 2026-12-08 after seeing
    orange, teal and green (`add_pa_points()`'s own defaults, deep pink and
    grey80, are never used).
  - North of the Sahara the maps are zero for most species: `maps.md`.
  - **How the 2026-12-08 maps were built without a refit** (~22 min;
    `Rscript extras/remake_maps_on_stored_fit.R` does it again):
    `tar_make(names = <29 targets>, shortcut = TRUE)`: everything under
    `plot_dir`, plus `run_tag`, `plot_dir`, `north_of_sahara`,
    `north_of_sahara_species` and the four `*_map` rasters. `shortcut = TRUE`
    reads everything upstream as stored (the 2026-11-22 fit, its predictions
    and `model_data_spatial_cx`), so the new `raw_data_file` did not trigger
    a refit. If `run_tag` is bumped this way, `run_tag` and `plot_dir` must be
    in `names`, or the stored `plot_dir` is used. Check first with
    `tar_outdated(names = , shortcut = TRUE)`; inject the names with
    `eval(bquote(...(.(names))))`, because `tar_outdated()` evaluates them
    in its callr process.
  - Design and back-story: `extras/colour_schemes/brand/README.md`.
- `coef_draws`: 1,000 coefficient draws pulled out of the fit image once
  (`extract_cv_draws()`), so the plots below never load the image.
- **Response curves** (`plot_response_curves`,
  `R/make_response_curve_plots.R`): one greyscale figure per species from the
  main effects, which are in effect the average bioregion. For land cover:
  relative abundance when a class is 10 percentage points higher than the
  average surveyed location, every other class (bare and sparse included)
  scaled down by the same factor so the total stays 1. The subtitle and heading
  wording are the user's. The user dropped the all-species-per-covariate
  versions as useless.
- **Bioregion multipliers** (`plot_bioregion_multipliers`,
  `R/make_bioregion_multiplier_plots.R`): per species, each bioregion's
  multiplier at its average covariates, with 90% intervals and record counts,
  greyscale; plus the multiplier maps (`bioregion_effect`). Why there are no
  slope figures: `model.md`.
- **Sampling-method effects** (2026-12-04; in `extras/sampling_method_effects/`,
  **not yet in the pipeline**, written to move in as they are). From
  `coef_draws` (`sampling_re`, 1,000 draws) and `model_data_spatial_cx`; reads
  the store only, a few seconds: `Rscript extras/sampling_method_effects/run.R`.
  Writes to `outputs/figures/sampling_method_effects/`:
  - `sampling_method_effects.png`: each method's multiplier exp(`sampling_re`),
    median with 50% and 90% intervals, log axis, line at 1, sorted by median,
    indoor HLC (the maps' method) in bold; greyscale, 16 × 8 cm, 600 dpi.
  - `sampling_method_effects.docx`: the table (method, records, share, effect
    and multiplier as median (90% interval)), caption above and notes below
    (what "records" and "share" mean, the 7 detailed methods inside "other"
    with their records, `sampling_re_sd`). Styled as the data summary table
    (A4, Arial 8 pt, booktabs rules, reusing `format_summary_flextable()` and
    `summary_run()` from `R/make_data_summary_docx.R`). Captioned "Table 2"
    (`table_number`).
  - `sampling_method_effects.csv`: the summary behind both.
  - Functions in `sampling_method_effects.R`:
    `summarise_sampling_method_effects()` (it checks the shares against the
    fit's `sm_prop`, and that every method has a label),
    `make_sampling_method_effects_plot()`, `make_sampling_method_effects_docx()`,
    and two label vectors, `sampling_method_labels` and
    `sampling_method_detailed_labels`. A new method in the data needs a label
    in these, or the summary stops.
  - On the 2026-11-22 fit: outdoor CDC light trap ×2.02 and outdoor resting
    ×1.89; indoor HLC ×0.96 (−0.33 to 0.27 on the log scale); indoor resting
    ×0.72 and "other" ×0.48 are the only ones whose 90% interval lies below
    1. `sampling_re_sd` 0.50 (0.35 to 0.82).
  - **To move into the pipeline** (the user's edit of `_targets.R`):
    1. move `sampling_method_effects.R` to `R/` (`tar_source()` picks up the
       functions and the label vectors);
    2. add, e.g. after `plot_bioregion_multipliers`:

       ```r
       tar_target(
         sampling_method_effects,
         summarise_sampling_method_effects(
           coef_draws_file = coef_draws,
           model_data_spatial = model_data_spatial_cx
         )
       ),

       tar_target(
         plot_sampling_method_effects,
         make_sampling_method_effects_plot(
           sampling_method_effects,
           file = file.path(
             plot_dir,
             "sampling_method_effects.png"
           )
         ),
         format = "file"
       ),

       tar_target(
         table_sampling_method_effects,
         make_sampling_method_effects_docx(
           sampling_method_effects,
           file = "outputs/tables/sampling_method_effects.docx"
         ),
         format = "file"
       ),
       ```

    3. delete `run.R` and the folder, and change the paths in this note.
    These are new targets downstream of `coef_draws`: adding them builds only
    them, with no refit. The target names don't match any function's name.
- **Data and covariate figures** (outside the model set):
  `plot_records_traveltime` (records next to travel time) and
  `plot_covariate_panels`, which makes four figures in `outputs/figures/`:
  `covariate_panels_landscape.png` (5×3) and `covariate_panels_portrait.png`
  (A4; thinned, 300 dpi), and since 2026-11-06, through
  `make_covariate_panels(panels = )`, `covariate_panels_bioregions.png` (key on
  the right, no title, 16 × 11 cm) and `covariate_panels_covariates.png` (3 rows
  × 4, colour bar in the last cell, 16 × 13.1 cm), both 7 pt text at printed
  size, `maxcell = Inf` and 600 dpi. The new arguments (`panels`, `maxcell`,
  `dpi`, `width`, `height`) default to the old behaviour.
- **Continental PNGs are thinned:** `distplot()` defaults to tidyterra's
  500,000-cell cap and the 10 km grid has 732,511 cells. Defaulting to `Inf` was
  offered, not decided.
- **No rootograms are drawn:** `rootgram_data()` fails with "subscript out of
  bounds" (`yrep_matrix[, 1:ncol_yrep]`), and `try()` in
  `validation_and_checking()` hides it. It predates the 2026-10-14 overhaul.

## Atlases

- The species atlas PDF; per-country GeoTIFFs and the country atlas PDF for
  every country in Africa (`atlas_country_list()`; the user's request,
  2026-12-08): the 54 UN member states plus Western Sahara, which GADM keeps
  separate from Morocco. Until 2026-12-08 it was 50 (WHO AFRO plus Sudan,
  Somalia and Djibouti); Egypt, Libya, Morocco, Tunisia and Western Sahara
  were added then, and built on 2026-12-09 into `distn_20261208` (no refit).
  The country atlas opens with a continental "Africa" section
  (`species_atlas_pages` + `traveltime_page`); with 55 countries it is 4,003
  pages, ~400 MB.
- **GADM's server** (geodata.ucdavis.edu, behind `geodata::gadm()`) goes down
  now and then (June, August and 2026-12-08 to 09; rspatial/geodata#115).
  `atlas_country_boundaries` needs it only for outlines not cached in
  `data/raster/geodata/gadm/`. There is no mirror; the Wayback Machine holds
  the whole-world files (`gadm_410-levels.zip`, full detail, not the
  simplified `_pk_low` files the atlas uses).
- **TeX pool size:** the 55-country atlas overflowed xelatex's string pool
  ("TeX capacity exceeded, sorry [pool size=...]"). `make_atlas_pdf()` sets
  `pool_size = 20000000` for the compile and runs it in the build folder (a
  failed run had left `atlas.pdf`/`atlas.log` in the project root).
- **Rendering:** pages are `cairo_pdf`s with the map embedded as an image, one
  pixel per 10 km cell. PDF viewers (Preview, browsers) smooth small images
  whatever the no-interpolate flag says, so small countries blurred.
  `sharpen_raster_grobs()` (`R/raster_for_pdf.R`) enlarges the built image by
  pixel repetition before saving: pixel-identical, +0.3–0.8 s per page against
  ~2.5 s for disaggregating the cells. `raster_for_pdf()` averages down layers
  too big for the page (the ~1 km travel time). tidyterra thins anything over
  500,000 cells, so the atlas draws with `maxcell = Inf`.
- **Cover, footer and citations** (`make_atlas_pdf()`, all three atlas targets;
  2026-10-16, cfaf971): the cover has the Vector Atlas logo, title and
  "Please cite as" with two citations between green rules: Vector Atlas (2026),
  and Ryan, Sinka & Golding (2026) on Figshare, doi 10.26188/34044441. Every
  later page's footer has a small logo, the same citations, the "Contents" link
  and the page number; both URLs are clickable; the contents starts on page 2.
  The citations are the `citations` argument's default, written as LaTeX.
  **No subtitle** (2026-12-08): the user wants none on any cover ("leave this
  off entirely"); the targets pass no `subtitle`. Don't add one back.
- **Country name on every page** (2026-12-08, the user's request): in a
  country atlas (`type = "country"`, so the combined and the single-country
  atlases) the header, top right, names the section's country, or "Africa"
  in the continental section (`\areaname`, set by `area_section()`). Empty
  on the contents pages and in the species atlas.
- **Logo:** `data/vector-atlas-logo.pdf` (the `logo` argument), made from the
  SVG with `rsvg-convert -f pdf` (xelatex can't include an SVG; 5.7 KB against
  the PNG's 104 KB; embedded once and reused). `data/` is git-ignored, so copy
  the logo to Spartan; targets doesn't track it, so a new logo needs the atlases
  invalidated by hand.
- **Open:** *Anopheles* in the title is not italic.

## Side targets (listed for the user to decide on, not removed)

None feeds the model, the cubes or the CV.

- *The hull and range-offset chain:* `bioregions_v`, `convex_hulls`,
  `bioregion_hulls`, `point_hulls_*`, `convex_offset_maps` (~18 min),
  `bioregion_offset_maps` (~38 min), `range_offsets`; also `bioregions_all`,
  `species_unique_presence_location_records`, `mod_dat_pts`.
- *Nothing downstream:* the ten `africa_mess*` / `africa_exdet*` novelty maps
  (on the pre-`_cx` data); `bg_points`; `bioregion_names_mask` →
  `bioregion_mask_5` → `bioregion_mask_10` → `landscape_mask_10`; `offsets_10`,
  `offsets_avg_p_5`, `offsets_avg_p_10`; `expert_offset_maps_500` →
  `expert_offset_maps_10_500`; `esa_landcover_year` → `esa_landcover_all`, and
  `esa_landcover_lookup`; `bioregion_stack`; `west_africa_extent`, `nga`, `cod`,
  `kentzauga`, `ken`, `uga`; `exploration_full_data_records`;
  `presences_outside_expert_range` (+ `_plot`);
  `species_unique_location_records` (+ `_presence_records`);
  `data_summary_table`, `pa_data_table`, `covs_plots`, `bias_offset_plots`,
  `simple_point_plots`.
- *Unused by the model but in its chain* (soil, subrealm and others):
  `covariates.md`. Removing those invalidates the fit.
- **`africa_mess_br` and `africa_exdet_br` fail now and then** with
  `[writeRaster] too many values for writing: 5853242 > 2926621` (exactly 2 ×
  ncell). A terra bug, seen in 1.9.40: calling `writeValues()` more than once
  into an in-memory raster doubles the buffer, and whether `bssdm::mess()` /
  `exdet()` write in more than one block depends on free RAM, so it is
  intermittent and worse inside a pipeline run. `R/mess_safe.R` (MESS through
  bssdm's data.frame method) avoids it for MESS but is not wired in; exdet has
  no safe version. Closest upstream report: rspatial/terra#1692 (closed). State 2026-11-24: `africa_mess_br` built 2026-11-23;
  `africa_exdet_br` errored 2026-11-09 and is the only outdated target.

## Disk and old outputs

- **Cleanup of 2026-11-23** (project 82 → 47 GB), at the user's request; none
  was tracked by a current target. Deleted: the old fit images
  `outputs/images/model_fit_test_source_re_rep{,_cx,_noinf}.RData` and
  `model_fit_test_source_re_rep.RData` in the root (the `_rep_cx` image was the
  only other draw of the background methods, so that comparison is no longer
  possible); `outputs/rasters/abundance_cubes/` (old unmasked cubes);
  `outputs/rasters/countries_rep_cx/`;
  `outputs/figures/distribution_plots/distn_20260928_rep_cx/`;
  `outputs/model_layers_mech.tif`; `data/raster/mechmask_africa_covs_std.tif`;
  `outputs/predstemp/`; `extras/sre_*_draws.rds` (so the `extras/sre_*` scripts
  that read them can't rerun); a 2024 RStudio suspended session in
  `.Rproj.user/`.
- **Kept, unreferenced, the user's call:** `data/raster/landcover_raw.tif`
  (2.3 GB; the target of that name lives in `_targets/objects`), `data/covs.tif`
  (1.2 GB), `outputs/images/model_fit_os.RData` (6.5 GB, os decision pending),
  `outputs/rasters/multispecies_pp_os*.tif`, `data/raster/map_covs/*.zip`
  (1.8 GB), older `distribution_plots/` runs, and older rasters in
  `outputs/rasters/` (`reparam_*`, `multisp_pp_lambda_no_offset_*`, `p_8spp_*`,
  `spartan_*`, `via_spartan/`, `archive_plots_*`,
  `20251029_dominant_simple_covs/`).
- **Don't delete** `data/raster/esa_landcover/*.zip` (14 GB): the files of the
  live `esa_landcover_zip` target.
- `outputs/overhaul_check/duplicate_outputs.csv` predates the cleanup; most of
  its large rows are gone. The `_os` targets still have store entries
  (`tar_prune()` not run).

## Session artefacts (git-ignored)

`outputs/session_20261001/` (test renders, bioregion prototypes, final test
figures, `abundance_drivers.txt` and its scripts, `response_review/`);
`outputs/overhaul_check/`; `outputs/greta_issue/` (greta reprex and issue text,
not filed); `outputs/model_comparison/` (os); `outputs/mask_check/`;
`outputs/kappa_sahara_preview/`. `extras/plot_sources_by_country.R` is the
user's, untracked.

## Country data extracts (not part of this project)

`nigeria_environmental_space/` (2026-10-19, by
`extras/make_nigeria_environmental_space.R`; TerraClimate climate added
2026-11-24 by `extras/make_nigeria_terraclimate.R`, a one-off unlikely to be
revisited) and `uganda_environmental_space/` (2026-10-23, by
`extras/make_uganda_environmental_space.R`). Covariates cut out for the user's
other work; nothing in the pipeline reads them. Don't extend, regenerate or
wire them in unless asked. Each has a `README.md` (Nigeria also an `AGENTS.md`).
They are cropped and masked to GADM 4.1 level 0 (the `nga` and `uga` targets)
on the 5 km grid, read from `outputs/raster/` and the store: the finest the
project holds (the raw 1 km footprint was not
kept, and the 300 m ESA source holds one class per cell, not proportions).
`.tif` and `.csv` files are git-ignored, and each folder's `.gitignore` ignores
its boundary `.gpkg`. The original scripts and notes were committed on
2026-11-06 (2becaa2, 6712720).
