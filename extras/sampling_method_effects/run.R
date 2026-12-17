# The sampling-method effects of the current fit, as a plot, a Word table and
# a CSV. Reads the store only (coef_draws, model_data_spatial_cx); a few
# seconds. Run from the project root after a fit:
#   Rscript extras/sampling_method_effects/run.R
# Writes to outputs/figures/sampling_method_effects/:
# - sampling_method_effects.png
# - sampling_method_effects.docx
# - sampling_method_effects.csv
# To move into the pipeline: agent_notes/outputs.md, "Sampling-method
# effects".

suppressMessages({
  library(targets)
  library(ggplot2)
})

source("R/make_data_summary_docx.R")
source("extras/sampling_method_effects/sampling_method_effects.R")

out_dir <- "outputs/figures/sampling_method_effects"

effects <- summarise_sampling_method_effects(
  coef_draws_file = tar_read(coef_draws),
  model_data_spatial = tar_read(model_data_spatial_cx)
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

readr::write_csv(
  effects,
  file.path(
    out_dir,
    "sampling_method_effects.csv"
  )
)

make_sampling_method_effects_plot(
  effects,
  file = file.path(
    out_dir,
    "sampling_method_effects.png"
  )
)

make_sampling_method_effects_docx(
  effects,
  file = file.path(
    out_dir,
    "sampling_method_effects.docx"
  )
)

print(
  effects |>
    dplyr::select(
      method,
      records,
      share,
      median,
      lower_90,
      upper_90,
      mult_median
    ),
  width = 120
)
print(attr(effects, "sd"))
print(attr(effects, "other"))
