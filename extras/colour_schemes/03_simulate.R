# The featured panels as other viewers would see them. Run from the project
# root after 02_maps.R:
#   Rscript extras/colour_schemes/03_simulate.R
# For each scheme, one sheet: probability (stretched), abundance (stretched)
# and CV down the side; normal vision, deuteranopia (Machado et al. 2009, full
# severity) and a rough projector (pale tints clipped, blacks lifted, less
# chroma) across. Writes simulated/sim_<scheme>.png and the single simulated
# panels it is made from to cs_out_dir.

source("extras/colour_schemes/schemes.R")

views <- c(
  normal = "Normal vision",
  deutan = "Deuteranopia",
  projector = "Projector (rough)"
)

maps <- c(
  prob = "panel_prob_stretched",
  abundance = "panel_abundance_stretched",
  cv = "panel_cv_linear"
)

for (scheme in names(cs_schemes)) {

  cells <- list()

  for (m in names(maps)) {

    src <- file.path(
      cs_out_dir,
      "panels",
      sprintf("%s_%s.png", maps[[m]], scheme)
    )

    for (v in names(views)) {

      out <- file.path(
        cs_out_dir,
        "simulated",
        "single",
        sprintf("%s_%s_%s.png", maps[[m]], scheme, v)
      )

      cs_simulate_png(
        src,
        out,
        view = v,
        step = 3
      )

      cells[[paste(m, v)]] <- patchwork::wrap_elements(
        plot = grid::rasterGrob(
          png::readPNG(out)
        )
      ) +
        labs(
          title = paste0(cs_guide_names[[m]], ": ", views[[v]])
        ) +
        theme(
          plot.title = element_text(size = 10)
        )

    }

  }

  sheet <- wrap_plots(
    cells,
    ncol = 3,
    byrow = TRUE
  ) +
    plot_annotation(
      title = cs_schemes[[scheme]]$label,
      subtitle = "Probability on a square-root scale, abundance on a log scale, CV linear",
      theme = theme(
        plot.title = element_text(size = 16, face = "bold")
      )
    )

  file <- file.path(
    cs_out_dir,
    "simulated",
    sprintf("sim_%s.png", scheme)
  )

  ggsave(
    file,
    sheet,
    width = 18,
    height = 10,
    dpi = 200,
    bg = "white"
  )

  message(basename(file))

}
