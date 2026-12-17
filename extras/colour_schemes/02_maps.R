# Maps in each colour scheme of schemes.R. Run from the project root:
#   Rscript extras/colour_schemes/02_maps.R [panels|species|points|all]
# Reads pred_p, pred_lambda, pred_cv and model_data_spatial_cx from the store
# and writes to cs_out_dir:
# - panels/: the featured panel (as panel_*_featured.png) of each map type in
#   each scheme, on the linear and the stretched scale. ~17 s each, 30 panels
# - species/: one species per sheet, every scheme in a row, the three map
#   types across, on one scale. Main and secondary species (~18 s each)
# - points/: the probability map (stretched) of a species with its records,
#   in each scheme: the point colours used now (cadetblue2, yellow), the
#   scheme's highest-contrast pair, and black presences with white absences
# - species/slides/, points/slides/: the same sheets in two landscape halves
#   (current, 1, 2 and 3, 4, 5), for the deck
# All of it takes ~15 min.

source("extras/colour_schemes/schemes.R")

part <- commandArgs(trailingOnly = TRUE)
if (!length(part)) {
  part <- "all"
}

r <- list(
  prob = tar_read(pred_p),
  abundance = tar_read(pred_lambda),
  cv = tar_read(pred_cv)
)

scale_name <- function(stretch){
  if (stretch) "stretched" else "linear"
}

# ---- featured panels --------------------------------------------------------

if (any(part %in% c("panels", "all"))) {

  jobs <- expand.grid(
    scheme = names(cs_schemes),
    guide = cs_guides,
    stretch = c(FALSE, TRUE),
    stringsAsFactors = FALSE
  ) |>
    # CV stays linear
    filter(!(guide == "cv" & stretch))

  for (i in seq_len(nrow(jobs))) {
    j <- jobs[i, ]
    file <- file.path(
      cs_out_dir,
      "panels",
      sprintf(
        "panel_%s_%s_%s.png",
        j$guide,
        scale_name(j$stretch),
        j$scheme
      )
    )
    t0 <- Sys.time()
    cs_panel_featured(
      cs_map_list(
        r[[j$guide]],
        scheme = j$scheme,
        guide = j$guide,
        stretch = j$stretch
      ),
      file = file
    )
    message(
      basename(file),
      ": ",
      round(as.numeric(difftime(Sys.time(), t0, units = "secs"))),
      " s"
    )
  }

}

# the sheets below also go out in two landscape halves (current, 1, 2 and
# 3, 4, 5) at a size that reads on a slide; plots are named "<scheme> <...>"
save_halves <- function(plots, title, subtitle, stem){
  schemes <- names(cs_schemes)
  halves <- list(
    schemes[1:3],
    schemes[4:6]
  )
  dir.create(
    dirname(stem),
    recursive = TRUE,
    showWarnings = FALSE
  )
  for (k in seq_along(halves)) {
    keep <- sub(" .*", "", names(plots)) %in% halves[[k]]
    sheet <- wrap_plots(
      plots[keep],
      ncol = 3,
      byrow = TRUE
    ) +
      plot_annotation(
        title = title,
        subtitle = subtitle
      )
    file <- sprintf("%s_%d.png", stem, k)
    ggsave(
      file,
      sheet,
      width = 12,
      height = 9,
      dpi = 200,
      bg = "white"
    )
    message(basename(file))
  }
}

# ---- one species, every scheme ---------------------------------------------

if (any(part %in% c("species", "all"))) {

  sheet_species <- c(
    "funestus",
    "coustani",
    "melas",
    "nili",
    "leesoni"
  )

  for (sp in sheet_species) {
    for (stretch in c(FALSE, TRUE)) {

      plots <- list()

      for (scheme in names(cs_schemes)) {
        for (guide in cs_guides) {
          p <- cs_map(
            r[[guide]],
            sp,
            scheme = scheme,
            guide = guide,
            stretch = stretch,
            limits = cs_limits(r[[guide]], guide, stretch)
          ) +
            labs(
              title = if (guide == "prob") cs_schemes[[scheme]]$label else NULL,
              # column headings on the first row of each half
              subtitle = if (scheme %in% names(cs_schemes)[c(1, 4)]) cs_guide_names[[guide]] else NULL
            ) +
            theme(
              plot.title = element_text(size = 9, face = "bold"),
              plot.subtitle = element_text(size = 9),
              legend.title = element_text(size = 7),
              legend.text = element_text(size = 6),
              legend.key.height = unit(0.5, "cm"),
              legend.key.width = unit(0.25, "cm")
            )
          plots[[paste(scheme, guide)]] <- p
        }
      }

      sheet_title <- bquote(italic(.(paste0("Anopheles ", sp))) ~ "-" ~ .(scale_name(stretch)) ~ "scale")
      sheet_subtitle <- if (stretch) {
        "Probability on a square-root scale, abundance on a log scale, CV linear; one scale per map type shared by all species"
      } else {
        "Linear scales, as now; one scale per map type shared by all species"
      }

      sheet <- wrap_plots(
        plots,
        ncol = 3,
        byrow = TRUE
      ) +
        plot_annotation(
          title = sheet_title,
          subtitle = sheet_subtitle
        )

      save_halves(
        plots,
        title = sheet_title,
        subtitle = sheet_subtitle,
        stem = file.path(
          cs_out_dir,
          "species",
          "slides",
          sprintf("species_%s_%s", sp, scale_name(stretch))
        )
      )

      file <- file.path(
        cs_out_dir,
        "species",
        sprintf(
          "species_%s_%s.png",
          sp,
          scale_name(stretch)
        )
      )

      dir.create(
        dirname(file),
        recursive = TRUE,
        showWarnings = FALSE
      )

      ggsave(
        file,
        sheet,
        width = 10,
        height = 16,
        dpi = 200,
        bg = "white"
      )

      message(basename(file))

    }
  }

}

# ---- records on the probability map ----------------------------------------

if (any(part %in% c("points", "all"))) {

  mds <- tar_read(model_data_spatial_cx)

  suggestions <- read.csv(
    file.path(cs_out_dir, "point_colour_suggestions.csv")
  )

  point_sets <- function(scheme){
    s <- suggestions[suggestions$scheme == scheme, ]
    list(
      `Now, maps and atlases` = c("cadetblue2", "yellow"),
      `For slides: highest contrast, projector included` = c(s$present, s$absent),
      `For print: presences stand out` = c("black", "white")
    )
  }

  for (sp in c("coustani", "funestus")) {

    limits <- c(0, 1)
    plots <- list()

    for (scheme in names(cs_schemes)) {

      base <- cs_map(
        r$prob,
        sp,
        scheme = scheme,
        guide = "prob",
        stretch = TRUE,
        limits = limits,
        legend = FALSE
      )

      sets <- point_sets(scheme)

      for (k in seq_along(sets)) {
        p <- add_pa_points_list(
          stats::setNames(list(base), sp),
          mds,
          colp = sets[[k]][1],
          cola = sets[[k]][2]
        )[[sp]] +
          labs(
            title = if (k == 1) cs_schemes[[scheme]]$label else NULL,
            subtitle = paste0(
              names(sets)[k],
              " (",
              paste(sets[[k]], collapse = ", "),
              ")"
            )
          ) +
          theme(
            plot.title = element_text(size = 9, face = "bold"),
            plot.subtitle = element_text(size = 7)
          )
        plots[[paste(scheme, k)]] <- p
      }

    }

    sheet_title <- bquote(italic(.(paste0("Anopheles ", sp))) ~ "records on the probability map (square-root scale)")
    sheet_subtitle <- "Presences drawn over absences, at alpha 0.7, as add_pa_points() draws them"

    sheet <- wrap_plots(
      plots,
      ncol = 3,
      byrow = TRUE
    ) +
      plot_annotation(
        title = sheet_title,
        subtitle = sheet_subtitle
      )

    save_halves(
      plots,
      title = sheet_title,
      subtitle = sheet_subtitle,
      stem = file.path(
        cs_out_dir,
        "points",
        "slides",
        sprintf("points_%s", sp)
      )
    )

    file <- file.path(
      cs_out_dir,
      "points",
      sprintf(
        "points_%s.png",
        sp
      )
    )

    dir.create(
      dirname(file),
      recursive = TRUE,
      showWarnings = FALSE
    )

    ggsave(
      file,
      sheet,
      width = 10,
      height = 16,
      dpi = 200,
      bg = "white"
    )

    message(basename(file))

  }

}
