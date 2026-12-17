#' Binary range maps, one ggplot per species
#'
#' Predicted present in Iris Violet's 75% stop (#462D7C) and absent in the
#' Iris paper (#F5E2C4), with the outline of the land in the ink, as on the
#' probability maps, and the maxSSS threshold in the subtitle. Used for the per-species files (make_binary_range_plots()) and,
#' via its `plots` argument, the featured panels
#' (make_distribution_panels_featured()).
#'
#' @param pred_binary SpatRaster of 0 / 1, one layer per species
#' @param thresholds tibble from maxsss_thresholds()
#' @param subtitle "full" (threshold, sensitivity, specificity and cell
#'   counts), "short" (threshold only, for small panels) or "none"
#' @return named list of ggplots
#' @author geryan
#' @export
binaryplotlist <- function(
    pred_binary,
    thresholds,
    subtitle = c("full", "short", "none")
){

  subtitle <- match.arg(subtitle)

  ramp <- iris_ramp("prob")

  land <- land_outline(pred_binary)

  sapply(
    X = names(pred_binary),
    FUN = function(sp){

      x <- terra::subset(pred_binary, sp)

      levels(x) <- data.frame(
        ID = c(0, 1),
        range = c("Absent", "Present")
      )

      th <- thresholds[thresholds$species == sp, ]

      sub <- switch(
        subtitle,
        full = sprintf(
          "maxSSS threshold %.3f: sensitivity %.2f, specificity %.2f (%d presence, %d absence cells)",
          th$threshold,
          th$sensitivity,
          th$specificity,
          th$presence_cells,
          th$absence_cells
        ),
        short = sprintf(
          "threshold %s",
          signif(th$threshold, 2)
        ),
        none = NULL
      )

      ggplot() +
        geom_spatraster(
          data = x
        ) +
        scale_fill_manual(
          values = c(
            Absent = ramp[1],
            Present = ramp[19]
          ),
          na.value = "transparent",
          na.translate = FALSE,
          drop = FALSE,
          name = "Predicted\nrange"
        ) +
        tidyterra::geom_spatvector(
          data = land,
          fill = NA,
          colour = utils::tail(ramp, 1),
          linewidth = 0.12
        ) +
        theme_void() +
        labs(
          title = bquote(italic(.(paste0("Anopheles ", sp)))),
          subtitle = sub
        )

    },
    simplify = FALSE
  )

}
