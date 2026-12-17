#' .. content for \description{} (no empty lines) ..
#'
#' .. content for \details{} ..
#'
#' @title
#' @param pred_dist
#' @param model_data_spatial
#' @param plot_dir description
#' @return
#' @author geryan
#' @export
make_distribution_plots <- function(
    pred_dist,
    model_data_spatial,
    plot_dir = "outputs/figures/distribution_plots/",
    colp = "cadetblue2",
    # mid grey, not yellow: yellow vanishes on the Iris paper colour
    cola = "#8C8C8C",
    colscheme = "iris",
    distpoints = TRUE,
    guide = c("prob", "none", "abundance", "cv"),
    prefix = "distribution",
    log_scale = FALSE,
    sqrt_scale = FALSE
) {

  guide = match.arg(guide)

  dist_plots_va <- distplotlist(
    pred_dist,
    colscheme = colscheme,
    guide = guide,
    log_scale = log_scale,
    sqrt_scale = sqrt_scale
  )

  saveplotlist(
    dist_plots_va,
    dir = plot_dir,
    prefix = prefix
  )

  if(distpoints){

    dist_plots_va_points <- add_pa_points_list(
      dist_plots_va,
      model_data_spatial,
      colp = colp,
      cola = cola
    )

    saveplotlist(
      dist_plots_va_points,
      dir = plot_dir,
      prefix = "distpoints"
    )

  }


  NULL

}
