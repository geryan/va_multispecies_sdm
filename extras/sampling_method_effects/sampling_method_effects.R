# The sampling-method effects (`sampling_re`) of the current fit: a summary
# table, a plot and a Word table. Written to move into R/ as they are (see
# agent_notes/outputs.md, "Sampling-method effects"); until then sourced by
# run.R in this folder. The Word table uses format_summary_flextable() and
# summary_run() from R/make_data_summary_docx.R.

# readable names for the nine model methods, in the order they are shown when
# effects tie
sampling_method_labels <- c(
  human_landing_catch_ind = "Human landing catch, indoor",
  human_landing_catch_out = "Human landing catch, outdoor",
  human_landing_catch_unk = "Human landing catch, location not recorded",
  cdc_lt_ind = "CDC light trap, indoor",
  cdc_lt_out = "CDC light trap, outdoor",
  cdc_lt_unk = "CDC light trap, location not recorded",
  hri = "Indoor resting",
  outdoor_resting = "Outdoor resting",
  other = "Other"
)

# the detailed methods folded into "other" by reduce_sampling_methods(), plus
# the records whose method was "other" or not recorded to begin with (a
# detailed method new to "other" needs a label here)
sampling_method_detailed_labels <- c(
  larvae = "larval sampling",
  other = "other or not recorded",
  human_baited_net_unk = "human-baited net",
  human_baited_net_ind = "human-baited net",
  human_baited_net_out = "human-baited net",
  window_exit = "window exit trap",
  odour = "odour-baited trap",
  animal_baited_net = "animal-baited net",
  tent_trap = "tent trap"
)

#' Summarise the sampling-method effects
#'
#' One row per sampling method: the posterior median and 50% and 90%
#' intervals of its effect (`sampling_re`, on the log scale of relative
#' abundance) and of the multiplier exp(effect), with the method's records in
#' the model's data and their share. The shares are the fit's `sm_prop`,
#' checked against the records.
#'
#' @param coef_draws_file the `coef_draws` file (`extract_cv_draws()`)
#' @param model_data_spatial the data the model was fitted to
#'   (`model_data_spatial_cx`)
#' @return a tibble, sorted from the largest median effect to the smallest,
#'   with attributes `sd` (quantiles of `sampling_re_sd`) and `other` (the
#'   records behind "other", by detailed method)
#' @author geryan
summarise_sampling_method_effects <- function(
    coef_draws_file,
    model_data_spatial
){

  draws <- readRDS(coef_draws_file)

  re <- draws$sampling_re
  colnames(re) <- draws$sampling_methods

  # a method new to the data needs a label in sampling_method_labels
  stopifnot(
    all(draws$sampling_methods %in% names(sampling_method_labels))
  )

  records <- model_data_spatial |>
    dplyr::filter(!is.na(sampling_method)) |>
    dplyr::count(
      sampling_method,
      name = "records"
    )

  share_check <- records$records / sum(records$records)
  names(share_check) <- records$sampling_method

  stopifnot(
    setequal(
      names(share_check),
      draws$sampling_methods
    ),
    isTRUE(
      all.equal(
        share_check[names(draws$sm_prop)],
        draws$sm_prop,
        check.attributes = FALSE
      )
    )
  )

  q <- function(x, p){
    apply(
      x,
      2,
      stats::quantile,
      probs = p
    )
  }

  effects <- tibble::tibble(
    sampling_method = colnames(re),
    method = unname(sampling_method_labels[colnames(re)]),
    median = q(re, 0.5),
    lower_50 = q(re, 0.25),
    upper_50 = q(re, 0.75),
    lower_90 = q(re, 0.05),
    upper_90 = q(re, 0.95)
  ) |>
    dplyr::left_join(
      records,
      by = "sampling_method"
    ) |>
    dplyr::mutate(
      share = records / sum(records),
      dplyr::across(
        c(median, lower_50, upper_50, lower_90, upper_90),
        exp,
        .names = "mult_{.col}"
      ),
      # does the 90% interval leave out no effect (0, a multiplier of 1)?
      clear_of_zero = lower_90 > 0 | upper_90 < 0,
      tie_order = match(
        sampling_method,
        names(sampling_method_labels)
      )
    ) |>
    dplyr::arrange(
      dplyr::desc(median),
      tie_order
    ) |>
    dplyr::select(-tie_order)

  other <- model_data_spatial |>
    dplyr::filter(sampling_method == "other") |>
    dplyr::mutate(
      detailed = unname(
        sampling_method_detailed_labels[sampling_method_detailed]
      )
    ) |>
    dplyr::count(
      detailed,
      name = "records"
    ) |>
    dplyr::arrange(dplyr::desc(records))

  stopifnot(!anyNA(other$detailed))

  attr(effects, "sd") <- stats::quantile(
    draws$sampling_re_sd,
    c(0.05, 0.5, 0.95)
  )
  attr(effects, "other") <- other

  effects

}

#' Plot the sampling-method effects
#'
#' Each method's multiplier on relative abundance, exp(`sampling_re`): the
#' posterior median, with 50% (thick) and 90% (thin) intervals, on a log axis,
#' against no effect (1). Indoor human landing catch, the method the maps are
#' drawn for, is in bold. Greyscale.
#'
#' @param effects from summarise_sampling_method_effects()
#' @param file the PNG to write
#' @param width,height in cm
#' @return `file`
#' @author geryan
make_sampling_method_effects_plot <- function(
    effects,
    file,
    width = 16,
    height = 8
){

  effects <- effects |>
    dplyr::mutate(
      method = factor(
        method,
        levels = rev(method)
      )
    )

  # indoor HLC's label in bold, as plotmath (ggplot2 does not support a
  # vector of faces in element_text())
  hlc <- sampling_method_labels[["human_landing_catch_ind"]]
  y_labels <- lapply(
    levels(effects$method),
    function(l){
      if (l == hlc) bquote(bold(.(l))) else l
    }
  ) |>
    as.expression()

  p <- ggplot2::ggplot(
    effects,
    ggplot2::aes(
      y = method
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 1,
      linetype = "dashed",
      colour = "grey50",
      linewidth = 0.4
    ) +
    ggplot2::geom_linerange(
      ggplot2::aes(
        xmin = mult_lower_90,
        xmax = mult_upper_90
      ),
      linewidth = 0.5,
      colour = "grey20"
    ) +
    ggplot2::geom_linerange(
      ggplot2::aes(
        xmin = mult_lower_50,
        xmax = mult_upper_50
      ),
      linewidth = 1.8,
      colour = "grey20"
    ) +
    ggplot2::geom_point(
      ggplot2::aes(
        x = mult_median
      ),
      size = 2.4,
      shape = 21,
      fill = "white",
      colour = "black",
      stroke = 0.6
    ) +
    ggplot2::scale_x_continuous(
      transform = "log",
      breaks = c(0.25, 0.5, 1, 2, 4),
      labels = c("0.25", "0.5", "1", "2", "4"),
      limits = c(0.25, 4)
    ) +
    ggplot2::scale_y_discrete(
      labels = y_labels
    ) +
    ggplot2::labs(
      x = "Multiplier on relative abundance",
      y = NULL
    ) +
    ggplot2::theme_minimal(
      base_size = 9
    ) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(
        colour = "black"
      ),
      axis.text.x = ggplot2::element_text(
        colour = "black"
      ),
      plot.background = ggplot2::element_rect(
        fill = "white",
        colour = NA
      )
    )

  dir.create(
    dirname(file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  ggplot2::ggsave(
    filename = file,
    plot = p,
    width = width,
    height = height,
    units = "cm",
    dpi = 600,
    bg = "white"
  )

  file

}

#' The sampling-method effects as a Word table, for the manuscript
#'
#' One row per method, in the order of the plot: records and their share,
#' and the effect and its multiplier, each as the posterior median with its
#' 90% interval. Caption above, notes below. A4 portrait, 2 cm margins,
#' Arial, booktabs-style rules, as make_data_summary_docx().
#'
#' @param effects from summarise_sampling_method_effects()
#' @param file the .docx to write
#' @param table_number used in the caption
#' @return `file`
#' @author geryan
make_sampling_method_effects_docx <- function(
    effects,
    file,
    table_number = 2
){

  num <- function(x, digits = 2){
    # a true minus sign, not a hyphen
    sub(
      "^-",
      "−",
      formatC(
        x,
        format = "f",
        digits = digits
      )
    )
  }

  interval <- function(m, lo, hi){
    sprintf(
      "%s (%s to %s)",
      num(m),
      num(lo),
      num(hi)
    )
  }

  tab <- effects |>
    dplyr::transmute(
      method,
      records = formatC(
        records,
        format = "d",
        big.mark = ","
      ),
      share = sprintf(
        "%.1f",
        100 * share
      ),
      effect = interval(
        median,
        lower_90,
        upper_90
      ),
      multiplier = interval(
        mult_median,
        mult_lower_90,
        mult_upper_90
      )
    )

  # widths in DXA (1/1440 in), totalling the 9638 between 2 cm margins
  widths <- c(
    method = 3438,
    records = 900,
    share = 900,
    effect = 2200,
    multiplier = 2200
  )

  rule_outer <- officer::fp_border(
    color = "black",
    width = 1
  )
  rule_inner <- officer::fp_border(
    color = "black",
    width = 0.5
  )

  hlc_row <- which(effects$sampling_method == "human_landing_catch_ind")

  ft <- flextable::flextable(
    tab,
    col_keys = names(widths)
  ) |>
    flextable::set_header_labels(
      values = list(
        method = "Sampling method",
        records = "Records",
        share = "Share (%)",
        effect = "Effect (log scale)",
        multiplier = "Multiplier"
      )
    ) |>
    format_summary_flextable(
      rule_outer = rule_outer,
      rule_inner = rule_inner
    ) |>
    flextable::align(
      j = 1,
      align = "left",
      part = "all"
    ) |>
    flextable::align(
      j = 2:5,
      align = "right",
      part = "all"
    ) |>
    flextable::bold(
      i = hlc_row,
      part = "body"
    ) |>
    flextable::width(
      j = names(widths),
      width = widths / 1440,
      unit = "in"
    )

  sd_q <- attr(effects, "sd")
  other <- attr(effects, "other")

  other_text <- paste(
    sprintf(
      "%s (%s)",
      other$detailed,
      formatC(
        other$records,
        format = "d",
        big.mark = ","
      )
    ),
    collapse = ", "
  )

  caption <- officer::fpar(
    summary_run(
      sprintf(
        "Table %s.",
        table_number
      ),
      bold = TRUE
    ),
    summary_run(
      paste0(
        " Estimated effects of sampling method. Each method has one effect, ",
        "shared by all species and by all three likelihoods (counts, ",
        "presence-absence and presence-only). The effect is on the log scale ",
        "of relative abundance, and the multiplier, its exponential, is how ",
        "many times more of a species the method records than a method with ",
        "no effect. Values are posterior medians with 90% credible intervals, ",
        "from 1,000 posterior draws. The maps are for indoor human landing ",
        "catch (bold). Methods are ordered by their median effect."
      )
    ),
    fp_p = officer::fp_par(
      padding.bottom = 6,
      keep_with_next = TRUE
    )
  )

  notes <- officer::fpar(
    summary_run(
      paste0(
        "Records: the rows of the model's data (counts, presence-absence ",
        "and presence-only, including inferred absences) under each method; ",
        "share: their share of all ",
        formatC(
          sum(effects$records),
          format = "d",
          big.mark = ","
        ),
        " records, which also weights each method's effect in the averaged ",
        "method effect given to the background points. Other: ",
        other_text,
        ". The effects are drawn around zero with a common standard ",
        "deviation, estimated at ",
        num(sd_q[[2]]),
        " (90% interval ",
        num(sd_q[[1]]),
        " to ",
        num(sd_q[[3]]),
        ")."
      )
    ),
    fp_p = officer::fp_par(
      padding.top = 6
    )
  )

  doc <- officer::read_docx() |>
    officer::body_set_default_section(
      officer::prop_section(
        page_size = officer::page_size(
          orient = "portrait",
          width = 11906 / 1440,
          height = 16838 / 1440
        ),
        page_margins = officer::page_mar(
          top = 1134 / 1440,
          bottom = 1134 / 1440,
          left = 1134 / 1440,
          right = 1134 / 1440,
          header = 0.5,
          footer = 0.5,
          gutter = 0
        ),
        type = "continuous"
      )
    ) |>
    officer::body_add_fpar(caption) |>
    flextable::body_add_flextable(
      ft,
      align = "left"
    ) |>
    officer::body_add_fpar(notes)

  dir.create(
    dirname(file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  print(
    doc,
    target = file
  )

  file

}
