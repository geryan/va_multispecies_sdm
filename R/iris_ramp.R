#' The Iris colour ramp for a map type
#'
#' Iris is the map colour series chosen on 2026-12-03
#' (extras/colour_schemes/brand/README.md), now in the idpalette package. Its
#' three sibling ramps share their lightest colour (the "paper", Papyrus
#' #F5E2C4) and their darkest (the "ink", Midnight #120E2D) and differ in
#' their middle tones:
#'
#' - probability of occurrence: Iris Violet
#' - relative abundance: Iris Periwinkle
#' - CV: Iris Mulberry
#'
#' Zero takes the paper colour, so masked land has no separate grey.
#'
#' @param guide "prob", "abundance", "cv", or "none" (taken as "prob")
#' @return character vector of 25 hex colours, paper to ink
#' @author geryan
#' @export
iris_ramp <- function(
    guide = c(
      "prob",
      "abundance",
      "cv",
      "none"
    )
){

  guide <- match.arg(guide)

  ramp <- switch(
    guide,
    prob = idpalette::iris_violet(),
    none = idpalette::iris_violet(),
    abundance = idpalette::iris_periwinkle(),
    cv = idpalette::iris_mulberry()
  )

  # drop the idpalette class, so the colours behave as a plain vector
  as.character(unclass(ramp))

}
