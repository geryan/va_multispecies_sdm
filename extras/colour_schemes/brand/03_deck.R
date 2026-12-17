# A 16:9 deck of the branded families, to project in the room where the maps
# will be shown. Run from the project root after 01, 02 and 04:
#   Rscript extras/colour_schemes/brand/03_deck.R
# Writes brand_out_dir/brand_deck.pptx: the recommended family first, as a
# swatch card and in the maps next to the current scheme, then the test of
# the three siblings on one layer, then the other two families.

source("extras/colour_schemes/brand/brand.R")

library(officer)

slide_w <- 13.333
slide_h <- 7.5

# officer's template is 4:3; the same file with a 16:9 slide size
widescreen_template <- function(out){
  src <- system.file(
    "template",
    "template.pptx",
    package = "officer"
  )
  dir <- tempfile("pptx_")
  utils::unzip(
    src,
    exdir = dir
  )
  pres <- file.path(dir, "ppt", "presentation.xml")
  xml <- paste(
    readLines(pres, warn = FALSE),
    collapse = "\n"
  )
  xml <- sub(
    '<p:sldSz[^>]*/>',
    '<p:sldSz cx="12192000" cy="6858000"/>',
    xml
  )
  writeLines(xml, pres)
  out <- normalizePath(out, mustWork = FALSE)
  old <- setwd(dir)
  on.exit(setwd(old))
  utils::zip(
    out,
    files = list.files(".", recursive = TRUE, all.files = TRUE),
    flags = "-r9Xq"
  )
  out
}

# width and height of a PNG, from its header
png_dim <- function(f){
  con <- file(f, "rb")
  on.exit(close(con))
  b <- as.integer(readBin(con, "raw", 24))
  c(
    w = sum(b[17:20] * 256^(3:0)),
    h = sum(b[21:24] * 256^(3:0))
  )
}

# a PNG at half size, each pixel the mean of a 2 x 2 block
half_png <- function(f, out){
  img <- png::readPNG(f)[, , 1:3]
  rows <- seq(1, 2 * floor(dim(img)[1] / 2), by = 2)
  cols <- seq(1, 2 * floor(dim(img)[2] / 2), by = 2)
  small <- (img[rows, cols, ] + img[rows + 1, cols, ] + img[rows, cols + 1, ] + img[rows + 1, cols + 1, ]) / 4
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  png::writePNG(small, out)
  out
}

text_box <- function(deck, lines, top, size, colour, height = 0.5, bold = FALSE){
  ph_with(
    deck,
    value = do.call(
      block_list,
      lapply(
        lines,
        function(l){
          fpar(
            ftext(
              l,
              fp_text(
                font.size = size,
                color = colour,
                bold = bold
              )
            )
          )
        }
      )
    ),
    location = ph_location(
      left = 0.4,
      top = top,
      width = slide_w - 0.8,
      height = height
    )
  )
}

image_slide <- function(deck, img, title, half = TRUE){
  deck <- add_slide(
    deck,
    layout = "Blank",
    master = "Office Theme"
  )
  deck <- text_box(
    deck,
    title,
    top = 0.12,
    size = 16,
    colour = "#222222"
  )
  if (half) {
    img <- half_png(
      img,
      file.path(tempdir(), "deck", basename(img))
    )
  }
  d <- png_dim(img)
  aspect <- d[["w"]] / d[["h"]]
  w <- min(slide_w - 0.3, 6.7 * aspect)
  h <- w / aspect
  ph_with(
    deck,
    external_img(img),
    location = ph_location(
      left = (slide_w - w) / 2,
      top = 0.7 + (6.75 - h) / 2,
      width = w,
      height = h
    )
  )
}


fam <- brand_families[[brand_recommended]]
cap <- brand_limits(tar_read(pred_lambda), "abundance")[2]
path <- function(...) file.path(brand_out_dir, ...)

template <- widescreen_template(file.path(tempdir(), "wide.pptx"))
deck <- read_pptx(template)

deck <- add_slide(deck, layout = "Blank", master = "Office Theme")
deck <- text_box(
  deck,
  "Map colours: one branded series",
  top = 1.6,
  size = 36,
  colour = "#222222",
  height = 0.9,
  bold = TRUE
)
deck <- text_box(
  deck,
  c(
    sprintf(
      "Recommended: %s. One paper (%s) and one ink (%s) shared by all three maps, with three sibling ramps between them: %s for probability of occurrence, %s for relative abundance, %s for uncertainty.",
      fam$label,
      fam$names[["paper"]],
      fam$names[["ink"]],
      fam$names[["prob"]],
      fam$names[["abundance"]],
      fam$names[["cv"]]
    ),
    "The siblings share their lightness at every point of the bar, so the maps read as one series; their middle tones turn apart, so side by side they are different. The labels say which map is which.",
    sprintf(
      "Zero is the paper colour: no separate grey. A thin ink outline keeps the continent visible where a projector washes the paper out. Probability on a square-root scale; abundance on a log scale from 0.001 to %s and above; CV 0 to 1 and above.",
      signif(cap, 2)
    ),
    "Two alternatives in the same pattern follow: Dusk (warm) and Lagoon (cool). Maps of the 2026-11-22 fit; deck made 3 December 2026."
  ),
  top = 2.7,
  size = 18,
  colour = "#444444",
  height = 4
)

deck <- image_slide(deck, path(sprintf("card_%s.png", brand_recommended)), sprintf("Recommended: %s", fam$label), half = FALSE)

for (sp in c("funestus", "coustani")) {
  deck <- image_slide(deck, path("triptychs", sprintf("triptych_%s_current.png", sp)), sprintf("An. %s now", sp))
  deck <- image_slide(deck, path("triptychs", sprintf("triptych_%s_%s.png", sp, brand_recommended)), sprintf("An. %s in %s", sp, fam$label))
}

for (g in brand_guides) {
  deck <- image_slide(
    deck,
    path("panels", sprintf("panel_%s_%s.png", g, brand_recommended)),
    sprintf("%s  |  %s", brand_map_names[[g]], fam$names[[g]])
  )
}

deck <- image_slide(deck, path("views", sprintf("bars_%s.png", brand_recommended)), sprintf("%s with colour blindness and desaturation", fam$label), half = FALSE)
for (sp in c("funestus", "coustani")) {
  deck <- image_slide(deck, path("views", sprintf("sheet_%s_%s.png", sp, brand_recommended)), sprintf("An. %s in %s: colour blindness and desaturation", sp, fam$label), half = FALSE)
}

deck <- image_slide(deck, path("same_data.png"), "The test of a series: one layer drawn in each family's three siblings", half = FALSE)
deck <- image_slide(deck, path("families.png"), "The three families", half = FALSE)

for (f in setdiff(names(brand_families), brand_recommended)) {
  deck <- image_slide(deck, path(sprintf("card_%s.png", f)), sprintf("Alternative: %s", brand_families[[f]]$label), half = FALSE)
  for (sp in c("funestus", "coustani")) {
    deck <- image_slide(deck, path("triptychs", sprintf("triptych_%s_%s.png", sp, f)), sprintf("An. %s in %s", sp, brand_families[[f]]$label))
  }
}

out <- path("brand_deck.pptx")
print(deck, target = out)
message(out, ": ", length(deck), " slides, ", round(file.size(out) / 1e6, 1), " MB")
