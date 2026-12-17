#' Bind atlas pages into one PDF with a clickable table of contents
#'
#' Writes a LaTeX document with one page per map file and compiles it with
#' xelatex (TinyTeX). hyperref makes the table of contents and cross-references
#' clickable and fills the PDF's bookmark sidebar; every page footer links back
#' to the contents.
#'
#' The cover carries the Vector Atlas logo, the title and, prominently, how to
#' cite the atlas. Every later page has a footer with the logo, the same
#' citations in small type, the link to the contents and the page number. In a
#' country atlas, every page of a country's section also has the country's
#' name in the header, top right ("Africa" in the continental section; since
#' 2026-12-08). The
#' logo is a PDF converted from data/vector-atlas-logo.svg
#' (`rsvg-convert -f pdf`): xelatex can't include an SVG, and a vector PDF
#' (6 KB) is smaller than the PNG (104 KB). It is embedded once and reused on
#' every page.
#'
#' The structure is read from the page file names, as written by
#' render_species_pages() and make_country_pages():
#'
#' - type "species": `<species>__<layer>.pdf`. One section per species, one
#'   subsection per map; the printed contents list both levels
#' - type "country": `<ISO3>__<species>__<layer>.pdf`, `<ISO3>__traveltime.pdf`
#'   and `<ISO3>__nodata.pdf`. One section per country, opening with a
#'   clickable index of its species; a subsection per species (and one for
#'   travel time) with a subsubsection per map. The printed contents list
#'   countries only -- all three levels would run to ~20 pages -- while the
#'   bookmark sidebar holds all three
#'
#' A country atlas can open with a continental section, "Africa", ahead of the
#' countries and built the same way: an index, a subsection per species with a
#' subsubsection per map, and travel time. Its pages are the species atlas
#' pages, `<species>__<layer>.pdf` (render_species_atlas_pages()), plus
#' optionally one travel-time page (make_traveltime_page()).
#'
#' @param pages paths of the page files, PDF
#' @param file path of the atlas to write
#' @param type "species" or "country"
#' @param title,subtitle for the title page
#' @param countries for type "country": tibble with `iso3` and `country`, in
#'   the order the countries should appear
#' @param continental_pages for type "country": optional paths of continental
#'   species pages, named `<species>__<layer>.pdf`, for a section ahead of the
#'   countries
#' @param continental_traveltime for type "country": optional path of a
#'   continental travel-time page, ending that section
#' @param toc_depth levels in the printed contents: by default 2 for type
#'   "species" and 1 for type "country". A one-country atlas wants 2, so its
#'   contents list the species
#' @param logo path of the logo for the cover and footers, PDF (or PNG)
#' @param citations how to cite the atlas, one string per citation, written
#'   as LaTeX so the links can be clickable
#' @return `file`
#' @author geryan
#' @export
make_atlas_pdf <- function(
    pages,
    file,
    type = c("species", "country"),
    title = "Anopheles atlas",
    subtitle = NULL,
    countries = NULL,
    continental_pages = NULL,
    continental_traveltime = NULL,
    toc_depth = NULL,
    logo = "data/vector-atlas-logo.pdf",
    citations = c(
      paste(
        "Vector Atlas (2026) Vector Atlas,",
        "\\href{https://www.vectoratlas.icipe.org}{www.vectoratlas.icipe.org}"
      ),
      paste(
        "Ryan GE, Sinka M, Golding N (2026) Vector Atlas Species Abundance and",
        "Distribution Maps, Figshare, \\url{https://doi.org/10.26188/34044441}"
      )
    )
){

  type <- match.arg(type)

  if (is.null(toc_depth)) {
    toc_depth <- if (type == "species") 2 else 1
  }

  if (type == "species" &&
      !(is.null(continental_pages) && is.null(continental_traveltime))) {
    stop(
      "make_atlas_pdf(): continental pages are for type = \"country\" only",
      call. = FALSE
    )
  }

  pages <- normalizePath(pages)

  if (!is.null(continental_pages)) {
    continental_pages <- normalizePath(continental_pages)
  }

  if (!is.null(continental_traveltime)) {
    continental_traveltime <- normalizePath(continental_traveltime)
  }

  logo <- normalizePath(
    logo,
    mustWork = TRUE
  )

  if (any(grepl(" ", c(pages, continental_pages, continental_traveltime, logo)))) {
    stop(
      "make_atlas_pdf(): page and logo paths must not contain spaces",
      call. = FALSE
    )
  }

  layer_title <- c(
    abundance = "Relative abundance",
    distribution = "Probability of occurrence",
    cv = "Uncertainty: CV of the probability of occurrence",
    points = "Probability of occurrence, with survey records"
  )

  layer_order <- names(layer_title)

  parts <- strsplit(
    tools::file_path_sans_ext(basename(pages)),
    "__",
    fixed = TRUE
  )

  species_heading <- function(sp){
    sprintf(
      "\\texorpdfstring{\\textit{An. %s}}{An. %s}",
      sp,
      sp
    )
  }

  image <- function(path){
    c(
      "\\begin{center}",
      sprintf(
        "\\includegraphics[width=\\linewidth,height=0.82\\textheight,keepaspectratio]{%s}",
        path
      ),
      "\\end{center}",
      "\\clearpage"
    )
  }

  # one country, or the continent, in the country atlas: a section opening
  # with a clickable index (or the no-data page), a subsection per species
  # with a subsubsection per map, then travel time. `label` prefixes every
  # cross-reference, so it must be unique across sections
  area_section <- function(
      name,
      label,
      intro,
      sp_tab,
      traveltime = character(0),
      nodata = character(0)
  ){

    spp <- unique(sp_tab$species)

    index <- c(
      sprintf(
        "\\noindent %s",
        intro
      ),
      "\\begin{itemize}",
      sprintf(
        "\\item \\hyperref[%s-%s]{\\textit{An. %s}}",
        label,
        spp,
        spp
      ),
      if (length(traveltime)) {
        sprintf(
          "\\item \\hyperref[%s-traveltime]{Travel time from research facilities}",
          label
        )
      },
      "\\end{itemize}",
      "\\clearpage"
    )

    c(
      # the running header. Every section starts on a fresh page (the pages
      # before end in \clearpage), so the name is set before that page is
      # shipped out
      sprintf(
        "\\renewcommand{\\areaname}{%s}",
        name
      ),
      sprintf(
        "\\section{%s}\\label{%s}",
        name,
        label
      ),
      if (length(nodata)) image(nodata) else index,
      unlist(
        lapply(
          spp,
          function(sp){
            s <- sp_tab[sp_tab$species == sp, ]
            s <- s[order(match(s$layer, layer_order)), ]
            c(
              sprintf(
                "\\subsection{%s}\\label{%s-%s}",
                species_heading(sp),
                label,
                sp
              ),
              unlist(
                lapply(
                  seq_len(nrow(s)),
                  function(i){
                    c(
                      sprintf(
                        "\\subsubsection{%s}",
                        layer_title[[s$layer[i]]]
                      ),
                      image(s$path[i])
                    )
                  }
                )
              )
            )
          }
        )
      ),
      if (length(traveltime)) {
        c(
          sprintf(
            "\\subsection{Travel time from research facilities}\\label{%s-traveltime}",
            label
          ),
          image(traveltime)
        )
      }
    )

  }

  body <- if (type == "species") {

    tab <- data.frame(
      path = pages,
      species = vapply(parts, `[`, "", 1),
      layer = vapply(parts, `[`, "", 2)
    )

    check_layers(tab$layer, layer_order)

    unlist(
      lapply(
        unique(tab$species),
        function(sp){
          sp_tab <- tab[tab$species == sp, ]
          sp_tab <- sp_tab[order(match(sp_tab$layer, layer_order)), ]
          c(
            sprintf(
              "\\section{%s}\\label{%s}",
              species_heading(sp),
              sp
            ),
            unlist(
              lapply(
                seq_len(nrow(sp_tab)),
                function(i){
                  c(
                    sprintf(
                      "\\subsection{%s}",
                      layer_title[[sp_tab$layer[i]]]
                    ),
                    image(sp_tab$path[i])
                  )
                }
              )
            )
          )
        }
      )
    )

  } else {

    if (is.null(countries)) {
      stop(
        "make_atlas_pdf(): type = \"country\" needs `countries`",
        call. = FALSE
      )
    }

    tab <- data.frame(
      path = pages,
      iso3 = vapply(parts, `[`, "", 1),
      # the second part is the species, or "traveltime" / "nodata"
      species = vapply(parts, `[`, "", 2),
      layer = vapply(parts, function(p) if (length(p) == 3) p[3] else NA_character_, "")
    )

    check_layers(tab$layer[!is.na(tab$layer)], layer_order)

    unknown <- setdiff(tab$iso3, countries$iso3)

    if (length(unknown)) {
      stop(
        sprintf(
          "make_atlas_pdf(): pages for countries not in `countries`: %s",
          paste(unknown, collapse = ", ")
        ),
        call. = FALSE
      )
    }

    continental <- if (is.null(continental_pages)) {
      NULL
    } else {

      cparts <- strsplit(
        tools::file_path_sans_ext(basename(continental_pages)),
        "__",
        fixed = TRUE
      )

      if (any(lengths(cparts) != 2)) {
        stop(
          "make_atlas_pdf(): continental pages must be named <species>__<layer>.pdf",
          call. = FALSE
        )
      }

      ctab <- data.frame(
        path = continental_pages,
        species = vapply(cparts, `[`, "", 1),
        layer = vapply(cparts, `[`, "", 2)
      )

      check_layers(ctab$layer, layer_order)

      area_section(
        name = "Africa",
        label = "africa",
        intro = paste(
          "Maps for the whole continent, on continental colour scales.",
          "Each country's maps further on use colour scales set for that",
          "country."
        ),
        sp_tab = ctab,
        traveltime = if (is.null(continental_traveltime)) {
          character(0)
        } else {
          continental_traveltime
        }
      )

    }

    c(
      continental,
      unlist(
        lapply(
          intersect(countries$iso3, tab$iso3),
          function(iso){

            ct <- tab[tab$iso3 == iso, ]

            area_section(
              name = tex_escape(countries$country[countries$iso3 == iso]),
              label = iso,
              intro = "Maps for this country:",
              sp_tab = ct[!is.na(ct$layer), ],
              traveltime = ct$path[ct$species == "traveltime"],
              nodata = ct$path[ct$species == "nodata"]
            )

          }
        )
      )
    )

  }

  # each citation its own paragraph, wrapped lines indented under the first
  cite_paragraphs <- sprintf(
    "\\hangindent=1.5em\\hangafter=1 %s\\par",
    citations
  )

  doc <- c(
    "\\documentclass[a4paper,11pt]{article}",
    # the footer is two lines beside the logo, so the bottom margin is deeper
    # than the others
    "\\usepackage[margin=1.5cm,bottom=2.6cm,footskip=1.8cm,headheight=16pt,headsep=4mm]{geometry}",
    "\\usepackage{fontspec}",
    "\\usepackage{graphicx}",
    "\\usepackage{xcolor}",
    "\\usepackage{fancyhdr}",
    "\\usepackage[colorlinks=true,linkcolor=blue!50!black,urlcolor=blue!50!black,bookmarksdepth=3]{hyperref}",
    "\\usepackage{bookmark}",
    "\\urlstyle{same}",
    "\\definecolor{vagreen}{HTML}{038543}",
    "\\setcounter{secnumdepth}{0}",
    sprintf(
      "\\setcounter{tocdepth}{%d}",
      toc_depth
    ),
    "\\newsavebox{\\footerlogo}",
    "\\pagestyle{fancy}",
    "\\fancyhf{}",
    "\\renewcommand{\\headrulewidth}{0pt}",
    # the country (or continent) of the section, set by area_section(); empty
    # on the contents pages and in the species atlas
    "\\newcommand{\\areaname}{}",
    "\\fancyhead[R]{\\large\\bfseries\\areaname}",
    # logo | citations | contents link and page number
    "\\fancyfoot[C]{%",
    "\\parbox[c]{\\textwidth}{%",
    "\\usebox{\\footerlogo}\\hspace{4mm}%",
    "\\parbox[c]{\\dimexpr\\textwidth-\\wd\\footerlogo-4mm-20mm\\relax}{\\scriptsize\\raggedright",
    cite_paragraphs,
    "}\\hfill",
    "\\parbox[c]{16mm}{\\footnotesize\\raggedleft\\hyperlink{contents}{Contents}\\\\\\thepage}%",
    "}%",
    "}",
    "\\begin{document}",
    sprintf(
      "\\sbox{\\footerlogo}{\\includegraphics[height=7mm]{%s}}",
      logo
    ),
    # cover: logo, title, and how to cite
    "\\thispagestyle{empty}",
    "\\begin{center}",
    "\\vspace*{1.5cm}",
    sprintf(
      "\\includegraphics[width=0.7\\textwidth]{%s}\\par",
      logo
    ),
    "\\vspace{3cm}",
    sprintf(
      "{\\huge\\bfseries %s\\par}",
      tex_escape(title)
    ),
    "\\vspace{1cm}",
    if (!is.null(subtitle)) {
      sprintf(
        "{\\large %s\\par}",
        tex_escape(subtitle)
      )
    },
    "\\end{center}",
    "\\vfill",
    "\\noindent{\\color{vagreen}\\rule{\\textwidth}{1.5pt}}\\par",
    "\\vspace{4mm}",
    "\\noindent{\\Large\\bfseries Please cite as\\par}",
    "\\vspace{3mm}",
    "{\\large\\raggedright\\parskip=3mm",
    cite_paragraphs,
    "}",
    "\\vspace{2mm}",
    "\\noindent{\\color{vagreen}\\rule{\\textwidth}{1.5pt}}\\par",
    "\\vspace*{1cm}",
    "\\clearpage",
    "\\hypertarget{contents}{}",
    "\\tableofcontents",
    "\\clearpage",
    body,
    "\\end{document}"
  )

  build <- tempfile("atlas_build_")

  dir.create(build)

  tex <- file.path(
    build,
    "atlas.tex"
  )

  con <- file(
    tex,
    open = "w",
    encoding = "UTF-8"
  )

  writeLines(
    doc,
    con
  )

  close(con)

  # TeX's string pool (default 6,250,000 characters) fills with the page
  # files' names and the hyperlink targets: the 55-country atlas (~4,100
  # pages) overflowed it ("TeX capacity exceeded, sorry [pool size]"),
  # 2026-12-09. xelatex reads the size from the environment
  old_pool <- Sys.getenv(
    "pool_size",
    unset = NA
  )

  Sys.setenv(
    pool_size = "20000000"
  )

  # compile in the build folder, so the PDF and log land there, not in the
  # working directory (a failed run left them in the project root)
  owd <- setwd(build)

  pdf <- tryCatch(
    tinytex::xelatex("atlas.tex"),
    finally = {
      setwd(owd)
      if (is.na(old_pool)) {
        Sys.unsetenv("pool_size")
      } else {
        Sys.setenv(
          pool_size = old_pool
        )
      }
    }
  )

  pdf <- file.path(
    build,
    basename(pdf)
  )

  dir.create(
    dirname(file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  file.copy(
    pdf,
    file,
    overwrite = TRUE
  )

  unlink(
    build,
    recursive = TRUE
  )

  file

}

check_layers <- function(layers, layer_order){

  unknown <- setdiff(layers, layer_order)

  if (length(unknown)) {
    stop(
      sprintf(
        "make_atlas_pdf(): unrecognised page layer(s): %s",
        paste(unknown, collapse = ", ")
      ),
      call. = FALSE
    )
  }

}

# escape the characters LaTeX treats specially in plain text
tex_escape <- function(x){
  gsub(
    "([&%$#_{}])",
    "\\\\\\1",
    x
  )
}
