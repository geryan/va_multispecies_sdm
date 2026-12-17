Add the Iris colour series to idpalette: three sequential palettes, `iris_violet`, `iris_periwinkle` and `iris_mulberry`, with aliases, docs, tests and a README section. The code below was already written and checked against a clean clone of the default branch (`main`) at commit 43700f8 (`devtools::test()`: 19 pass; `devtools::check()`: 0 errors, 0 warnings, 0 notes). Apply it as written. If the repo has moved on since 43700f8, merge these changes in by hand rather than overwriting.

Background: Iris is three sequential ramps of 25 stops, built in OKLCH for Vector Atlas maps: violet for probability of occurrence, periwinkle for relative abundance, mulberry for uncertainty (CV). All three start at the same light "paper" (Papyrus `#F5E2C4`) and end at the same near-black "ink" (Midnight `#120E2D`). They have the same lightness at every point and differ only in hue through the middle, so they read as one series. Zero should be drawn in the paper (stop 1), not a separate grey.

One behaviour change is needed. `idpalette()` currently returns the first `n` colours when `n <= length(pal)`. For a 25-stop light-to-dark ramp, `iris_violet(5)` would then give five near-white colours. So sequential palettes are always resampled from end to end with `colorRampPalette()`. With `n = 25` this returns the stops exactly, and `iris_violet(5)` gives paper, 25%, 50%, 75%, ink: `#F5E2C4 #D88DC9 #8B59AE #462D7C #120E2D`. All other palettes behave as before.

## 1. `R/idpal.R`

In the roxygen `@details`, add this paragraph after the `"thekids"` paragraph (the one ending "diverging colour schemes (duh)"), before the "NB:" paragraph:

```r
#' `"iris_violet"`, `"iris_periwinkle"`, and `"iris_mulberry"` are the Iris
#' series: three sequential ramps of 25 stops for maps of one quantity, from a
#' shared light "paper" (Papyrus, `"#F5E2C4"`) to a shared near-black "ink"
#' (Midnight, `"#120E2D"`). All three follow the same route of lightness and
#' colourfulness (in OKLCH) and differ only in hue through the middle of the
#' ramp, so they read as one series and are subtly different side by side.
#' Lightness falls steadily along each, so values read in order in greyscale
#' too, where the three look nearly the same. Made for the Vector Atlas maps:
#' violet for probability of occurrence, periwinkle for relative abundance,
#' mulberry for uncertainty. Use the paper (the first stop) for zero, rather
#' than a separate grey.
#'
```

Add `"iris_violet"`, `"iris_periwinkle"`, `"iris_mulberry"` to the end of the `p = c(...)` choices, and add these to the end of the `switch()`:

```r
    iris_violet = c(
      "#F5E2C4", "#FCD0BA", "#FDBFBE", "#F6B0C2", "#EDA4C5",
      "#E398C6", "#D88DC9", "#CD81CA", "#C276C9", "#B56DC7",
      "#A766C0", "#9860B7", "#8B59AE", "#7E52A7", "#724A9F",
      "#674397", "#5B3B90", "#513487", "#462D7C", "#3C2770",
      "#322263", "#291C56", "#211848", "#19133A", "#120E2D"
    ),
    iris_periwinkle = c(
      "#F5E2C4", "#FFCDC6", "#F3BFDD", "#E1B5E8", "#D2ACEA",
      "#C4A2EA", "#B399EC", "#A390EC", "#9387EA", "#837FE5",
      "#7478DB", "#6671CE", "#5A6BC2", "#4C63B7", "#3E5CAE",
      "#2F54A3", "#234C9A", "#1C438F", "#1B3A83", "#1B3275",
      "#1B2968", "#1A2259", "#191A4A", "#16143B", "#120E2D"
    ),
    iris_mulberry = c(
      "#F5E2C4", "#F6D4B2", "#F7C5A5", "#F7B59E", "#F5A59C",
      "#F0979C", "#EA899C", "#E37B9A", "#DB6E98", "#D16396",
      "#C45B92", "#B5558D", "#A74E88", "#9B4682", "#903E7C",
      "#853676", "#792E71", "#6C276D", "#5E2268", "#4F1F61",
      "#411B5A", "#341850", "#281545", "#1C1239", "#120E2D"
    )
```

(This needs a comma after the existing `thekids_diverging = c(...)` line.)

## 2. `R/idpalette.R`

In the `idpalette()` roxygen block, add this paragraph after the `@return` paragraph and before `@export`:

```r
#' For most palettes, `n` up to the palette's length takes its first `n`
#' colours, and more are interpolated. The sequential Iris palettes are always
#' resampled evenly from first to last stop, so any `n` spans the whole ramp.
#'
```

Replace the body of `idpalette()` (from `pal <- idpal(p)` to the closing brace) with the version below, and put the `id_sequential` vector straight after the function (internal, not exported):

```r
  pal <- idpal(p)

  if (is.null(n)) {
    n <- length(pal)
  }

  if (p %in% id_sequential) {
    # a sequential ramp is resampled from end to end, so a few colours still
    # span light to dark rather than taking the first few stops
    idp <- grDevices::colorRampPalette(pal)(n)
  } else if (n <= length(pal)) {
    idp <- pal[1:n]
  } else {
    idp <- grDevices::colorRampPalette(pal)(n)
  }

  if (rev) {
    idp <- rev(idp)
  }

  structure(
    idp,
    class = "idpalette",
    name = p
  )

}

# palettes that are ramps from light to dark: see ?idpal
id_sequential <- c(
  "iris_violet",
  "iris_periwinkle",
  "iris_mulberry"
)
```

## 3. New file `R/iris.R`

```r
#' @title Iris palettes
#' @description
#' The Iris series: three sequential ramps that share a light "paper" and a
#' near-black "ink" and differ in hue through the middle. Aliases for
#' `idpalette(p = "iris_violet", n, rev)`, `idpalette(p = "iris_periwinkle",
#' n, rev)` and `idpalette(p = "iris_mulberry", n, rev)`. See `?idpal` for
#' details.
#'
#' @param n `numeric`. How many colours? Any `n` is resampled evenly from the
#'   paper to the ink; the default gives all 25 stops.
#' @param rev `logical` Reverse the colour order?
#'
#' @return `idpalette` class object of hex colours length `n`.
#' The `idpalette` class has a print method that will plot the colours in the
#' object, but it is underneath that a `character` string of length `n` and can
#' be otherwise treated as such.
#'
#' @name iris_palettes
#'
#' @examples
#' iris_violet(5)
#' iris_periwinkle(5)
#' iris_mulberry(5)
#'
#' library(ggplot2)
#'
#' ggplot(
#'   faithfuld,
#'   aes(waiting, eruptions)
#' ) +
#'   geom_raster(
#'     aes(fill = density)
#'   ) +
#'   scale_id_continuous(
#'     cols = iris_violet()
#'   )
NULL

#' @rdname iris_palettes
#' @export
iris_violet <- function(
    n = NULL,
    rev = FALSE
){
  idpalette(
    p = "iris_violet",
    n = n,
    rev = rev
  )
}

#' @rdname iris_palettes
#' @export
iris_periwinkle <- function(
    n = NULL,
    rev = FALSE
){
  idpalette(
    p = "iris_periwinkle",
    n = n,
    rev = rev
  )
}

#' @rdname iris_palettes
#' @export
iris_mulberry <- function(
    n = NULL,
    rev = FALSE
){
  idpalette(
    p = "iris_mulberry",
    n = n,
    rev = rev
  )
}
```

## 4. Append to `tests/testthat/test-idpalette.R`

```r

test_that(
  "iris aliases work",
  {
    expect_equal(
      idpalette("iris_violet"),
      iris_violet()
    )

    expect_equal(
      idpalette("iris_periwinkle"),
      iris_periwinkle()
    )

    expect_equal(
      idpalette("iris_mulberry"),
      iris_mulberry()
    )
  }
)

test_that(
  "iris palettes share the paper and the ink",
  {
    iris_all <- list(
      iris_violet(),
      iris_periwinkle(),
      iris_mulberry()
    )

    for (pal in iris_all) {
      expect_length(
        pal,
        25
      )

      expect_equal(
        toupper(pal[c(1, 25)]),
        c("#F5E2C4", "#120E2D")
      )
    }
  }
)

test_that(
  "iris palettes resample the whole ramp",
  {
    expect_equal(
      toupper(as.character(iris_violet(5))),
      c("#F5E2C4", "#D88DC9", "#8B59AE", "#462D7C", "#120E2D")
    )

    expect_equal(
      toupper(as.character(iris_violet(25))),
      idpal("iris_violet")
    )

    expect_equal(
      as.character(
        iris_mulberry(
          7,
          rev = TRUE
        )
      ),
      rev(iris_mulberry(7))
    )
  }
)

test_that(
  "other palettes still take their first n colours",
  {
    expect_equal(
      as.character(idem(3)),
      idpal("idem")[1:3]
    )
  }
)
```

## 5. `README.Rmd`

Under "### Palettes", replace

```
For a palette of `n` colours, call: `idem(n)`,`iddu(n)`, `acefa(n)`, or
`thekids(n)`
```

with

```
For a palette of `n` colours, call: `idem(n)`,`iddu(n)`, `acefa(n)`,
`thekids(n)`, or one of the sequential Iris ramps: `iris_violet(n)`,
`iris_periwinkle(n)`, or `iris_mulberry(n)`
```

Under "## Palettes", after the `idpalette("thekids_diverging")` chunk, add:

````
### Iris

Three sequential ramps for maps of one quantity each, from a shared light
"paper" to a shared near-black "ink". They follow the same route of lightness
and differ in hue through the middle, so they read as one series. Draw zero in
the paper (the first stop), not a separate grey. See `?idpal` for details.

```{r}
iris_violet()  # alias for idpalette("iris_violet")
```

```{r}
iris_periwinkle()  # alias for idpalette("iris_periwinkle")
```

```{r}
iris_mulberry()  # alias for idpalette("iris_mulberry")
```

Any number of colours spans the whole ramp:

```{r}
iris_violet(5)
```
````

## 6. `DESCRIPTION`

Bump `Version: 2.0.0` to `Version: 2.1.0`. Leave the Title as it is unless I ask.

## 7. Then

1. Run `devtools::document()`. This regenerates `NAMESPACE` (adding exports for `iris_violet`, `iris_periwinkle`, `iris_mulberry`) and `man/` (updating `idpal.Rd` and `idpalette.Rd`, and adding `iris_palettes.Rd`). Don't hand-edit those files.
2. Run `devtools::test()`: expect 19 passes, no failures.
3. Run `devtools::check(manual = FALSE)`: expect 0 errors, 0 warnings, 0 notes.
4. Re-knit the README with `devtools::build_readme()` so `README.md` and the `man/figures/README-*` images match. Its last chunk needs `sdmtools` and `terra`. If those aren't installed, don't install them: tell me, and leave `README.md` for me to knit.
5. Show me the diff. Don't commit or push unless I ask.
