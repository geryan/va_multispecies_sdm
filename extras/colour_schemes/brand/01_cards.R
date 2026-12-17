# Swatch cards, colour stops and checks for the branded families. Run from the
# project root:
#   Rscript extras/colour_schemes/brand/01_cards.R
# Writes to brand_out_dir:
# - card_<family>.png: the family as a swatch card: paper, ink, and each
#   sibling's bar with five named stops
# - families.png: the three families' bars together
# - brand_colours.csv: 25 stops per sibling, paper to ink
# - checks.csv: the numbers behind the design (README, "Checks")
# ~1 min, most of it reading the rasters.

source("extras/colour_schemes/brand/brand.R")

dir.create(
  brand_out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ---- stops ------------------------------------------------------------------

stops <- bind_rows(
  lapply(
    names(brand_families),
    function(f){
      bind_rows(
        lapply(
          brand_guides,
          function(g){
            tibble(
              family = f,
              guide = g,
              name = brand_families[[f]]$names[[g]],
              stop = 1:25,
              hex = brand_ramp(f, g)
            )
          }
        )
      )
    }
  )
)

write.csv(
  stops,
  file.path(brand_out_dir, "brand_colours.csv"),
  row.names = FALSE
)

# ---- cards ------------------------------------------------------------------

text_ink <- function(hex){
  ifelse(
    cs_oklch(hex)[, "l"] > 0.6,
    "#222222",
    "white"
  )
}

card <- function(family){
  f <- brand_families[[family]]
  n <- 201
  bars <- bind_rows(
    lapply(
      seq_along(brand_guides),
      function(i){
        g <- brand_guides[i]
        tibble(
          guide = g,
          y = 4 - i,
          x = seq(0, 1, length.out = n),
          hex = brand_ramp(family, g, n = n)
        )
      }
    )
  )
  chip_at <- c(0, 0.25, 0.5, 0.75, 1)
  chips <- bars |>
    group_by(guide, y) |>
    reframe(
      x = chip_at,
      hex = hex[1 + round(chip_at * (n - 1))]
    )
  labels <- tibble(
    y = 3:1,
    label = paste0(
      f$names[brand_guides],
      "  ·  ",
      brand_map_names[brand_guides]
    )
  )
  ends <- tibble(
    x = c(0, 1),
    hex = c(bars$hex[1], utils::tail(bars$hex, 1)),
    label = c(
      paste(f$names[["paper"]], bars$hex[1]),
      paste(f$names[["ink"]], utils::tail(bars$hex, 1))
    )
  )
  ggplot() +
    geom_tile(
      data = bars,
      aes(x, y + 0.12, fill = hex),
      width = 1 / (n - 1) + 1e-4,
      height = 0.32
    ) +
    geom_tile(
      data = chips,
      aes(x, y - 0.22, fill = hex),
      width = 0.16,
      height = 0.22,
      colour = "white",
      linewidth = 1
    ) +
    geom_text(
      data = chips,
      aes(x, y - 0.22, label = hex, colour = text_ink(hex)),
      size = 3
    ) +
    geom_text(
      data = labels,
      aes(-0.08, y + 0.38, label = label),
      hjust = 0,
      size = 4.2,
      fontface = "bold",
      colour = "#222222"
    ) +
    geom_point(
      data = ends,
      aes(x, 3.95, fill = hex),
      shape = 21,
      size = 9,
      colour = "#999999"
    ) +
    geom_text(
      data = ends,
      aes(x + c(0.035, -0.035), 3.95, label = label),
      hjust = c(0, 1),
      size = 3.6,
      colour = "#222222"
    ) +
    scale_fill_identity() +
    scale_colour_identity() +
    coord_cartesian(
      xlim = c(-0.1, 1.1),
      ylim = c(0.6, 4.2),
      expand = FALSE
    ) +
    labs(
      title = f$label,
      subtitle = paste0(
        "One paper, one ink, three siblings: ",
        f$about,
        ".\nZero is the paper; the labels say which map is which."
      )
    ) +
    theme_void() +
    theme(
      plot.title = element_text(size = 22, face = "bold", colour = "#222222"),
      plot.subtitle = element_text(size = 11, colour = "#444444"),
      plot.margin = margin(15, 15, 15, 15),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

for (f in names(brand_families)) {
  ggsave(
    file.path(brand_out_dir, sprintf("card_%s.png", f)),
    card(f),
    width = 11,
    height = 6.2,
    dpi = 200,
    bg = "white"
  )
}

bars_all <- bind_rows(
  lapply(
    names(brand_families),
    function(f){
      bind_rows(
        lapply(
          brand_guides,
          function(g){
            tibble(
              family = brand_families[[f]]$label,
              sibling = brand_families[[f]]$names[[g]],
              guide = g,
              x = seq(0, 1, length.out = 201),
              hex = brand_ramp(f, g, n = 201)
            )
          }
        )
      )
    }
  )
) |>
  mutate(
    family = factor(family, sapply(brand_families, `[[`, "label")),
    sibling = factor(sibling, rev(unique(sibling)))
  )

p <- ggplot(bars_all, aes(x, sibling, fill = hex)) +
  geom_tile(height = 0.85) +
  scale_fill_identity() +
  facet_wrap(~family, ncol = 1, scales = "free_y") +
  scale_x_continuous(
    breaks = c(0, 1),
    labels = c("zero", "highest")
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    strip.text = element_text(hjust = 0, face = "bold", size = 14),
    plot.background = element_rect(fill = "white", colour = NA)
  )

ggsave(
  file.path(brand_out_dir, "families.png"),
  p,
  width = 11,
  height = 7,
  dpi = 200,
  bg = "white"
)

# ---- checks -----------------------------------------------------------------

r <- list(
  prob = tar_read(pred_p),
  abundance = tar_read(pred_lambda),
  cv = tar_read(pred_cv)
)
limits <- lapply(
  setNames(brand_guides, brand_guides),
  function(g){
    brand_limits(r[[g]], g)
  }
)

# where the non-zero cells of all species sit on each bar
bar_pos <- function(x, g){
  lim <- limits[[g]]
  f <- switch(
    brand_transform[[g]],
    sqrt = sqrt,
    log10 = log10,
    identity = identity
  )
  x <- pmin(pmax(x, lim[1]), lim[2])
  (f(x) - f(lim[1])) / (f(lim[2]) - f(lim[1]))
}
set.seed(20261203)
pos <- lapply(
  setNames(brand_guides, brand_guides),
  function(g){
    v <- terra::values(r[[g]])
    v <- v[!is.na(v) & v > 0]
    bar_pos(sample(v, 1e5), g)
  }
)

at <- function(ramp, x){
  ramp[1 + round(x * (length(ramp) - 1))]
}
projector <- function(hex){
  farver::encode_colour(
    pmin(pmax(cs_projector_rgb(farver::decode_colour(hex) / 255), 0), 1) * 255
  )
}

checks <- bind_rows(
  lapply(
    names(brand_families),
    function(f){
      R <- lapply(
        setNames(brand_guides, brand_guides),
        function(g){
          brand_ramp(f, g, n = 201)
        }
      )
      per_ramp <- bind_rows(
        lapply(
          brand_guides,
          function(g){
            lab <- farver::convert_colour(
              farver::decode_colour(R[[g]]),
              "rgb",
              "oklab"
            )
            step <- sqrt(rowSums(diff(lab)^2)) * 100
            twentieths <- tapply(step, cut(seq_along(step), 20), sum)
            # a low value: probability 0.01, abundance 0.01, CV 0.1
            low <- at(R[[g]], bar_pos(c(prob = 0.01, abundance = 0.01, cv = 0.1)[[g]], g))
            tibble(
              family = f,
              measure = c(
                "colour change along the bar",
                "weakest twentieth of the bar",
                "strongest twentieth of the bar",
                "low value vs paper",
                "low value vs paper, projector"
              ),
              guide = g,
              value = c(
                sum(step),
                min(twentieths),
                max(twentieths),
                cs_de(low, R[[g]][1]),
                cs_de(projector(low), projector(R[[g]][1]))
              )
            )
          }
        )
      )
      pairs <- list(
        c("prob", "abundance"),
        c("prob", "cv"),
        c("abundance", "cv")
      )
      siblings <- bind_rows(
        lapply(
          pairs,
          function(k){
            x <- c(pos[[k[1]]], pos[[k[2]]])
            tibble(
              family = f,
              measure = "siblings apart where cells sit (median)",
              guide = paste(k, collapse = " vs "),
              value = median(cs_de(at(R[[k[1]]], x), at(R[[k[2]]], x)))
            )
          }
        )
      )
      paper <- tibble(
        family = f,
        measure = c("paper vs white", "paper vs white, projector"),
        guide = "all",
        value = c(
          cs_de(R$prob[1], "#FFFFFF"),
          cs_de(projector(R$prob[1]), projector("#FFFFFF"))
        )
      )
      bind_rows(per_ramp, siblings, paper)
    }
  )
) |>
  mutate(value = round(value, 1))

write.csv(
  checks,
  file.path(brand_out_dir, "checks.csv"),
  row.names = FALSE
)

print(
  checks |>
    tidyr::pivot_wider(names_from = family, values_from = value),
  n = Inf
)
cat(
  "abundance log scale:",
  limits$abundance,
  "| bar position quartiles (prob, abundance, cv):\n"
)
print(sapply(pos, quantile, c(0.25, 0.5, 0.75)) |> round(2))
