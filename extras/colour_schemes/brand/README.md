# A branded colour series for the probability, abundance and CV maps (2026-12-03)

**Status: in the pipeline (2026-12-08).** Iris is now the pipeline's map colours, taken from the idpalette package (`iris_violet()`, `iris_periwinkle()`, `iris_mulberry()`), not from `brand_colours.csv`. Probability is on a square-root scale. **Abundance stays capped linear (0 to ≥5)**: the user's call on 2026-12-08, which overrides the square root of 2026-12-03 below. CV is linear. What the pipeline does is in `agent_notes/outputs.md` ("Map colours: Iris") and `agent_notes/maps.md` (north of the Sahara). The scripts here are the design record; they still use their own copies of the colours.

The brief: three maps that are immediately recognisable as one series, and subtly different when shown side by side. Labels say which map is which; the colours only have to belong together. Telling values apart for normal vision still matters; colour-blind readability is secondary. Two map changes came with it:

- zero cells take the lowest colour of the ramp, not a separate grey;
- abundance on a log scale with a capped top, so low values get more of the bar.

This replaces the families of 2026-12-02 (`../README.md`), which were chosen on colour-difference scores and did not read as one set. Nothing in the pipeline has changed; outputs are in `outputs/figures/colour_schemes/20261203_brand/` (git-ignored).

## The pick: Iris

![Iris swatch card](../../../outputs/figures/colour_schemes/20261203_brand/card_iris.png)

One **paper** (Papyrus, `#F5E2C4`) and one **ink** (Midnight, `#120E2D`) are shared by all three maps. Between them run three sibling ramps. Periwinkle is for abundance and Mulberry for CV, as chosen on 2026-12-03; the first version had them the other way round.

| Sibling | Map | 25% | 50% | 75% |
|---|---|---|---|---|
| Iris Violet | Probability of occurrence | `#D88DC9` | `#8B59AE` | `#462D7C` |
| Iris Periwinkle | Relative abundance | `#B399EC` | `#5A6BC2` | `#1B3A83` |
| Iris Mulberry | Uncertainty (CV) | `#EA899C` | `#A74E88` | `#5E2268` |

All 25 stops of every ramp are in `brand_colours.csv`.

How the series is built:

- **One spine.** All three ramps follow the same route of lightness and colourfulness (OKLCH) from paper to ink. So at any point of the bar the three maps have the same lightness, and in greyscale they look nearly the same.
- **Siblings.** Each sibling turns the spine's hue by a fixed amount (Violet 0°, Periwinkle −36°, Mulberry +34°). The turn is held across the body of the bar and eased to nothing at the paper and the ink, so the ends are shared exactly.
- **Why Iris.** Dusk and Lagoon (below) score as well on every check, so the choice is about the brand. Iris carries on the purple and navy of the current maps, and it doesn't read as a stock palette (Dusk looks like magma or inferno).

## The map rules

- **Zero is the paper.** Masked and zero cells are drawn in the lowest colour, so there is no separate grey band at the edge of a range. On the log abundance scale everything below 0.001 is drawn as zero too.
- **A thin ink outline round the land.** This is my addition, not part of the request. The paper is 9.1 dE from white on screen but only 4.3 on a projector (dE: colour difference; about 2 is just visible). Without the outline, the Sahara would merge with the slide. It also rings the large lakes.
- **Probability on a square-root scale** (0 to 1).
- **Abundance on a log scale from 0.001 to ≥5.**
  - I couldn't find a capped log version in the code history: the log options in `distplot()` and in the 2026-12-02 colour round run to the largest cell, 52. The "≥5" I found is the linear scale's cap, the largest species' 99th percentile (arabiensis, 4.2) rounded up, and that is what is reused here.
  - Using the same cap on the log scale gives one decade of the bar back to low values.
  - A cap of ≥3 would give them a little more room, but more of the main vectors' cells would sit at the top colour.
- **CV linear, 0 to ≥1.**

### The abundance scale: square root, 0 to ≥5 (chosen 2026-12-03)

The log scale below was dropped: it made the low-density species look dense. `05_compare.R` now draws abundance on a square-root scale, 0 to ≥5, as the proposed scale. `brand.R` (and so the Iris maps of `02_maps.R`, the views of `04_views.R` and `brand_deck.pptx`) still draws abundance on the log scale; switch `brand_transform`, `brand_limits()` and `brand_breaks()` for abundance before reusing them.


On the log scale from 0.001 the low-density species look fairly dense: the secondary species' typical cell sits 29% of the way up the bar (`abundance_scales/positions.csv`: the median over species of each species' median non-zero cell). `06_abundance_scales.R` draws the alternatives:

- **The log base alone changes nothing.** log2 is log10 times a constant, so on the same range every cell gets the same colour; only the labels differ.
- **A lower floor makes low values look denser, not sparser.** Each tenfold band added at the bottom pushes everything above it up the bar: the secondary species sit at 44% with a floor of 0.0001, and 54% with 0.00001.
- **What makes them look sparser:** a raised floor (log from 0.01: 3%, but cells below 0.01 are drawn as zero), or a gentler stretch: square root (5%), pseudo-log, linear below 0.01 and log above (9%), or cube root (13%). Linear, as now, puts them at 0%.

## Checks

The numbers check the design; they didn't choose it. Every map was measured on the 2026-11-22 fit, in `checks.csv`:

- **Siblings apart where cells sit.** This is the median colour difference between two siblings, taken at the bar positions of the non-zero cells of all species. For Iris it is 6.4 dE between probability and abundance, 5.8 between probability and CV, and 12.5 between abundance and CV. `same_data.png` shows what that looks like: one probability layer drawn in each sibling.
  - A first version held the turn only in the middle of the bar. That gave about 3 dE, too little to see, because most cells sit low on the bar (half of probability cells are below 13% of the way up).
- **Telling values apart.** Colour change along the bar is 85.0, 84.9 and 87.4 dE for Iris's three ramps. That is within the range of the earlier round's families (75.0–94.1).
  - Across all three families, every twentieth of the bar changes by between 3.6 and 7.2 dE, so no stretch blurs and there are no hard bands.
  - The steepest step is the first one off the paper.
- **Low values against zero.** A probability of 0.01 is 10.2 dE from the paper (9.3 on a projector).
- **Colour-blind viewers** were not designed for. `views/` shows Iris in six views: normal vision, deuteranopia, protanopia and tritanopia (full severity, Machado et al. 2009), half desaturated (chroma halved, like a dull projector or a faded print), and greyscale.
  - In every view lightness falls steadily along every ramp, so the values still read in order, low to high.
  - With deuteranopia or protanopia, Violet and Periwinkle both turn blue, so the probability and abundance maps look nearly the same; Mulberry turns khaki to slate. Most red–green colour blindness is milder than this, so the real effect is smaller.
  - With tritanopia, Violet and Mulberry turn pink and Periwinkle teal.
  - Half desaturated, the siblings stay apart but muted. In greyscale the three maps are nearly the same by design, and the labels do the work.

## The alternatives

- **Dusk**: apricot to coral, amber and rose, to aubergine. Warmest and punchiest on a slide, but close to magma and inferno.
- **Lagoon**: sage to teal, jade and cerulean, to deep navy. Calm, but the furthest from the current maps.

Both are built the same way and score alike: colour change along the bar of 86.7–88.3 (Dusk) and 82.3–85.7 (Lagoon); probability against abundance 6.4 and 5.9 dE where cells sit.

## Files

In `outputs/figures/colour_schemes/20261203_brand/`:

- `brand_deck.pptx`: the deck, 16:9. It runs: Iris's card; funestus and coustani now and in Iris; Iris's three featured panels; Iris with colour blindness and desaturation; the sibling test; then Dusk and Lagoon.
- `card_<family>.png`: the swatch cards. `families.png`: the three families' bars.
- `triptychs/triptych_<species>_<family>.png`: one species' three maps side by side (also `_current`, as now).
- `same_data.png`: the sibling test.
- `views/`: Iris with colour blindness and desaturation: `bars_iris.png` (the three ramps in six views), `sheet_<species>_iris.png` (funestus and coustani, six views stacked) and each triptych per view.
- `panels/panel_<map>_iris.png`: the featured panels in Iris.
- `compare/`: the current colours and Iris, each on the linear scales used now and the stretched scales proposed. `grid_<species>_<map>.png` (funestus and coustani, colours down and scales across), `panel_<map>_<colours>_<scale>.png` (all 18 species) and `compare_deck.pptx` (17 slides).
- `abundance_scales/`: the abundance alternatives, in Periwinkle: `panel_<scale>.png`, `sheet.png` (gambiae, funestus, coustani and pharoensis on every scale), `positions.csv` and `abundance_scales_deck.pptx`.
- `main_vectors/panel_distribution_main_vectors_<version>.png`: the 2 x 2 main-vector probability panel in Iris (square root and linear) and in the current colours (square root).
- `portrait_panels/panel_<map>_featured_portrait_iris.png` (`<map>`: `distribution`, `lambda`, `cv`): the portrait featured panels of all 18 species in Iris, probability (legend 0, 0.01, 0.1, 0.25, 0.5, 1, on a taller bar so 0.01 clears 0) and abundance on square-root scales, CV linear. North of the Sahara is set to zero (the paper colour) for all but the species with presence records there: pharoensis (180, Egypt) and ziemanni (22, Morocco). "North of the Sahara" is the South Mediterranean, Northern Sahara and Red Sea bioregions (One Earth); the southern Sahara is drawn for every species, as arabiensis has five presences there.
- `brand_colours.csv`, `checks.csv`.

Scripts, run from the project root in order; they only read the store:

| Script | Makes | Time |
|---|---|---|
| `brand.R` | the families and the map functions (sourced by the others) | |
| `01_cards.R` | cards, colour stops, checks | ~5 s |
| `02_maps.R` | triptychs, sibling test, featured panels | ~1.5 min |
| `04_views.R` | colour-blind and desaturated views | ~10 s |
| `03_deck.R` | the deck (run after 04) | ~30 s |
| `05_compare.R` | current colours against Iris, each on linear and stretched scales: grids, panels and `compare/compare_deck.pptx` | ~3.5 min |
| `07_main_vectors.R` | the 2 x 2 main-vector probability panel, via the pipeline's `make_distribution_panels_featured()`: Iris square root, Iris linear, current square root | ~1 min |
| `06_abundance_scales.R` | abundance on nine scales (linear, square root, cube root, pseudo-log, log10 from 0.01, 0.001, 0.0001 and 0.00001, log2): panels, a sheet, `positions.csv` and a deck | ~3 min |
| `08_portrait_panels.R` | the portrait featured panels in Iris on the chosen scales, north of the Sahara drawn only for species with presences there (2026-12-04) | ~1 min |
| `idpalette_iris_prompt.md` | not a script: a prompt to paste into a Claude Code session in the idem-lab/idpalette R package, adding `iris_violet()`, `iris_periwinkle()` and `iris_mulberry()` (25 stops each; sequential palettes resampled end to end; tests, docs, README, version 2.1.0). Checked on a clone at commit 43700f8: 19 tests pass, `check()` clean (2026-12-04) | — |

## Putting it into the pipeline (done 2026-12-08)

- `distplot()` colscheme `iris` (the default) via `iris_ramp()`, with zero as the first stop and the ink land outline (`land_outline()`); `sqrt_scale = TRUE` for probability, legend 0, 0.01, 0.1, 0.25, 0.5, 1 on the taller bar. Abundance and CV on the existing capped linear scales.
- North of the Sahara zero for the species without presences there: the `north_of_sahara`, `north_of_sahara_species` and `*_map` targets (as in `08_portrait_panels.R`).
- The binary maps' "Present": Iris Violet's 75% stop (`#462D7C`) on the paper.
- The points: detected kept cadetblue2; undetected mid grey (`#8C8C8C`) for yellow. The user saw orange, teal and green too: orange was too close to the low end of Iris, and teal and green didn't contrast enough. Most presences sit on dark cells anyway.
- Built on the 2026-11-22 fit into `distn_20261208`, without a refit (`tar_make(shortcut = TRUE)`, see `agent_notes/outputs.md`).
