# Colour families for the probability, abundance and CV maps (2026-12-02)

**Superseded on 2026-12-03 by the branded series in `brand/README.md`.** These families were chosen on colour-difference scores and did not read as one set.

The request was for colours for the probability-of-occurrence, relative-abundance and CV maps that:

- let a viewer tell values apart across the whole range: for normal vision first, and where possible for colour-blind viewers;
- make low values stand out from the background (the masked land, the white slide, a projector). Low values are where the secondary species sit;
- form one recognisable set in complementary colours. Several hues along a ramp are fine if they help, but not a rainbow.

Which map is which is left to the labels. Other viridisLite palettes (mako, rocket, plasma, inferno, magma, cividis) were to be considered as well as viridis. Light slides only.

Five families follow, three from viridisLite and two built here, with a recommendation and a test deck. Nothing in the pipeline has changed: the maps come from `tar_read()`, and every output goes to `outputs/figures/colour_schemes/20261202_families/` (git-ignored).

Two earlier versions from the same day are replaced:
- A first round chose colours to tell the three map types apart, which was the wrong aim. Its outputs, in `outputs/figures/colour_schemes/20261202/`, can be deleted.
- A first version of these families had lime and Vector Atlas families and dark-slide versions. They were dropped: the lime and Vector Atlas ramps were the weakest for normal vision, and dark slides are not needed.

## Why the secondary species are hard to see

Each secondary species' upper cells are low:

| Map | 90th percentile of the predicted cells, highest of 14 | Median of 14 | Species below 0.05 |
|---|---|---|---|
| Probability | 0.15 (nili) | 0.048 | 7 of 14 |
| Abundance | 0.16 (nili) | 0.048 | 7 of 14 |

The 90th percentile is taken over cells with a value above 0.

- **On the linear scales these values sit near the bottom of the bar:** 4.7% of the way up the probability ramp and 0.9% of the way up the abundance ramp (medians of 14). These shares are measured from the ramp's first colour, where the grey has finished blending into it, so they sit slightly below the values' places on the legends.
- **The current ramps start at the masked grey itself:** grey90 to navy for probability, and grey97 to dark orchid and to firebrick for abundance and CV. So the lowest values have the colour of masked land, and the secondary species' upper cells are only 3.3 (probability) and 0.6 (abundance) dE from it.

A ramp can fix the second problem by starting from a colour that stands apart from the grey. **No ramp can fix the first on a linear scale.**
- Within those bottom few percent of the bar, the new families' ramps change by only 5.0–6.3 dE on probability and 1.0–1.5 on abundance.
- So the secondary species' ranges show, but the differences within them don't.
- Only a stretched scale gives those values room. On the square-root and log scales they reach 19% and 31% of the way up the ramps.

## The families

| Family | Probability | Abundance | CV | Light ends |
|---|---|---|---|---|
| Current | grey90 → navy | grey97 → dark orchid | grey97 → firebrick | the masked grey |
| 1. Viridis set | viridis | plasma | cividis | `#ECE51A`, `#F8DF25`, `#F8DF4B` |
| 2. Inferno set | viridis | inferno | cividis | `#ECE51A`, `#F3DF54`, `#F8DF4B` |
| 3. Mako and rocket | mako | rocket | mako | `#C3E9CD`, `#F8D6BF` |
| 4. Gold and ink | gold → green, teal, blue → indigo | gold → orange, red, crimson → the same indigo | gold → stone, slate → the same indigo | `#F9DF3D` |
| 5. Classic atlas | gold → green, aqua, blue → navy | gold → orange, rust → brown | gold → grey → black | `#F9DF3D` |

How they are built:

- **Lightness.** Every ramp runs from OKLCH lightness 0.90, the low end of the bar, down to 0.20. Where a palette's own darkest colour is lighter than that, the ramp stops there: viridis and plasma stop near 0.28, cividis at 0.25.
  - The darker end adds colour change for the palettes that reach it.
  - Within a family the three ramps fall in lightness together. So the same point on the bar has nearly the same lightness in every map, and in greyscale.
- **The viridisLite sets** are the published palettes, cut to that range.
  - Every viridisLite palette except turbo was tried (table below). Turbo is a rainbow.
  - Only viridis, plasma, inferno and cividis keep a strongly coloured light end. Mako, rocket and magma start pale, and that is their problem here.
  - Set 3 shows mako and rocket anyway, as asked. Its CV map shares mako.
- **The two families built here** start from one gold at L 0.90. Only yellows, limes and cyans keep strong colour that light, and cyan fades for deuteranopes, so the start is gold. From there:
  - probability takes a cool route, through green and teal;
  - abundance takes a warm route, through orange and red;
  - CV takes a neutral route through grey, as the quiet member of the set.

  Gold and ink:
  - ends all three ramps in the same near-black indigo;
  - keeps chroma (colourfulness) close to the most sRGB allows along each route;
  - eases the chroma where it would jump, because a sudden vivid band reads on a map as a boundary that isn't there.

  Classic atlas is calmer: less colourful, and its ramps end in navy, brown and black.

  Both are smooth curves through control points in OKLCH, trimmed back into sRGB by cutting chroma. In the first version of these families that trim did nothing: farver clamps out-of-range RGB instead of flagging it. `cs_in_gamut()` now tests the sRGB range itself.
- **No rainbow.** In every ramp:
  - lightness only falls;
  - the hue turns at most about 210°;
  - no colour is more saturated than plasma's peak (0.22 OKLCH chroma).
- **Masked land is grey80 (#CCCCCC)** in every new family, not the grey90 used now. A projector washes grey90 out to the white of the slide (see "The masked grey" below). The current scheme keeps its own greys.

Each ramp is drawn from 25 stops, which are written in `scheme_colours.csv`.

## Measures

**Colour difference (dE)** is the distance between two colours in OKLab, × 100. About 2 is the smallest difference anyone can see. Following the dataviz guidance, the targets for two colours that must be told apart are 15 for normal vision and 8 for colour-blind viewers.

Every measure is taken in four views:

- normal vision;
- deuteranopia and protanopia, the two red–green colour-vision deficiencies, simulated with Machado et al. (2009) at full severity. About 1 man in 12 of northern European ancestry has one, mostly mild;
- a rough projector in a lit room: pale tints clipped to white, blacks lifted, a fifth of the chroma lost.

"Colour-blind" in the tables is the worse of deuteranopia and protanopia. Normal vision ranks the families; the colour-blind views are a floor.

The colours are rounded to 8-bit hex before they are measured, which adds a little noise to the summed colour change: treat differences under about 1 dE there as ties.

- **Colour change along the bar:** the dE between neighbouring colours, summed from bottom to top. The more change, the more values a viewer can tell apart.
- **The weakest tenth:** the least change in any tenth of the bar. A weak tenth is a stretch where values blur together.
- **Against the background:** the light end of each ramp (the first colour above the masked grey) against the masked grey and against white, and the colour of each secondary species' upper cells against the masked grey.
- **Within the secondary species' range:** the colour change from the light end up to the colour of their upper cells, on each scale. This is the room there is to show differences inside their ranges.
- **One family:** how far apart the three ramps' light ends are, and their dark ends. The lightness gap is the largest difference in lightness (× 100) between the three ramps at the same point on the bar.

## Results

The numbers come from the files that `01_metrics.R` writes: the `metrics_*.csv` files, and `secondary_upper.csv` for the secondary species' percentiles. The top of the log scale is read from the stored abundance maps. The cut test for mako, rocket and magma is a one-off check, marked where it appears.

### The viridisLite palettes

Each palette is cut as the ramps are, from L 0.90 down to 0.20 or the palette's darkest colour. "Masked grey" is grey80.

| Palette | Light end | Dark end (lightness) | Colour change: normal / colour-blind / projector | Weakest tenth: normal / colour-blind | Light end vs masked grey: normal / colour-blind / projector | Light end vs white: normal / colour-blind |
|---|---|---|---|---|---|---|
| viridis | #ECE51A | #440053 (0.28) | 80.9 / 76.3 / 64.0 | 7.5 / 5.0 | 19.7 / 18.8 / 15.1 | 21.5 / 19.9 |
| plasma | #F8DF25 | #0C0786 (0.29) | 88.7 / 73.5 / 66.3 | 8.2 / 2.5 | 18.8 / 18.6 / 14.1 | 20.8 / 19.8 |
| inferno | #F3DF54 | #150B39 (0.2) | 89.0 / 81.8 / 66.3 | 8.3 / 4.3 | 16.4 / 16.4 / 12.4 | 18.8 / 17.9 |
| magma | #FED799 | #130D35 (0.2) | 88.1 / 80.3 / 66.3 | 8.0 / 3.5 | 10.4 / 9.2 / 7.2 | 13.6 / 13.0 |
| cividis | #F8DF4B | #001F4C (0.25) | 75.0 / 72.6 / 58.8 | 7.6 / 6.5 | 17.1 / 17.1 / 12.9 | 19.1 / 18.3 |
| mako | #C3E9CD | #1E111E (0.2) | 81.1 / 79.8 / 63.2 | 7.5 / 7.4 | 7.7 / 5.8 / 6.9 | 11.5 / 9.3 |
| rocket | #F8D6BF | #19102A (0.2) | 85.3 / 79.3 / 64.1 | 8.5 / 5.7 | 7.3 / 5.1 / 5.2 | 11.3 / 10.7 |

- Inferno, plasma and magma hold the most colour change: 89.0, 88.7 and 88.1 dE.
  - Inferno keeps more of it for colour-blind viewers (81.8 against 73.5).
  - Plasma has a stretch where values blur for protanopes: its weakest tenth is 2.5 dE.
- Viridis has less change (80.9), partly because it stops at L 0.28.
- Cividis has the least change (75.0).
- Mako, rocket and magma start pale:
  - their light ends sit 7.3–10.4 dE from the masked grey, and 5.1–9.2 for colour-blind viewers;
  - so the lowest values, where the secondary species sit, fade into it.
  - A one-off check, not in the scripts, cut them at L 0.75 to 0.85 instead. At 0.75 that costs about a fifth of the colour change, and at every cut mako's minty light green stays within 8 dE of the grey for colour-blind viewers.

### Against the background

The light end of each ramp, worst of the three ramps in a family:

| Scheme | Masked grey: normal / colour-blind / projector | White: normal / colour-blind / projector |
|---|---|---|
| Current | 0.0 / 0.0 / 0.0 | 2.4 / 2.4 / 0.0 |
| 1. Viridis set | 17.1 / 17.1 / 12.9 | 19.1 / 18.3 / 13.3 |
| 2. Inferno set | 16.4 / 16.4 / 12.4 | 18.8 / 17.9 / 12.8 |
| 3. Mako and rocket | 7.3 / 5.1 / 5.2 | 11.3 / 9.3 / 5.9 |
| 4. Gold and ink | 17.9 / 17.8 / 13.3 | 19.8 / 19.0 / 13.8 |
| 5. Classic atlas | 17.9 / 17.8 / 13.3 | 19.8 / 19.0 / 13.8 |

For the current scheme, "masked grey" is the colour its ramps start from.

### Across the range

Colour change along the whole bar (normal / colour-blind / projector), and the weakest and strongest tenth:

| Scheme | Probability | Abundance | CV | Weakest tenth: normal | Weakest tenth: any view | Strongest tenth: normal |
|---|---|---|---|---|---|---|
| Current | 72.7 / 65.5 / 58.1 | 62.5 / 63.8 / 52.4 | 53.6 / 54.3 / 47.9 | 6.3 | 2.7 (cv projector) | 9.4 |
| 1. Viridis set | 80.9 / 76.3 / 64.0 | 88.7 / 73.5 / 66.3 | 75.0 / 72.6 / 58.8 | 7.5 | 2.5 (abundance protan) | 10.0 |
| 2. Inferno set | 80.9 / 76.3 / 64.0 | 89.0 / 81.8 / 66.3 | 75.0 / 72.6 / 58.8 | 7.5 | 4.3 (abundance protan) | 11.3 |
| 3. Mako and rocket | 81.1 / 79.8 / 63.2 | 85.3 / 79.3 / 64.1 | 81.1 / 79.8 / 63.2 | 7.5 | 4.2 (abundance projector) | 11.0 |
| 4. Gold and ink | 91.3 / 83.2 / 68.1 | 94.1 / 84.3 / 67.8 | 81.4 / 78.7 / 60.9 | 8.3 | 4.5 (cv projector) | 12.5 |
| 5. Classic atlas | 86.2 / 80.9 / 65.2 | 77.8 / 74.6 / 59.5 | 77.4 / 76.5 / 60.2 | 7.4 | 2.9 (abundance projector) | 10.8 |

- **Gold and ink has the most change along the probability and abundance bars for normal vision, and is level with mako on CV:**
  - 91.3 on probability against viridis' 80.9;
  - 94.1 on abundance against inferno's 89.0 and plasma's 88.7;
  - 81.4 on CV against mako's 81.1 and cividis' 75.0.
- **For colour-blind viewers** it has the most change on probability and abundance. On CV it is about level with mako (78.7 against 79.8).
- **Weakest tenth:** in every view, every tenth of every Gold and ink bar changes by at least 4.5 dE.

### Within the secondary species' range

The colour of the secondary species' upper cells against the masked grey (median of 14; normal / colour-blind / projector):

| Scheme | Probability, linear | Probability, square root | Abundance, linear | Abundance, log |
|---|---|---|---|---|
| Current | 3.3 / 3.3 / 3.2 | 15.0 / 15.0 / 14.2 | 0.6 / 0.6 / 0.0 | 21.1 / 20.7 / 16.6 |
| 1. Viridis set | 19.3 / 17.0 / 14.4 | 19.8 / 13.6 / 15.1 | 18.4 / 18.3 / 13.7 | 22.0 / 17.6 / 18.6 |
| 2. Inferno set | 19.3 / 17.0 / 14.4 | 19.8 / 13.6 / 15.1 | 16.3 / 16.3 / 12.3 | 25.1 / 20.9 / 20.8 |
| 3. Mako and rocket | 7.9 / 3.9 / 6.2 | 14.2 / 5.5 / 11.7 | 7.1 / 4.9 / 4.8 | 25.1 / 19.3 / 20.9 |
| 4. Gold and ink | 18.3 / 17.4 / 13.7 | 19.8 / 13.6 / 15.3 | 17.7 / 17.8 / 13.3 | 25.0 / 20.8 / 20.6 |
| 5. Classic atlas | 17.1 / 16.0 / 12.9 | 17.2 / 11.5 / 13.6 | 17.6 / 17.7 / 13.2 | 23.4 / 20.9 / 19.2 |

The colour change from the light end to the secondary species' upper cells (median of 14; normal / colour-blind / projector):

| Scheme | Probability, linear | Probability, square root | Abundance, linear | Abundance, log |
|---|---|---|---|---|
| Current | 4.8 / 4.3 / 4.5 | 18.6 / 17.8 / 17.2 | 0.8 / 0.7 / 0.0 | 24.2 / 24.0 / 19.1 |
| 1. Viridis set | 5.1 / 2.6 / 4.8 | 18.9 / 12.4 / 17.5 | 1.0 / 0.7 / 0.6 | 29.1 / 24.7 / 24.9 |
| 2. Inferno set | 5.1 / 2.6 / 4.8 | 18.9 / 12.4 / 17.5 | 1.5 / 1.2 / 1.0 | 29.2 / 25.3 / 26.1 |
| 3. Mako and rocket | 6.3 / 4.5 / 5.7 | 19.8 / 15.7 / 18.3 | 1.2 / 1.1 / 1.2 | 27.6 / 26.3 / 25.9 |
| 4. Gold and ink | 5.9 / 2.9 / 3.2 | 21.3 / 13.0 / 18.0 | 1.3 / 0.9 / 1.0 | 28.5 / 24.8 / 25.3 |
| 5. Classic atlas | 5.0 / 3.0 / 2.6 | 21.1 / 14.9 / 17.6 | 1.1 / 1.1 / 0.9 | 26.4 / 23.6 / 23.9 |

- **On the scales used now, every family but mako and rocket lifts the secondary species clear of the grey.**
  - Their upper cells sit 16.3–19.3 dE from it, against 3.3 and 0.6 now.
  - Mako and rocket leave them 7.9 and 7.1 dE from it, and 3.9 for colour-blind viewers on probability.
- **The second table is the answer to "the secondary species are hard to see".**
  - On the linear scales no ramp gives them more than 6.3 dE of change.
  - On the square-root and log scales they get 18.9–21.3 and 26.4–29.2.
- **Gold and ink against the inferno set, on the stretched scales:**
  - Gold and ink gives their range a little more change on probability (21.3 against 18.9) and none on abundance (28.5 against 29.2).
  - So most of Gold and ink's extra change is higher up the bars, where the main vectors sit.
- **For colour-blind viewers on the square-root scale, the current grey-to-navy ramp gives the secondary species' range more change** (17.8 against 12.4–15.7).
  - Its change runs along the blue–yellow axis, which those viewers keep.
  - The families' first stretch, gold to green, runs along the red–green axis, which they lose.
  - The families' gain for those viewers is that the ranges show at all. Their light ends sit 16.4–17.8 dE from the grey, against 0 now.

### One family, and no rainbow

| Scheme | Light ends apart | Dark ends apart | Lightness gap | Lightness only falls | Hue turn (probability, abundance, CV) | Peak chroma |
|---|---|---|---|---|---|---|
| Current | 5.4 | 39.4 | 22.6 | yes | 39°, 6°, 1° | 0.188 |
| 1. Viridis set | 3.6 | 14.8 | 4.0 | yes | 211°, 193°, 158° | 0.221 |
| 2. Inferno set | 3.8 | 12.7 | 8.4 | yes | 211°, 175°, 158° | 0.194 |
| 3. Mako and rocket | 7.8 | 2.8 | 1.3 | yes | 173°, 118°, 173° | 0.209 |
| 4. Gold and ink | 0.0 | 0.7 | 0.5 | yes | 192°, 169°, 191° | 0.191 |
| 5. Classic atlas | 0.0 | 15.1 | 0.4 | yes | 166°, 64°, 4° | 0.171 |

Hue turn is counted only where the colour has chroma. A ramp that passes through grey, such as cividis, jumps across the grey.

- Gold and ink is the tightest set: one gold, one indigo, and three routes between them.
- Classic atlas shares its light end but ends in three different darks.
- The viridisLite sets' light ends are close but not the same yellow.
  - The inferno set's lightness gap is the largest of the five families, because inferno runs on to near-black while viridis stops at L 0.28.
  - Mako and rocket start from two different pale colours.

### The masked grey

| Grey | White: normal / projector | Light ends: normal / colour-blind / projector | Secondary upper cells: normal / colour-blind / projector |
|---|---|---|---|
| grey90 (#E5E5E5) | 7.8 / 1.8 | 15.9 / 15.3 / 12.2 | 17.9 / 16.4 / 13.8 |
| grey85 (#D9D9D9) | 11.5 / 5.4 | 15.7 / 15.3 / 11.7 | 17.1 / 14.1 / 12.8 |
| grey80 (#CCCCCC) | 15.5 / 9.3 | 16.4 / 16.4 / 12.4 | 17.1 / 11.5 / 12.9 |

How to read the table:
- **Light ends:** the closest light end of the families (not mako and rocket) to each grey.
- **Secondary upper cells:** the closest, over the same families and both probability scales, of the secondary species' upper cells to each grey.

- **On a projector, grey90 comes out 1.8 dE from white**, so masked land merges with the sea and the slide. grey80 keeps 9.3. It sits as far from the light ends as grey90 does, or further, in every view but one: for protanopes it is 0.1 dE closer.
- **The cost of grey80 falls on colour-blind viewers.** Mid-light greens on the square-root scale come closer to it: 11.5 dE against 16.4 for grey90. That is still above the target of 8.

### Point colours

The records are drawn over the probability map at alpha 0.7, as `add_pa_points()` draws them. The figures are the smallest dE between a point and the map beneath it: worst of normal and colour-blind views / projector.

| Scheme | Presences now (cadetblue2) | Absences now (yellow) | Black | White | Best pair (presences, absences): worst dE |
|---|---|---|---|---|---|
| Current | 1.3 / 4.9 | 17.4 / 13.4 | 18.0 / 8.7 | 5.4 / 1.8 | red, yellow: 13.4 |
| 1. Viridis set | 3.2 / 5.0 | 4.1 / 1.6 | 14.5 / 5.7 | 11.0 / 9.3 | red, magenta: 11.9 |
| 2. Inferno set | 3.2 / 5.0 | 4.1 / 1.6 | 14.5 / 5.7 | 11.0 / 9.3 | red, magenta: 11.9 |
| 3. Mako and rocket | 3.2 / 3.5 | 15.8 / 11.0 | 7.1 / 1.3 | 6.4 / 5.9 | red, yellow: 11.0 |
| 4. Gold and ink | 3.2 / 5.0 | 4.5 / 3.4 | 10.1 / 2.7 | 11.0 / 9.3 | red, magenta: 11.6 |
| 5. Classic atlas | 3.2 / 5.0 | 4.5 / 3.4 | 10.4 / 3.0 | 11.0 / 9.3 | red, magenta: 10.4 |

The best pair is the one, of 20 candidate colours, whose worst contrast is largest. The worst is taken over the map beneath, all four views, and the two point colours against each other.

- **Yellow absences disappear on every family with a yellow or gold light end**, so the point colours must change with the map colours.
- **The cadetblue2 presences used now are weak on every scheme**, the current one included.
- **Black presences** fade on a projector, and are weaker on the families that run on to near-black (Gold and ink, Classic atlas, mako and rocket). Keep them for print.
- **White absences** show against grey80, except on mako and rocket's pale ends. White legend keys need an outline.

## Recommendation

**First choice: 4. Gold and ink.**

- The most colour change along the probability and abundance bars for normal vision, and level with mako on CV: 91.3, 94.1 and 81.4 dE for probability, abundance and CV. The inferno set has 80.9, 89.0 and 75.0, the viridis set 80.9, 88.7 and 75.0, and the current scheme 72.7, 62.5 and 53.6.
- The most for colour-blind viewers on probability and abundance.
- Its weakest tenth, in any view, still changes by 4.5 dE; plasma's changes by 2.5.
- Its light end sits as far from the masked grey and from white as any family's (17.9 and 19.8 dE; Classic atlas shares its gold).
- The tightest set: one gold, one indigo, three routes.

Its limits:
- It is not a published palette, though its 25 stops per ramp are in `scheme_colours.csv`.
- For the secondary species on the stretched scales it gains little over the inferno set (above): its extra change is mostly where the main vectors sit.

**Second choice: 2. The inferno set (viridis, inferno, cividis)**, if a published palette is preferred.

- On the log abundance scale it is as good for the secondary species as Gold and ink, and on the square-root probability scale nearly as good.
- Its abundance ramp, inferno, holds a stronger weakest tenth than plasma, which blurs for protanopes: 4.3 dE against 2.5.
- Viridis and cividis stop short of near-black, so its probability and CV bars change less: 80.9 and 75.0 dE, against Gold and ink's 91.3 and 81.4.
- The roles can be swapped, since the labels say which map is which. Inferno on the probability map would give the main map more colour change (89.0 against viridis' 80.9). The secondary-species measures were not run for that arrangement.

**Not the others:**

- **1. Viridis set.** It is the inferno set with plasma for abundance. On the linear abundance scale plasma keeps the secondary species a little further from the grey (18.4 against 16.3). But plasma blurs for protanopes and has less change for colour-blind viewers (73.5 against 81.8).
- **3. Mako and rocket.** Their pale low ends sit 7.3 dE from the masked grey (5.1 for colour-blind viewers): the secondary species fade into it.
- **5. Classic atlas.** Calmer, but less change along the abundance and CV bars (77.8 and 77.4), and a weak tenth (2.9 dE, in its abundance ramp on a projector).

**With either recommended family:**

- **Use the stretched scales:** square root for probability, log for abundance.
- **Masked land in grey80.**
- **New point colours:**
  - red presences with magenta absences on Gold and ink (11.6 dE at worst);
  - red presences with magenta absences on the inferno set (11.9).
- **The log abundance scale** runs from 0.001 to the largest cell, 52 (a melas cell).
  - So the main vectors' typical cells sit mid-bar, and few cells reach the dark end.
  - A cap of 5, as on the linear scale, would move them darker, with every value above 5 drawn in the darkest colour.
  - That is a separate decision.

## Files

`outputs/figures/colour_schemes/20261202_families/` (git-ignored):

- `colour_scheme_test_deck.pptx`: the deck to project, 16:9. It runs in this order:
  - the recommendation;
  - the colour bars;
  - each featured panel in the six schemes, on neighbouring slides;
  - coustani in every scheme;
  - the point colours;
  - simulations of the current scheme and the two recommended families.
- `palettes_overview.png`: all the colour bars, with colour-blind, projector and greyscale views.
- `panels/panel_<map>_<scale>_<scheme>.png`: the featured panel of each map type in each scheme.
- `species/species_<species>_<scale>.png`: one species, every scheme in a row, the three map types across. The species are funestus, coustani, melas, nili and leesoni.
- `points/points_<species>.png`: coustani's and funestus' records on the probability map in each scheme, with three point sets:
  - the point colours used now;
  - the scheme's best pair for slides;
  - black presences with white absences, for print.
- `species/slides/` and `points/slides/`: the same sheets in two landscape halves (current, 1, 2 and 3, 4, 5), as used in the deck.
- `simulated/sim_<scheme>.png`: the panels with deuteranopia and on a projector.
- `scheme_colours.csv`: the 25 stops of each new ramp, low to high, with the grey for masked cells and zero, and the value at which that grey has blended into the first stop.
- `metrics_*.csv`, `secondary_upper.csv` and `point_colour_suggestions.csv`: the measures above.

Scripts. Run them from the project root, in order; they only read the store.

| Script | Makes | Time |
|---|---|---|
| `schemes.R` | the families, and the drawing and colour functions (sourced by the others) | |
| `01_metrics.R` | the overview, the measures and the colour stops | ~30 s |
| `02_maps.R [panels\|species\|points\|all]` | the panels, species sheets and point sheets | ~15 min |
| `03_simulate.R` | the colour-blind and projector sheets | ~1 min |
| `04_deck.R` | the test deck | ~30 s |

## Putting a family into the pipeline (not done)

1. **`distplot()`.**
   - Add the chosen family as new `colscheme` options, built from the stops in `scheme_colours.csv`. They are hex colours, so no new package is needed. (The inferno set could call viridisLite instead, cut to L 0.90.)
   - Use grey80 as the zero colour, with the blend values given there.
   - Add a square-root option for probability; `log_scale` already exists for abundance.
   - Then change the `colscheme` and the scale in the plot targets and in `render_species_pages()`. That is the user's edit of `_targets.R`.
2. **Binary maps and points.**
   - Match the binary range maps (`binaryplotlist()`, which draws "Present" in navy) to the dark end of the new probability ramp.
   - Change the point colours: `colp` and `cola` in `make_distribution_plots()`, whose defaults the plot targets use, and in `render_species_pages()`.
3. **What reruns.** A change to `distplot()` reruns 13 targets (`tar_network()`):
   - the 8 map-figure targets: `plot_pred_p`, `plot_pred_lambda`, `plot_pred_cv`, and the panels, featured panels, binary panels and main-vector panel;
   - the species and country atlases, pages and PDFs.

   A change to `binaryplotlist()` adds `plot_pred_binary`. Nothing upstream reruns, so not the fit.

   **But check `tar_outdated()` first.** `_targets.R` now points `raw_data_file` at `va.data_20261116.csv`, an uncommitted change. A `tar_make()` would therefore also refit on the new data (9–12 h).
