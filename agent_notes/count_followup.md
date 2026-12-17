# Count model follow-up: residual maps, inferred-zero audit, catch per HLC, alternatives

Started Sat 28 Nov 2026, 22:59 AEDT, after the count-options series
(`count_options.md`). The user asked for: the spatial residual maps of the two
full-length hurdle fits (M4, M1b_M4); then an **inferred-zero audit** and
**catch-per-HLC maps**; then to "think hard about alternative options", with
back-and-forth with the advisor model. No new model variant is fitted (the
inferred-zero refits were offered and not chosen; "Add no further variants
without asking" stands), so alternatives are proposals. Nothing existing is
overwritten: every output is new, in `outputs/model_comparison/20261128_followup/`
(git-ignored), and every script stops rather than overwrite. Run log:
`count_options_progress.md`.

The three fits compared are the full-length ones in
`outputs/model_comparison/20261127_full/fits/`: the production fit (M0, from its
1,000 stored draws), M4 (hurdle) and M1b_M4 (hurdle, inferred records at weight
0.1).

## To follow up (parked 2026-12-04)

Asked on 29 Nov whether to fit proposal A (section 4), the user parked the
question on 4 Dec, to come back to later. Nothing in this work has been
fitted or changed since 29 Nov.

The user's decisions:
1. **Proposal A at reduced length**, on M4, and on M1b_M4 if they want the
   pair. A gives the hurdle's catch size (the size of a catch, given one) its
   own method, duration and source terms. The occurrence part is untouched,
   so λ, P(y > 0) and the ranges should stay M4's (or M1b_M4's); the level of
   catch per HLC changes. The case for it:
   - on single-collection HLC records both hurdle fits predict 7–13 times the
     observed catch (section 3);
   - held out by source, A's size part without ζ (S0b) beats M4's (S0) by
     254 log-likelihood units (SE 124 over sources);
   - in-sample, M4's chance of a catch times S0b's catch size takes
     observed ÷ predicted at those records from 0.15 to 1.11.

   "Add no further variants without asking" stands: fit A only on the user's
   yes.
2. **The inferred zeros**: M4 (full weight), M1b_M4 (weight 0.1), or C with
   B (section 4). Refits for them were offered on 28 Nov and not chosen.

Before fitting A:
- **Check the funestus 342,645 record** (one indoor CDC light-trap count; on
  AGENTS.md's list of records to check). It alone makes the indoor CDC
  light-trap size effect, and it sets funestus's γ: 7,497 in M4, 1,485 in
  the log-series fit without it (section 3).
- **Data.** Every fit and table here uses
  `outputs/model_comparison/20261126/inputs/inputs.rds`: the store's
  `model_data_spatial_cx` from `va.data_20260616.csv`, as used by the
  2026-11-22 production fit. Every number of records in this note is from
  those data. `_targets.R` now points `raw_data_file` at
  `va.data_20261116.csv`. Fitted on the same `inputs.rds`, A compares with
  M4 and M1b_M4. Once the user's `tar_make()` has refitted production on the
  new data, the new production fit is no reference for these; comparing on
  the new data means a new `inputs.rds` and refitting M4 (and M1b_M4) beside
  A.
- **Code.** γ is one value per species throughout; A needs one per record
  (species, method, duration, source):
  - `co_fit_model.R`: `log_gamma_nb` has dimension `n_species` and the
    positives use `gamma_nb[species_index[pos]]`; their log pmf
    (zero-truncated NB1, by the zeros trick) becomes the log-series one
    (section 4, A);
  - `co_score.R` (`disp`, draws × species) and `score_fit.R`;
  - `07_followup_eval.R` (catch per HLC from `disp[, s]`);
  - a variant in `run_fit.R`'s list, run detached by `run_queue.sh` as
    before.
- **Missing study_months**: 213 of the 4,397 reported counts have none. Pick
  a rule (0.5, or an indicator) before fitting.
- **Outputs**: scripts 07–14 stop rather than overwrite, so a new run needs a
  new dated folder under `outputs/model_comparison/`.

What A has to show:
- the single-collection HLC level out of sample (the 1.11 is in-sample);
- ζ's SD and the duration term fitted together. Duration acts between
  sources, so ζ may absorb it and move the single-collection level;
- λ, P(y > 0) and the ranges unchanged from M4 (or M1b_M4) within MCMC
  noise, judged by the M0/M0b yardstick (|M0b − M0|: the same reduced model
  at two seeds).

The count-options series' rules still hold (mechanics in `count_options.md`,
"Running, files and safeguards"): reduced length first; a scratch
`TAR_CONFIG`, never the real store or the Spartan meta; fit images loaded
only in their own `Rscript`; never rerun a completed fit; fits detached, with
status files; elpd only on the common rows, with R-hat, ESS and the M0/M0b
yardstick; effects on the low-data species; no git (the user commits).

## Terms

- **Inferred zero**: a zero added for a target species with no record at a
  location-date (source × method × detailed method × location × start date ×
  duration) that used genetic identification or stated an absence
  (`generate_model_data_records()`). `_cx` then drops those at locations where
  the species, or a complex containing it, was recorded present at any time.
  The fits saw 79,749 (13,943 counts, 65,806 presence-absence, "PA").
- **Recorded zero**: a zero count or a stated absence that the source itself
  recorded (3,023).
- **Randomised PIT residual**: where the observation falls in the fit's
  predictive distribution (0 = far below, 1 = far above), with a uniform draw
  spreading it over the probability of the observed value, turned into a normal
  score. If the fit is right it is standard normal. Above 2 is strong
  under-prediction, below −2 strong over-prediction. A zero predicted with
  P(0) close to 1 gets a residual anywhere in N(0, 1): only dark green is
  informative at zeros.
- **Moran's I (8 nearest records)**: how alike the residuals of neighbouring
  records are: about 0 with no spatial pattern, up to 1, with each record's 8
  nearest records of the same species as its neighbours (often records at the
  same coordinates, from the same source).
- **Catch per HLC**: the expected catch of one indoor human landing catch from
  a typical source (ζ = 0, the median source), at the average offset.
- **Log-series mean** γ/ln(1 + γ): the mean of a zero-truncated NB1 whose
  parent mean is small against it (section 3).

## 1. Spatial residual maps (`08_residual_maps.R`)

None had been made for these runs; only the production pipeline's own maps
existed (`outputs/figures/validation/20261014/redids_*_spatial.png`, from
DHARMa's 100 simulations). For these, all three fits are computed the same way
(randomised PIT from the posterior predictive; the uniforms are tied to each
record, so every fit uses the same ones) and drawn as the pipeline draws them
(green = over-prediction, purple = under-prediction), squished at ±3.

Files, in `outputs/model_comparison/20261128_followup/figures/residual_maps/`:
- `resid_count_<fit>.png`, `resid_pa_<fit>.png`, `resid_inferred_<fit>.png`:
  all 18 species, one file per fit (M0 = production);
- `resid_{count,count_zeta0,pa,inferred}_focal.png`: arabiensis, funestus and
  gambiae, the three fits side by side. `count_zeta0` is the counts with every
  ζ at 0 (what the maps predict).
- Tables: `tables/resid_summary.csv`, `resid_summary_by_species.csv`,
  `resid_moran_knn8_by_species.csv`.

All species:

| records | | production | M4 | M1b_M4 |
|---|---|---|---|---|
| reported counts (4,397) | mean residual | 1.41 | 0.52 | 0.17 |
| | share above 2 | 38.8% | 14.8% | 8.6% |
| | share below −2 | 1.4% | 3.4% | 5.3% |
| | Moran's I, median over 16 species | 0.28 | 0.21 | 0.18 |
| reported PA (13,189) | mean residual | 0.89 | 0.99 | 0.63 |
| | share above 2 | 18.8% | 20.4% | 13.4% |
| | Moran's I, median over 18 species | 0.27 | 0.28 | 0.25 |
| inferred zeros (79,749) | mean residual | −0.125 | −0.124 | −0.399 |
| | share below −2 | 2.9% | 2.8% | 5.2% |
| | Moran's I, median over 18 species | 0.012 | 0.012 | 0.090 |

Focal species, mean residual (share above 2 for counts and PA, below −2 for
inferred zeros):

| | production | M4 | M1b_M4 |
|---|---|---|---|
| arabiensis counts (1,225) | 1.03 (27%) | 0.01 (6.2%) | −0.18 (4.5%) |
| funestus counts (947) | 1.38 (40%) | 0.37 (7.9%) | 0.04 (5.5%) |
| gambiae counts (199) | 2.03 (52%) | 0.46 (8.0%) | 0.13 (3.0%) |
| arabiensis PA (3,538) | 0.65 (13%) | 0.79 (14%) | 0.58 (12.5%) |
| funestus PA (1,667) | 0.85 (14%) | 1.05 (18%) | 0.64 (11%) |
| gambiae PA (2,862) | 0.50 (9.4%) | 0.54 (9.7%) | 0.26 (7.1%) |
| arabiensis inferred (1,643) | −0.80 (11%) | −0.72 (8.7%) | −1.27 (20%) |
| funestus inferred (3,208) | −0.405 (4.6%) | −0.38 (3.9%) | −0.90 (13%) |
| gambiae inferred (1,876) | −0.53 (7.5%) | −0.56 (6.7%) | −1.22 (25%) |

What the maps show:
- **Counts.** The production fit's map is purple almost everywhere. Both hurdle
  fits remove most of it, but the residuals stay spatially clustered (Moran's
  I 0.18–0.21; production 0.28). In the focal maps, under both hurdle fits,
  arabiensis counts are over-predicted (green) on the Senegal–Gambia coast, in
  Madagascar and north-west of Lake Victoria, and under-predicted (purple) in
  Ethiopia and east of Lake Victoria.
- **Reported PA presences stay under-predicted in all three fits** (mean
  residual 0.6–1.0, Moran's I 0.25–0.28): for the focal species, across West
  and East Africa and Ethiopia. M4 is slightly worse than production on PA
  (0.99 against 0.89), M1b_M4 better (0.63). The hurdles fixed how often counts
  are caught, not the PA presences.
- **Inferred zeros.** M1b_M4 over-predicts at them in clusters (Moran's I
  0.090 against 0.012): gambiae across West and East Africa, funestus in West
  Africa (`resid_inferred_focal.png`). Expected, as it gives them weight 0.1.
- **ζ makes no difference in the hurdle fits**: the counts' residuals are the
  same with each source's own ζ and with ζ at 0 (mean 0.515 both, M4). Section
  3 explains why.
- **Presence-only points** are left out of the maps: every one comes out above
  2 in every fit (99.8%), since a thinned point process gives each point a tiny
  Poisson mean. Background points are left out for the same reason.

## 2. Inferred-zero audit (`09_inferred_audit.R`)

The question: which inferred zeros are real absences, and which are species
the location-date simply did not report? Groups: gambiae complex (arabiensis,
coluzzii, gambiae, melas, merus, quadriannulatus), funestus group (funestus,
leesoni, rivulorum), coustani group (coustani, ziemanni); every other species
is its own group. Each fitted inferred zero is classed by what its
location-date recorded present, and by whether its **source** recorded any
species of the zero's group present at any of its location-dates.

### Where the inferred zeros come from

| class of fitted inferred zero | n | share |
|---|---|---|
| own group: the location-date recorded a species of the zero's group | 15,437 | 19% |
| 2+ groups: none of its own group, species of two or more other groups | 10,380 | 13% |
| 1 group: none of its own group, species of one other group only | 45,996 | 58% |
| none present: only zeros or absences recorded | 7,936 | 10% |

By species, the share of fitted inferred zeros whose **source never recorded
the zero's group anywhere**:
- gambiae complex: arabiensis 24%, gambiae 19%, coluzzii 15%, melas, merus and
  quadriannulatus 10–11%;
- funestus 93% (2,988 of 3,208; 87% are "1 group"), leesoni 67%, rivulorum 66%;
- coustani 92%, ziemanni 88%, nili 95%, pharoensis 96%, and 97–99% for
  maculipalpis, moucheti, pretoriensis, rufipes and squamosus.

So outside the gambiae complex, nearly all inferred zeros come from sources
that never record that species or group at all. What they are
(`check_audit_one_group_present_group.csv`, `check_audit_licence_by_class.csv`,
`check_audit_one_group_genetic_id_groups.csv`):
- Of the 45,996 "1 group" zeros, 36,714 (80%) are at location-dates where the
  only target species recorded present were of the gambiae complex, and 6,428
  (14%) at location-dates with only the funestus group. Of funestus's own
  "1 group" zeros, 94.5% are at gambiae-complex-only location-dates.
- 97.5% of the "1 group" zeros were licensed by genetic identification (with or
  without a stated absence), 2.5% by a stated absence alone. The "none present"
  zeros are the other way round: 96% at location-dates with a stated absence.
- At 96% of the 36,714 gambiae-complex-only zeros, every genetically identified
  record at the location-date was of a gambiae-complex species.

So the typical inferred zero for funestus or a singleton species comes from a
study that identified members of the gambiae complex genetically and recorded
no other target species; the data don't say whether it looked for any.
`audit_fitted_inferred_class_map.png` maps the classes.

### Do other sources find the species nearby?

For each zero, the **complete lists** of other sources within 50 km (any date;
a complete list is a location-date that recorded species of two or more groups
present), and the share of them that recorded the species. Zeros with 3+ such
lists:

| | all fitted zeros | inside the expert range |
|---|---|---|
| recorded zeros | 0.48 (1,717) | 0.53 (1,325) |
| inferred, own group | 0.04 (9,311) | 0.12 (1,689) |
| inferred, 2+ groups | 0.10 (6,925) | 0.21 (1,106) |
| inferred, 1 group | 0.15 (25,919) | 0.35 (6,029) |
| inferred, none present | 0.13 (4,074) | 0.26 (703) |

- Inferred zeros whose source never records the group sit where other
  sources' lists find the species more often (0.14, 33,965 zeros) than those
  whose source does (0.055, 12,264).
- **funestus**: 0.56 around its never-recording-source zeros (1,521). Where
  those zeros were inferred, other sources' complete lists record funestus at
  more than half their location-dates.
- pharoensis 0.36, ziemanni 0.21, coustani 0.18; arabiensis 0.40 against 0.16
  where the source records the complex; gambiae 0.28 against 0.08.
- The low-data species are rare near their zeros: 0.03–0.07 for leesoni,
  maculipalpis, moucheti, pretoriensis, rivulorum and squamosus; melas, merus
  and quadriannulatus 0.02–0.04 (0.01–0.03 where the source records the
  complex).
- Caveats: "complete list" as defined favours species-rich lists, so these
  shares lean high; and recorded zeros (0.48) are not a benchmark of
  reliability: a source lists a species with a zero mostly where it catches it
  at other times (seasonal zeros), so they sit where the species occurs. The
  `_cx` "covered" rates tell the same story and are not used for that reason
  (`audit_covered_by_class.csv`).

### What the fits predict at the inferred zeros

Mean P(y > 0) at the fitted inferred zeros:

| class | production | M4 | M1b_M4 |
|---|---|---|---|
| own group | 0.102 | 0.101 | 0.248 |
| 2+ groups | 0.060 | 0.053 | 0.211 |
| 1 group | 0.062 | 0.059 | 0.221 |
| none present | 0.014 | 0.037 | 0.140 |

Neither fit separates the "2+ groups" zeros (from complete lists) from the
"1 group" zeros (M4 0.053 against 0.059, M1b_M4 0.211 against 0.221), though
the nearby lists find the species more often around the latter (0.15 against
0.10). M1b_M4 is 2.5–4 times M4 in every class. Against the nearby lists
(zeros with 3+ lists):
- source never records the group: funestus nearby 0.56, M4 0.27, M1b_M4 0.53;
  pharoensis 0.36, 0.085, 0.27; the low-data species nearby 0.03–0.07, M4
  0.02–0.03, M1b_M4 0.12–0.18;
- source records the group, the gambiae complex: gambiae nearby 0.08, M4 0.25,
  M1b_M4 0.51; coluzzii 0.03, 0.19, 0.47.

So M4 is close to the local evidence for the rare species and too low for the
common ones where the source never records them; M1b_M4 is closer for the
common ones and too high for the rare. Where the source does record the
complex, both are above the local evidence, M1b_M4 far above. No single weight
is right for all of these, which is what a blanket weight can't fix.
(`audit_fitted_inferred_ppos_vs_nearby_by_species.csv`; the comparison is
rough: the fits' P(y > 0) is for that record's method and the nearby share is
for other methods and dates.)

### Candidate rules

Fitted inferred zeros each rule would drop (of 79,749):
- **R1**: "1 group" zeros whose source never records the group: 43,873 (55%);
- **R2**: zeros whose source never records the group: 58,924 (74%);
- **R3**: all "1 group" zeros: 45,996 (58%).

Under R2: funestus 93%, coustani 92%, nili 95%, pharoensis 96%, ziemanni 88%;
the gambiae complex 10–24%; and of the low-data species, 97–99% for
maculipalpis, moucheti, pretoriensis and squamosus, 66–67% for leesoni and
rivulorum, 10–11% for melas, merus and quadriannulatus
(`audit_rules_by_species.csv`). For the low-data singletons that removes
mostly zeros that are probably right (the species is rare there), which is
consistent with `_noinf` (all inferred rows dropped) having hurt them
(`data.md`). A rule that drops a zero only where the source never records the
group **and** other sources find the species nearby would keep those, but it
uses the nearby presences twice: scores near those presences would then favour
it in-sample whatever its merit.

By sampling method (`check_audit_by_method.csv`): "other" (32,608, all PA) and
indoor resting (`hri`, 20,189) hold 66% of the fitted inferred zeros. The share
whose source never records the group is 0.62 (outdoor resting) to 0.77 (`hri`),
the nearby share 0.06–0.13, and M4's mean P(y > 0) 0.05–0.08 (M1b_M4
0.16–0.27), with no method standing out.

Other tables: `audit_fitted_inferred_by_source.csv` (5 of the 15 sources with
most inferred zeros recorded species of only one group at all their
location-dates: 4466, 4097, 1002505, 1002508, 1001659, 4,208 zeros between
them), `audit_fitted_inferred_by_country.csv` (Kenya 9,046, Cameroon 7,943,
Madagascar 7,199, Burkina Faso 6,281, Tanzania 5,981 the most),
`audit_rules_by_species.csv`, `audit_nearby_complete_lists_by_species_class.csv`
and its figure.

## 3. Catch per HLC (`07_followup_eval.R`, `10_catch_hlc.R`)

Under NB1 (production) a record's expected count is λ′ = λ × offset (method
effect in), so λ × offset is the catch per HLC. Under the hurdle,
E[y] = P(y > 0) × (mean positive catch), with P(y > 0) = 1 − e^(−λ′) and the
mean positive catch = λ′ / (1 − (1 + γ)^(−λ′/γ)).

**The hurdle's mean positive catch does not vary over space.** Inside each
fit's range it is the log-series mean γ/ln(1 + γ): between the 5th and 95th
percentile of pixels it changes by at most 3.6% (melas, M1b_M4), and by under
1% for 32 of the 36 species-fit pairs
(`catch_hurdle_positive_mean_over_range.csv`). M4: arabiensis 269, funestus
840, gambiae 263, coluzzii 87, leesoni 15. λ′ (median over draws) runs from
0.001 to 9 over those pixels (5th to 95th percentiles, all species), against
log-series means of 13–844, so the
zero-truncated NB1 is close to a logarithmic distribution whose mean depends on
γ alone. Consequences:
- **catch per HLC = P(y > 0) × a constant per species.** All its spatial
  variation comes from how often a catch happens, and it can never exceed the
  log-series mean (840 for funestus) anywhere;
- the size of a catch depends on nothing in the model: not λ, not the source
  (ζ), not the method. That is why ζ made no difference in section 1;
- **γ is set by the largest counts, of any method.** It is the log-series fit
  to all of a species' positive counts, whatever their method and duration:
  funestus's γ is 7,497, the log-series fit to its 529 positive counts gives
  7,602, and without its largest count (342,645 in one indoor CDC light trap)
  1,485. Its log-series mean is 840, or 203 without that count. Arabiensis 2,050
  (1,439 without its 51,453), gambiae 1,999 (1,445 without its 11,268)
  (`check_hurdle_gamma_and_largest_count.csv`);
- the earlier statement "expected catch is λ times a per-species factor
  γ/ln(1 + γ)" (count_options.md, and my earlier summary message) holds only
  where λ′ is well below 1. In these fits E[y] = (1 − e^(−λ′)) × γ/ln(1 + γ),
  which saturates as λ′ grows: at λ′ = 3 it is a third of λ′ × γ/ln(1 + γ).

Maps (`figures/catch_hlc/`): `catch_hlc_<fit>.png` (log10 catch per indoor HLC,
scaled by the expert offset and 1 − bare as `pred_lambda` is),
`catch_hlc_focal.png`, `catch_ratio_<fit>.png` (against production). Rasters in
`maps/<fit>_catch_hlc.tif` (posterior median), `_catch_hlc_mean.tif`,
`_lambda_offset_hlc.tif`.

Against production, inside either fit's range (`catch_ratio_vs_production.csv`):
- M4's catch per HLC is ×6.7 (leesoni) to ×298 (funestus) production's;
  arabiensis ×82, gambiae ×86. Within a species the pattern is close to
  production's: Spearman 0.84 (funestus) to 0.999.
- M1b_M4: ×35 (merus) to ×654 (coustani); funestus ×463, arabiensis ×95,
  gambiae ×132. Spearman 0.59–0.98.

**Against the reported HLC counts**, each fit's E[y] at the record (its
method, offset and date) with ζ at 0. Observed ÷ predicted, summed over the
records (`catch_hlc_records_observed_vs_predicted.csv`,
`check_hlc_level_robust.csv`):

| HLC count records | n | production | M4 | M1b_M4 |
|---|---|---|---|---|
| all | 2,069 | 52.9 | 1.04 | 0.77 |
| all, the top 1% of counts (above 1,844) dropped | 2,048 | 21.0 | 0.41 | 0.31 |
| study_months 0.5 (a single collection; 58% of them) | 1,207 | 6.8 | 0.15 | 0.12 |
| study_months 0.5, top 1% dropped | 1,204 | 4.5 | 0.10 | 0.08 |
| study_months 0.5: arabiensis | 417 | 4.2 | 0.17 | 0.16 |
| study_months 0.5: funestus | 318 | 4.4 | 0.05 | 0.04 |
| study_months 0.5: gambiae | 33 | 10.6 | 0.23 | 0.21 |

- **Correction (29 Nov): the hurdles do not get the HLC catch level
  right.** Over all HLC records their sums come out near 1 (first row), and
  the first version of this note said so. But a few large counts from long
  spans carry those sums (arabiensis's 51,453 over 31 months, for one). On
  single collections the hurdle fits predict 7–13 times the observed catch
  (funestus 20–24 times), and production 4.5–6.8 times too little. Both miss
  the catch of one HLC by similar factors, in opposite directions.
- **The hurdle's two parts err differently** (`sizecv_hurdle_parts_hlc.csv`).
  At the single-collection HLC records the chance of a catch is about right
  (observed 38.9%, M4 37.1%, M1b_M4 47.9%, production 8.1%; arabiensis 40.3%
  against M4's 52.6%). But the catches are smaller than predicted: only 30% of
  them lie above their predictive median given a catch (50% if calibrated;
  production 56%). Over all HLC records, long spans included, M4 predicts too
  few catches (31.9% against 51.7%), and 42–43% of the catches lie above their
  median. So M4's size of a single collection's catch is too large, and its
  chance of a catch over a long span too small; in the sums the two offset.
- **The production fit's λ is not catch per average HLC either.** It predicts
  4.5–6.8 times too little on single collections, and 21–53 times too little
  over all HLC records. The 2026-11-25 analysis found Σcount/Σμ = 36.2 over all
  counts, 4.78 without the largest 1% (`extras/count_misfit/README.md`). The PA
  records set λ's level.
- Across records (`hlc_calibration.png`, deciles of each fit's prediction over
  all HLC records) M4's predicted means run 0.13–617 and the observed 14–338,
  with no trend over deciles 4–10 (152, 113, 91, 338, 216, 250, 112). The
  observed share above 0 is 26% in the lowest decile and 43–73% in the others;
  M4 predicts 0.3% to 86%.
- 58% of the HLC count records span 0.5 study months (the shortest recorded);
  the longest 126.

So under the user's constraint (λ is catch per average HLC, mapped as now):
production's λ is several times too low for it even on single collections. The
hurdles' λ is the occurrence intensity, and their catch per HLC is the
occurrence map times one log-series mean per species. That mean is too large
for a single collection because it pools every method and duration. Section 4
shows why the pattern can't do better with these data, and how to fix the
level.

## 4. Alternatives (proposals; nothing fitted)

Worked out with the advisor model, from cheap checks: maximum likelihood on
values already computed, no greta and no fit images. Scripts
`11_checks.R`, `12_size_occurrence_profiles.R`, `13_size_cv.R` and
`14_headline_checks.R`; tables `check_*`, `profile_*`, `sizecv_*` and
`headline_*`. Where a term could win by fitting
sources, it is scored on held-out sources (grouped 5-fold cross-validation, 228
sources). The profiles hold M4's λ′ at its posterior mean, so they give
directions, not sizes.

### What the checks show

1. **The size of a catch doesn't follow the occurrence intensity.** Take the
   positive counts within a source and species. log(count) against M4's log λ′
   has slope 0.047 (SE 0.015; `check_size_vs_lambda.csv`), though log λ′
   varies there with SD 1.7. A 10-fold higher λ′ goes with 1.1-fold larger
   catches. It is not dilution where occurrence saturates, nor method: within
   source × species × method the slope is 0.035 (SE 0.013), 0.039 (0.017)
   where M4's P(y > 0) < 0.5 and 0.028 (0.018) where < 0.3, with log λ′
   varying with SD 1.6–1.8 (`headline_size_vs_lambda_unsaturated.csv`). Added
   to a size model, λ′ gets slope 0.067 and raises the log-likelihood by 5
   (`profile_size_models.csv`, S4). So a model that fits
   these sizes gives a catch-per-HLC map that is the occurrence map times a
   per-species constant: its pattern is P(catch), which saturates as P → 1,
   and only the level can be fixed. A family that ties the size to λ′ either
   fails on the sizes (NB1 in production: catches far too small) or fits them
   by moving the level (NB2: M3's λ rose ×22 to ×4.6 million). Untested: whether size follows covariate directions
   other than λ′, which would need a second linear predictor for size.
2. **M4's size part is one log-series per species, pooled over methods and
   durations,** with γ set by the largest counts (section 3). Its mean catch
   given a catch is 269 (arabiensis), 840 (funestus) and 263 (gambiae) at M4's
   γ, and 277, 881 and 278 refitted by maximum likelihood to the positives
   with a duration (S0 below). Observed at single-collection indoor HLC
   records: 26.5, 41.1 and 109.1 (70, 62 and 12 catches)
   (`sizecv_anchor_hlc_positive_size.csv`).
3. **Method and duration explain much of the size; the family doesn't.**
   Positive counts with a duration (2,301), all species fitted jointly
   (`profile_size_models.csv`; held out by source, `sizecv_heldout_by_model.csv`):

   | size model | parameters | log-lik | held out, vs S0 (SE over sources) |
   |---|---|---|---|
   | S0: log-series per species (M4's) | 18 | −11,725 | 0 |
   | S0m: + method on log γ | 25 | (held out only) | −109 (153) |
   | S0b: + method + log duration on log γ | 26 | −11,469 | **+254 (124)** |
   | S1: zero-truncated NB2 per species | 36 | −11,719 | −298 (137) |
   | S2: S1 + method | 43 | −11,578 | −307 (287) |
   | S3: S2 + log duration | 44 | −11,438 | −70 (202) |

   - Only S0b beats M4's size part on held-out sources, by about 2 SE. Method
     alone doesn't (duration adds +363, SE 197, over S0m). A two-parameter
     family overfits.
   - S0b's duration slope on log γ is 0.69 per log unit: from 0.5 to 12 months
     γ × 8.9 and the mean catch given a catch × 6.4
     (`headline_s0b_factors_on_mean_catch.csv`). But
     within a source and species, log(positive count) against log duration has
     slope 0.054 (SE 0.061, 72 groups; `check_duration_within_source.csv`). So
     duration separates sources, probably those reporting totals over a study
     from those reporting a collection, rather than measuring effort. The
     README's 0.57 within sources pooled the species of a source and used
     log(count/μ); within source × species the slope is near 0. It still helps
     to predict a new source's catches, which is what held-out scoring
     measures.
   - Method effects on log γ (against indoor HLC): HLC unknown position 1.52,
     CDC light trap indoor 2.73, others 0.06–0.71
     (`sizecv_coefficients_with_without_max.csv`). On the mean catch given a
     catch: HLC unknown × 3.6, CDC light trap indoor × 10, the others × 1.05–1.8
     (`headline_s0b_factors_on_mean_catch.csv`). Without each species' largest
     count the indoor CDC light trap's effect falls to 0.37 and HLC unknown's to
     1.14. **The indoor CDC light trap's effect (γ × 15) is the funestus 342,645
     record alone.**
   - With method and duration, the mean catch given a catch for those
     single-collection indoor HLC records is 45.0, 55.6 and 44.6 (S0b), and
     42.4, 52.0 and 42.5 (S3). Without each species' largest count, S3 gives
     45.5, 51.8 and 43.0.
4. **Duration matters for whether anything is caught, but the inferred zeros
   resist it.**
   - Within a source and species, the share of reported counts with a catch
     rises by 0.088 per log-month (SE 0.008, 103 groups): +0.28 from 0.5 to 12
     months.
   - With M4's λ′ held fixed, the reported counts want λ′ × (months/0.5)^0.49
     (level shift −0.08; +601 log-lik) (`profile_occurrence_duration.csv`).
   - At that slope the inferred zeros lose 9,577 log-lik units; at the level
     shift alone they gain 491 (`sizecv_inferred_at_counts_fit.csv`). All the
     occurrence data together settle at a slope of 0.13.
   - The reported PA records barely depend on duration (within-source slope
     0.005, SE 0.004). With M4 held fixed they want λ′ × 4.4 (a level shift of
     1.49), which the inferred zeros resist. That is the M4 / M1b_M4 tension
     again (the PA residuals of section 1), not new evidence.
5. **Method effects per species: weak.** Adding a species × method interaction
   to the residuals adds 0.06–0.09 of R² for counts and 0.02 for PA
   (`check_species_method_interaction.csv`). It is confounded with source: a
   method is often used for a species by a few sources only.

### Proposals, in order of evidence

**A. The hurdle's size part gets its own terms.** Recommended first. It doesn't
depend on the inferred-zero decision.

y | y > 0 ~ log-series (the limit M4 already reaches), with

log γ_i = log γ_s + ν_m[i] + δ log(study_months_i / 0.5) + ζ_j[i],
ζ_j = σ_ζ z_j, z_j ~ N(0, 1), σ_ζ ~ N⁺(0, 1)

- ν_m is a size effect per sampling method (indoor HLC = 0), separate from ρ_m,
  the occurrence method effect.
- ζ moves from μ, where the log-series part ignores it, to log γ, where the
  sizes identify it, so its SD can be estimated. That is M2's idea, made
  identifiable.
- In greta: γ becomes a per-record vector, and the positives' zeros-trick term
  becomes the log-series log pmf, y log(γ/(1 + γ)) − log y − log log(1 + γ).
  The occurrence part is untouched, so λ, p and the ranges should match M4's
  (or M1b_M4's) up to MCMC noise. Missing study_months (213 of 4,397 reported
  counts) need a rule: 0.5, or an indicator.
- **Catch per indoor HLC** (a single collection, the median source):
  (1 − e^(−λ·offset)) × γ*/ln(1 + γ*), with log γ* = log γ_s. The mean source is
  higher, by a factor that comes from the fitted σ_ζ (about E[e^ζ], damped by
  the log). The map has to say which it shows.
- Expected from the profiles, which have no ζ: a mean catch given a catch of
  about 45, 56 and 45 for arabiensis, funestus and gambiae at a single indoor
  HLC, against M4's 269, 840 and 263.
- **In-sample check at the single-collection HLC records**
  (`headline_proposal_A_single_collection_hlc.csv`): M4's chance of a catch
  times S0b's mean catch given a catch for each record's method.
  - Observed ÷ predicted: 1.11 against M4's 0.15 (1,207 records), and 0.54
    against 0.07 without the top 1% of these counts. Arabiensis 0.81, funestus
    0.69, gambiae 0.93 (M4 0.17, 0.05, 0.23); indoor HLC alone 0.83 (M4 0.09).
  - Catches above their predictive median given a catch: 53% (M4 30%; 50% if
    calibrated).
  - It is in-sample, and S0b was fitted to these positives among others, so it
    shows that A can reach the level, not that it will out of sample.
- Data, not model: the indoor CDC light-trap size effect is one record
  (funestus 342,645), already on the AGENTS.md list of records to check.
  Checking it is better than modelling it.

**B. Duration in the occurrence part.** Only together with C. log λ′_i gets
+ δ_occ log(study_months_i / 0.5) for every record with a duration (count
occurrence, PA, inferred zeros); the maps at 0.5 months. The reported counts
support it (finding 4). But with the inferred zeros as they are, a joint fit
would settle near δ_occ ≈ 0.13, because long-span inferred zeros press harder
on λ′. So its value depends on C.

**C. Inferred zeros by class.** This is the refit the user declined, so it is
listed for their decision. At an inferred zero,
P(y = 0) = 1 − r_c (1 − e^(−λ′)), where r_c is a reporting probability per
class: r = 1 is M4, and r = 0 drops the zero.
- The class comes from the data alone: whether the zero's source records the
  zero's group anywhere (R2's flag). It should not use the nearby lists, which
  would use the presences twice.
- r_c is identified only where λ′ is high, so mostly by the common species
  (funestus, pharoensis). A single r for "source never records the group" would
  discount the low-data species' zeros too, which the audit finds mostly right
  (nearby share 0.03–0.07). So the options are:
  - r per class × group (gambiae complex, funestus group, the others);
  - a prior that keeps r near 1 unless the data say otherwise.
- It nests M4 and rule R2, and replaces M1b's single weight with values the
  data set per class.
- Judge it on held-out reported records (by source). In-sample, any discount
  of the inferred zeros scores better near presences.

**D. Not recommended.**
- **NB2 or PLN with λ shared by occurrence and size** (M3; the PLN profile):
  sizes don't follow λ′ (finding 1), so the level runs away.
- **Freeing ζ's SD under the current hurdle** (M2_M4): ζ is unidentified there
  (sections 1 and 3). Under A, ζ moves to the size part.
- **A two-parameter size distribution (zero-truncated NB2)**: held out, it is
  worse than the log-series, with or without method and duration (finding 3).
- **Method effects per species**: weak, and confounded with source (finding 5).
- **A spatial random field**: the residuals' Moran's I (0.18–0.28) uses each
  record's 8 nearest records, often at the same coordinates and from the same
  source. So it mostly measures source clustering (49% of the positive counts'
  log-gap variance is between sources), not a spatial process the covariates
  miss.

### Suggested order

1. A on M4, and on M1b_M4 if the user wants the pair (reduced length first, as
   before). Only the size part changes, so it can be compared with the existing
   fits on the reported positives and on catch per HLC, and it doesn't wait for
   the inferred-zero decision. Not prepared or fitted here: "add no further
   variants without asking" stands.
2. If the user revisits the inferred zeros: C, and B with it.

### What is inconclusive

- A's held-out gain is about 2 SE (254, SE 124; 5 folds of about 46 sources).
  The duration term is a between-source effect, and may reflect reporting
  (totals against single collections) rather than effort.
- The occurrence profiles hold M4's λ′ fixed, so they give directions, not
  sizes. B's slope in a real fit could differ.
- Whether size follows covariates other than λ′ is untested.
- ζ (free SD) and the duration term were never fitted together. Duration acts
  between sources, so a free source SD may absorb much of it and move the
  single-collection level that A maps.
- Single-collection indoor HLC catches are few for gambiae (12), so its
  observed mean (109.1) is loose.

## Files

- Scripts (new, `extras/count_options/`):
  - `07_followup_eval.R`: per-record values and catch rasters, one fit per
    process;
  - `08_residual_maps.R`, `09_inferred_audit.R`, `10_catch_hlc.R`;
  - `11_checks.R`: HLC level robustness, γ, size against λ′, duration, species
    × method, audit additions;
  - `12_size_occurrence_profiles.R`: size models, occurrence duration profile;
  - `13_size_cv.R`: size models held out by source, coefficients without the
    largest counts, the like-for-like anchor, the hurdle's two parts, the
    inferred zeros at the counts' fit;
  - `14_headline_checks.R`: size against λ′ away from saturation and within
    method, proposal A at the single-collection HLC records, S0b's terms as
    factors on the mean catch.
- Outputs: `outputs/model_comparison/20261128_followup/` (`cache/`, `maps/`,
  `tables/`, `figures/`, `logs/`).
