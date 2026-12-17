# Count-model options: plan (approved 2026-11-26 ~18:45) and results

Read when working on the count misfit or the comparison of count/likelihood
options. Progress, the queue and usage are in `count_options_progress.md`. The
misfit itself: `model.md` ("Known misfit") and `extras/count_misfit/README.md`.

**Follow-up (28-29 Nov 2026), in `count_followup.md`:** spatial residual maps of
the full-length fits, an audit of the inferred zeros, catch per HLC, and
proposed alternatives. It corrects the expected catch under the hurdle stated
below (see the notes dated 29 Nov).

**Aim.** Positive counts are under-predicted, worst for arabiensis, funestus and
gambiae. Test a few single changes to the count model against a reduced refit of
the current model (M0), then at most two combinations. λ stays the latent
abundance surface, predicted and mapped as now.

## Terms

- **λ′** (lambda-dash): λ × e^ρ, the rate a record sees under its sampling
  method. ρ = `sampling_re`, one per method, shared by all species.
- **μ**: a count record's mean, λ′ × e^ζ. ζ = the per-source count effect.
- **Inferred record**: a zero added for a species not recorded at a
  location-date (source × method × detailed method × location × start date ×
  duration) where others were recorded. Inferred count zeros: 13,943. Inferred
  PA absences: 65,806. Reported (not inferred): counts 4,397 (2,436 above 0),
  PA 13,189 (12,127 present).
- **Common rows**: the rows every fit sees. That is the reported counts (4,397)
  and reported PA (13,189), the presence-only records (3,468) and the background
  rows (249 points × 18 species). M1a drops the inferred rows, so elpd is
  compared only on these.
- **elpd_loo**: expected log predictive density of a record as if left out
  (PSIS-LOO). Higher is better; differences are summed over common rows. SE is
  √n × SD of the pointwise differences. **Pareto k** > 0.7 marks rows where the
  approximation is unreliable.
- **PIT** (randomised): where an observed count falls in its predictive
  distribution, jittered within the count's step. Uniform on 0–1 if the model
  is calibrated. A record is inside the central q interval if |PIT − 0.5| ≤ q/2.

## Base model (M0): `fit_model_multispecies_pp_count()`

log λ[l,s] = α_s + x_l β_s + log offset_l; λ′ = λ e^ρ[m]; μ = λ′ e^ζ[j]

| data | likelihood | per-row log-likelihood |
|---|---|---|
| counts | NB1: size = μ/γ_s, prob = 1/(1+γ_s); var = μ(1+γ_s); γ_s ~ Exp(3.0) | `dnbinom(y, size, prob, log = TRUE)` |
| PA | Bernoulli, P(y=1) = 1 − e^(−λ′) (log λ′ clamped as `logit_icloglog_safe()`) | log(1 − e^(−λ′)) or −λ′ |
| PO + bg | Poisson, mean λ′ × bias × weight; bg take ρ averaged over the methods' shares | `dpois` |

ζ_j = 0.1 z_j, z_j ~ N(0, 1), over the 274 count sources.

## Variants (each one change against M0)

All are `co_fit_model()` in `extras/count_options/co_fit_model.R`. It is a copy
of the pipeline function with switches; with the defaults it is M0. The
pipeline's function is not touched, so `model_fit` stays current.

### M1a: drop all inferred records

Same likelihoods. The 13,943 inferred count zeros and 65,806 inferred PA
absences are removed before the model is built. The methods' shares `sm_prop`,
which weight the background points' method effect, are recomputed from the
rows kept, because they come from the data the fit sees. The design rows are
unchanged, since every inferred record shares its location-date with a
reported one. Maps as M0.

### M1b: inferred records down-weighted (w = 0.1)

Feasible, and exact without a custom density. Every inferred record is a zero,
and under both M0 likelihoods log P(0) is linear in the mean:

- PA: log P(0) = −λ′;
- NB1: log P(0) = −(μ/γ) log(1+γ), with γ fixed per species.

So w × log P(0 | mean) = log P(0 | w × mean), and adding log w to an inferred
row's log mean gives it weight w. Per-row log-likelihood is then w ×
the M0 value. The common rows are unweighted. **This holds only for M0's
likelihoods and M4's occurrence part, not for NB2 (M3)**, so M1b is not to be
combined with M3.

### M2: ζ's SD estimated

ζ_j = σ_ζ z_j, z_j ~ N(0, 1), σ_ζ ~ N+(0, 1). Non-centred, as now; nothing
else changes. The prior follows the model's other SDs. With 274 sources the
data should dominate: the 2026-11-25 analysis put the between-source SD of
log(count/μ) at 2.5. ζ is not in the maps. One cost: e^ζ has mean e^(σ_ζ²/2),
so with σ_ζ ≈ 2.5 the average count multiplier is ≈ 23 even though ζ has
median 0. That is how M2 can lift the count level without touching λ.

### M3: NB2 with the matching PA link (chosen over Poisson-lognormal)

- counts: NB2, size = k_s, prob = k_s/(k_s + μ); var = μ + μ²/k_s;
  P(0) = (1 + μ/k_s)^(−k_s)
- PA: P(y=1) = 1 − (1 + λ′/k_s)^(−k_s), the NB2 chance of a catch with no ζ.
  In greta, logit P = `logit_icloglog(log u)` with u = k_s log(1 + λ′/k_s)
  (stable softplus, clamped). As k → ∞ it is M0's cloglog.
- prior: **log k_s ~ N(−2, 2)** (95% k in 0.003–7), replacing γ's Exp(3.0),
  which doesn't apply to k. It is wide on purpose: see the check below.
- PO + bg: unchanged.
- per-row log-likelihood: `dnbinom(y, size = k, mu = μ, log = TRUE)`; PA the
  Bernoulli on the link above.
- **In greta the NB2 log pmf is written out in log space** and enters by the
  zeros trick (as M4's positives):
  lgamma(y+k) − lgamma(k) − lgamma(y+1) − k·log1pe(log μ − log k) −
  y·log1pe(log k − log μ). greta's `negative_binomial()` takes
  prob = k/(k+μ), and once μ/k passes ~1e16, which NB2's raised level reaches,
  1 − prob rounds to 1 and the log density to −Inf: with the starting values
  below, every proposal was rejected. Matches R's `dnbinom()` to 2e-11
  (relative).
- λ is the NB2 mean catch per indoor HLC. The p map uses this link:
  p = 1 − (1 + λ/k)^(−k).

**The cheap check** (`extras/count_options/00_cheap_check_family.R`, 70 s,
read-only on the 2026-11-22 fit's draws). It holds each record's log λ′ at its
posterior mean. Per species it then fits a level shift c, shared by PA and
counts as α is, plus the dispersion, to the joint PA + count log-likelihood.
Totals over species (higher is better):

| | structure | total | PA | counts | predicted share of reported counts > 0 (observed 0.554) |
|---|---|---|---|---|---|
| A | M0: cloglog + NB1 | −53,082 | −28,279 | −24,802 | 0.058 |
| B | NB2 + NB2 link | −41,676 | −21,705 | −19,971 | 0.328 |
| C | PLN + PLN link | −39,644 | −21,112 | −18,532 | 0.356 |
| D | hurdle: cloglog + ZT-NB1 | −48,726 | −28,363 | −20,364 | 0.376 |
| E | hurdle: cloglog + ZT-NB2 | −50,100 | −28,362 | −21,738 | 0.376 |

- The matching links help **PA as well as counts** (+6,600 to +7,200 on PA):
  a link that saturates slowly fits the presence data better than cloglog.
- PLN beats NB2 for 17 of 18 species (merus ties), by 2,032 in total.
- **Why NB2 anyway:**
  - It closes 85% of the gap between A and C (11,406 of 13,438).
  - Both its parts are closed-form in greta, with no extra latent dimensions.
  - PLN needs a latent effect per count record (18,340 extra dimensions) or a
    quadrature. Its PA link always needs a quadrature, and fixed-node
    quadrature is inaccurate for counts at σ = 3–22 (the 2026-11-25 analysis
    needed adaptive nodes). A reduced run would not mix with 18k latents.
  - Under PLN's mean parameterisation the level runs away: c reaches 72.8
    (coustani) and 195 (quadriannulatus), since mean = median × e^(σ²/2). So
    λ would stop meaning a catch.
- **Expect λ's level to rise under M3.** In the check, k is 0.0019–0.062 and c
  is 2.5 (merus) to 15.0 (pharoensis). With so small a k, the NB2 mean is set
  by rare large catches. Within a species the pattern can hold while its level
  jumps, and levels between species shift by up to e^12. The abundance-ratio
  maps will be shown both raw and normalised per species, so a level change is
  not read as a pattern change.

### M4: hurdle (zero-truncated, not zero-inflated)

- occurrence, every count record: P(y > 0) = 1 − e^(−λ′), the PA likelihood's
  link with the same λ′ and no ζ. A count record's zero/non-zero part is
  exactly a PA record.
- size, the positives: y | y > 0 ~ zero-truncated NB1 with **parent** mean
  μ = λ′ e^ζ and γ_s:

  P(y) = NB1(y; μ, γ_s) / (1 − (1+γ_s)^(−μ/γ_s)),
  E[y | y > 0] = μ / (1 − P₀(μ)).

  μ has to be the parent (untruncated) mean: a truncated count's own mean is
  above 1, and most count records have μ < 1.
- per-row log-likelihood: zero, −λ′; positive, log(1 − e^(−λ′)) + the
  zero-truncated log pmf. In greta the truncated part enters by the "zeros
  trick": a 0 observed from Poisson(−lp + 1e-8) adds lp − 1e-8, since greta
  has no truncated discrete distributions.
- **Why a hurdle, not zero-inflation:**
  - A hurdle keeps P(y > 0) for a count record equal to a PA record's
    P(present) under the same λ′ and method. Zero-inflation would give count
    records a different chance of a catch from PA records.
  - Zero-inflation splits zeros into "absent" and "present but not caught".
    Nothing in these data (no effort, no repeat visits) separates the two.
- **What separates occurrence from size (identifiability):**
  - Occurrence sees λ′ only.
  - Size sees μ = λ′ e^ζ, and γ_s.
  - λ′ is shared. ζ (counts only) and γ_s (positives only) are what let size
    differ from occurrence.
  - With μ/γ small, E[y | y > 0] ≈ γ/ln(1+γ): γ sets the typical catch size
    almost independently of λ.
  - With ζ's SD fixed at 0.1, γ is the only free part, so in M4 the sizes
    barely inform λ. λ stays the occurrence intensity, on the detection scale
    where M0's λ already sits. The expected catch is ≈ λ′ × γ/ln(1+γ) when λ′
    is small. Maps of λ and p = 1 − e^(−λ) as M0.
- **γ prior: a decision for you.** In the check (model D), the positives alone
  want γ of 38 (leesoni) to 7,590 (funestus): arabiensis 2,080, gambiae 1,990.
  At those values the truncated NB1 is close to a log-series. Exp(3.0) costs 3
  log-likelihood units per unit of γ, so:
  - (a) keep γ ~ Exp(3.0): the pure single change. Occurrence doesn't involve
    γ, so the main fix (how often there is a catch) is tested either way, but
    the size part is judged under a prior known to bind;
  - (b) **log γ_s ~ N(3, 2)** (median 20, 95% 0.4–1,000), wide like M3's.
    **Recommended**: otherwise M4's size calibration mostly tests the prior.

### Combinations (after the single changes)

At most two, chosen on the singles' results. Likely M2 + M4 (ζ able to carry
the source effects that make up M4's sizes) or M2 + M3. Not M1b with M3 (the
weighting needs log P(0) linear in the mean; `co_fit_model()` stops on it).
Defined in `run_fit.R` and smoke-tested, so the choice is not limited by what
is ready: M2_M4, M2_M3, M1a_M4, M1a_M3, M1b_M4. Combination 1 is chosen once
M1a is scored, combination 2 once M1b is, so the fit queue never stands idle.

**After M2 (02:40, 27 Nov): M2_M4 and M2_M3 dropped.** Three reasons:
- M2 did not converge in 800 iterations (R-hat ≈ 5).
- Its count gain is in per-source effects, not in λ (see M2's results).
- Adding M3's weakly identified level on top would give a fit this run
  length cannot resolve.

The candidates are now M1a_M4, M1a_M3 and M1b_M4.

**After M1a (03:25):** M1a_M4 was queued at first, because M1a and the count
families help different species. It was then held, for two reasons:
- M1a over-predicts presence at reported absences.
- It predicts presence at most of the inferred absences.

So the handling of inferred records is the open question, and M1b answers
it. Combination 1 is chosen when the M1b fit ends, from its ζ = 0 count
metrics and its predictions at inferred absences. Combination 2 is chosen
once M1b is scored.

**After the M1b fit (04:13): combination 1 is M1b_M4.** With ζ = 0, M1b
predicts 15.6% of reported counts above 0, keeping about 37% of M1a's gain
(M0 6.7%, M1a 30.8%). Its P(present) at the inferred absences is 0.255,
nearer M0's 0.076 than M1a's 0.66, though it is in-sample for M1b. So M1b_M4
tests the hurdle with the inferred zeros kept but down-weighted. M1a_M4 is
held as a candidate for combination 2.

**After M1b was scored (04:33): combination 2 is M1a_M4**, released from
hold. With M1b_M4 it completes a grid: {M0, M1b, M1a} for the inferred
records (w = 1, 0.1, 0) × {NB1, hurdle} for the counts. That shows whether
the hurdle's gain on the focal species and the large counts adds to the
gain from handling the inferred records. M1a_M3 was not run, because M3's λ
loses its scale and its PA link caps P(present).

## Simulation checks (M3, M4), 2026-11-26

`extras/count_options/01_sim_check.R` + `01b_sim_summary.R`; results in
`outputs/model_comparison/20261126/simcheck/`. Three species (arabiensis,
funestus, gambiae) at their real records, locations, methods and sources.
Count and PA records simulated from known parameters: β, ρ from the full fit's
posterior means; α that plus the cheap check's shift; dispersion the cheap
check's; ζ = 0.1·N(0, 1). PO and background records kept as observed (their
likelihood is unchanged). Fitted with `co_fit_model()`, 4 chains, 300 + 300,
starting values as above except the dispersion, which starts at its prior
mean. α is not identified apart from the land-cover coefficients (the nine
class proportions sum to nearly 1), so the identified quantities are checked:
the linear predictor at the records and the implied shares.

| | M3 (NB2) | M4 (hurdle) |
|---|---|---|
| R-hat max (all parameters) | 1.17 | 1.42 |
| dispersion, log scale: true / posterior mean (arab., fun., gamb.) | k: −2.78/−2.96, −3.51/−3.64, −2.78/−2.81 | γ: 7.64/7.47, 8.93/8.81, 7.60/8.14 |
| ρ (9 methods) inside 90% interval | 4 of 9 | 9 of 9 |
| record-level log μ, correlation with truth | 0.79–0.93 | 0.98–0.997 |
| species mean log μ: true / posterior | 12.3/14.0, 11.6/12.3, 11.2/11.7 | −0.86/−1.07, −1.80/−2.28, −1.85/−1.79 |
| share of counts > 0: true / posterior | 0.60/0.58, 0.36/0.34, 0.57/0.58 | 0.54/0.50, 0.36/0.30, 0.40/0.41 |
| share of PA present: true / posterior | 0.59/0.58, 0.35/0.33, 0.59/0.60 | 0.45/0.43, 0.25/0.23, 0.56/0.56 |

- Both likelihoods are implemented correctly: dispersions and shares are
  recovered, and the greta values match R's to ~1e-11 (smoke tests).
- **M3: NB2's mean level is weakly identified.** With k ≈ 0.03–0.06 the mean
  is set by rare large catches; the posterior mean log μ is 0.5–1.7 above the
  truth while the shares are right. Expect M3's λ level, and so its maps of λ,
  to be uncertain; its p maps and the shares are what it pins down.
- M4's funestus and arabiensis shares are 0.04–0.06 low, but so is the PA
  share in the same fit, whose likelihood is M0's: a short-run / prior
  effect (R-hat 1.42), not the hurdle.

## What is kept, in every variant

`sampling_re`, ζ, the offset, the bias term and the bioregion interactions;
the β, α, bias and ρ priors; "other"-method counts as PA; HMC(Lmin 5, Lmax 60).
λ = exp(α + xβ + log offset) everywhere. Maps as `predict_lambda()`: the median
over draws of λ for indoor HLC without the offset, and p from λ × offset
through the variant's own link (above). Masks and maxSSS thresholds come from
the pipeline functions on the store's inputs (read-only).

## How each fit is scored

Fits save a compact RDS: plain coda draws, the design, the records and
settings, not the environment image. Scoring is in R, from the draws: λ′, μ and
the per-row log-likelihood are rebuilt by each variant's formulas above. The
reconstruction is checked against greta's `calculate()` in the smoke tests to
~1e-12, and M0 through `co_fit_model()` against `os_record_loglik()`'s
formulas. 1,000 draws per fit, thinned evenly within chains. Computed for
reduced M0 and every variant alike:

- **Counts** (reported records, by species; focus arabiensis, funestus,
  gambiae):
  - predicted against observed P(y > 0);
  - coverage of the 50/90/99% central predictive intervals (from the PIT);
  - PIT histograms;
  - PIT and log(observed/predicted mean) by source and by method;
  - everything again without the 81 counts ≥ 1,000, plus each one's
    pointwise elpd (funestus 342,645 shown alone).
- **Counts with ζ = 0** (`03_count_zeta0.R`, added after M2): P(y > 0),
  coverage and PIT residual again with every source effect at 0, so the
  metric is what λ (the map) predicts for a catch from a new source. Each
  fit's own-ζ values are recomputed alongside and match the scored ones.
  Per chain: mean ζ and the share above 0, to check that unconverged chains
  agree.
- **Inferred records** (`04_inferred_check.R`, added after M1a): predicted
  share above 0 (counts) and P(present) (PA) at the inferred records. This
  is a diagnostic, not elpd, because these rows are not common to all fits.
  It is one-sided: M1a holds them out, and the other fits were fitted on
  them (M1b at w = 0.1). Evaluated at weight 1 with each source's ζ.
- **PSIS-LOO** on common rows, pointwise against reduced M0: overall, by data
  type and by species, with SE and the number of rows with Pareto k > 0.7.
- **PA calibration**: reported PA records binned by predicted p, against the
  observed share.
- **Maps** (10 km): log10 abundance ratio against reduced M0, raw and
  normalised per species (median, 5-95% spread over either fit's range);
  range change at each model's maxSSS threshold (area ratio, Jaccard).
- **Parameters** against M0: α, γ / k, σ_ζ, ρ (posterior median and 90%).
- **Convergence**: rank-normalised R-hat and bulk/tail ESS (`posterior`),
  and classic R-hat (`coda::gelman.diag`), by parameter group.
- **The yardstick**: every per-species table carries |M0b − M0| for the same
  species and quantity (`*_m0b_abs`) and a flag (`*_within_m0b`) where a
  variant's difference from M0 is no larger. Those differences are reported
  as noise. The SEs alone are not a yardstick: M0b's PA elpd differs from
  M0's by 7 SE.

## Run settings and timings

- **M0 timing** (2026-11-26, the pipeline's own function, full data, 20 chains,
  8 cores, 50 warm-up + 50 samples): model built in 3 s; warm-up 196 s
  (3.9 s/iteration, incl. graph tracing); sampling 316 s (6.3 s/iteration);
  8.7 min in all; R process ~2.2 GB. For scale, the full fit (40 chains, 3,000
  iterations, 9.1 h) ran at 10.9 s/iteration, i.e. 5.5 per 20 chains.
- **Reduced runs:** 20 chains, **500 warm-up + 300 samples**, everything else
  as `model_fit`. That is 800 iterations: ~85 min at the sampling rate, ~70 at
  the full fit's. M1a has the same design rows (the cost is mostly the design
  multiply), so it is probably not much faster. greta's static HMC draws
  L ~ U(5, 60) each iteration, so the cost per iteration doesn't depend on the
  variant.
- **Queue** (one fit at a time, since one fit already uses ~7 of the 8 cores):
  M0 (seed 1), M0b (seed 2), M4, M3, M2, M1a, M1b, then two combinations.
  Each fit is scored as soon as it finishes, by a second runner
  (`runs_score/`, ~10-15 min per fit, alongside the next fit).
  M0 took 90 min (19:24-20:54).
- Seven single fits ≈ 10 h. With approval by ~18:30 they end ~04:30, and the
  combinations ~07:30, before 12:00 Friday.
- **Before the fits:** a simulation check for M3 and M4 (small synthetic data,
  known parameters, recovered by `co_fit_model()`). Then smoke tests of every
  variant (2 chains × 20 + 20, full data, `check_draws` on, through the
  runner's own script): finite per-row log-likelihoods and predictions run.

## Running, files and safeguards

- Data: `model_data_spatial_cx` and the name vectors, exported once from the
  laptop store with `tar_read()` (read-only) to
  `outputs/model_comparison/20261126/inputs/inputs.rds`. The store holds the
  2026-11-21 data; the uncommitted `raw_data_file` change in `_targets.R` is
  not built and is not used.
- No targets pipeline is run. Every script sets `TAR_CONFIG` to a scratch
  config (`runs/_targets_scratch.yaml`), so nothing can write to `_targets/`.
  The Spartan meta is not involved.
- Detached runner: `nohup caffeinate -i bash extras/count_options/run_queue.sh
  outputs/model_comparison/20261126/runs &`. It works through `runs/queue.txt`;
  each job writes `runs/status/<job>.status` (queued / running / done / failed,
  start and end) and `runs/logs/<job>.log`.
- **`<run_tag>` for this comparison is `20261126`**, so outputs go to
  `outputs/model_comparison/20261126/` (git-ignored). The pipeline's `run_tag`
  stays `20261014`.
- Scripts: `extras/count_options/` (`co_fit_model.R`, `run_fit.R`,
  `run_queue.sh`, `00_cheap_check_family.R`, `01_sim_check.R`,
  `01b_sim_summary.R`, `co_score.R`, `score_fit.R`, `02_compare.R`,
  `03_count_zeta0.R`, `04_inferred_check.R`, `05_summary_table.R`).

## Decisions (the user, 2026-11-26 ~18:45)

1. Plan and run settings (20 chains, 500 + 300) approved.
2. M4's γ prior: log γ ~ N(3, 2).
3. M3: NB2 with log k ~ N(−2, 2).
4. M1b (w = 0.1) kept.
5. `<run_tag>` = 20261126.

## Starting values (added after approval, the same rule for every fit)

The first M3 simulation fit (3 species, 4 chains, 300 + 300, greta's default
random starting values) did not converge (R-hat max 646): NB2's α sits 8–13
above M0's, and M0's own α already range from −24 to +3. 500 warm-up
iterations from near 0 are not enough. So every reduced fit, M0 included,
starts its chains (`co_initials()` in `co_fit_model.R`, built in `run_fit.R`)
at:

- α: the full 2026-11-22 fit's posterior mean, plus the variant's level shift
  c from the cheap check (NB2: model B, 2.5 to 15.0; hurdle: model D, −0.7 to
  −0.1; 0 for the others), + N(0, 1) per chain and species; α's mean and SD
  from those;
- β_raw: the full fit's mean, + N(0, 0.5);
- the dispersion: NB1 the full fit's γ_nb mean, NB2 the cheap check's k,
  hurdle the cheap check's γ, each × exp(N(0, 0.5));
- the bias intercept γ: the full fit's mean minus c (so presence-only means
  start where the full fit's are; without this M3 rejected half its
  proposals), + N(0, 0.5); δ × exp(N(0, 0.2)); `sampling_re` + N(0, 0.2).

Starting values change only where the chains start. They do use the full fit,
so the reduced fits are closer to its posterior than a cold start would be.
The M0 started at 18:52 without them was stopped at 19:24 and restarted with
them (its partial log: `runs/logs/aborted/`).

Where ζ's SD is estimated (M2 and its combinations) it starts at M0's fixed
0.1 × exp(N(0, 0.2)) (added 22:40, before M2 started, after the M2 smoke test
had reached SDs of 10-13 from greta's default start in 20 iterations). ζ_raw
starts at greta's default in every fit.

## Results (reduced fits; filled in as each is compared)

Tables: `outputs/model_comparison/20261126/tables/`; figures: `.../figures/`;
`Rscript extras/count_options/02_compare.R outputs/model_comparison/20261126
M0 M0b <variants>` rebuilds both from the `*_score.rds` files.

### M0 against M0b (the yardstick)

M0 took 90 min, M0b 84 min (500 + 300, 20 chains). Convergence, reduced runs:
rank R-hat max 1.26 (M0) and 1.22 (M0b), in β_raw; α (17 of 18 over 1.1) and
`sampling_re` (9 of 9) mix slowest; minimum bulk ESS 59 and 68. γ_nb, γ, δ
and ζ are under 1.1. So all comparisons are between under-converged fits, and
M0b says how much that alone moves each number:

- elpd (M0b − M0): count + PA 9.1 (SE 4.7); counts 3.7 (4.7); PA 5.5 (0.75);
  PO + background 0.6 (3.8).
- Count metrics, largest M0b − M0 difference over species: predicted share
  of counts above 0, 0.0006; 50% coverage 0.001; 90% coverage 0.006; mean
  PIT residual 0.002; 99% coverage 0.023 (quadriannulatus: one record of 43).
- PA calibration: 92% of the reported (non-inferred) PA records are
  presences, so the binned error (ECE 0.39 in both) mostly says the predicted
  level is too low at reported records, not that p is miscalibrated.
- Maps: abundance ratio within ±0.04 log10 (10%) at the 5-95% of cells. Range
  areas change by up to ×1.85 (ziemanni), ×1.66 (moucheti), ×1.26
  (pretoriensis), ×1.07 (leesoni): for these low-data species the maxSSS
  threshold moves with the seed, so their range changes under any variant
  need to exceed this to mean anything.
- M0, all species: 55% of reported counts are above 0; predicted 9%.
  Arabiensis 57% observed / 16% predicted, funestus 56% / 8%, gambiae 85% /
  15%. 90% interval coverage: 52% overall (arabiensis 60%, funestus 53%,
  gambiae 35%).

### M4 (hurdle) against M0

Fit 22:18-23:22 (64 min, faster than M0's 90). Convergence worse than M0's:
rank R-hat max 1.39 (β_raw), 261 parameters over 1.1 (M0 132, M0b 114); α
18 of 18 and `sampling_re` 9 of 9 over 1.1; ζ_raw 11 over 1.1 (none in M0);
log γ_nb max 1.08; minimum bulk ESS 45.

- **elpd (M4 − M0, all far outside M0b's):** count + PA +6,117 (SE 1,213);
  counts +7,697 (1,208), +4,114 (143) without the 81 counts ≥ 1,000; PA
  −1,580 (33); PO + background +177 (138), of which PO +158 (17). Pareto
  k > 0.7: counts 4 (M0 17), PA 4 (M0 54).
- **Counts better for every species**, the low-data ones included
  (count elpd +14 leesoni, n = 19, to +2,147 funestus). Share of reported
  counts above 0, all species: observed 55%, M0 9%, M4 33%; arabiensis 57 /
  16 / 54%, funestus 56 / 8 / 37%, gambiae 85 / 15 / 62%; coluzzii 94 / 22 /
  59%; the other 14 species still only 5-19% predicted (M0 1-9%) against
  20-67% observed. 90%
  coverage 52% → 74% (arabiensis 81%, funestus 81%, gambiae 81%); 99%
  coverage 74% → 91%. Mean PIT residual 1.41 → 0.52 (still positive: counts
  still under-predicted, least for arabiensis, 0.01).
- **Counts ≥ 1,000:** summed elpd −4,752 → −1,169; funestus 342,645 from
  −1,175 to −78 (Pareto k 6.9 → 2.6). 99% coverage of these 81: 0 → 53%.
- **PA worse for 17 of 18 species** (quadriannulatus +0.5, within M0b):
  predicted P(present) at reported PA records falls (arabiensis 0.65 →
  0.58, funestus 0.52 → 0.41). Reported PA records are 92% presences, so a
  lower λ costs elpd there. At the inferred PA absences, which are not
  scored, M4's P(present) is 0.066 against M0's 0.076
  (`04_inferred_check.R`; both fits were fitted on them).
- **Why λ falls:** γ_nb goes from 5-313 (M0) to 52-7,590 (funestus 7,590,
  arabiensis 2,063, gambiae 2,009), the values the positives alone wanted in
  the cheap check. At these γ the zero-truncated NB1 is close to a log-series
  whose mean, ≈ γ/ln(1+γ) (≈ 850 for funestus), barely depends on λ. So in
  M4 the catch sizes stop pulling λ up and λ is set by occurrence alone:
  median λ (indoor HLC) is ×0.45-0.68 of M0's everywhere (log10 ratio −0.17
  to −0.35; arabiensis and funestus −0.34), and the ranges shrink at maxSSS:
  arabiensis ×0.61, squamosus ×0.51, coustani ×0.75, funestus ×0.76 (all
  beyond M0b); gambiae ×1.00.
- **What λ means in M4.** λ is the occurrence intensity: P(catch > 0) = 1 −
  e^(−λ′). The expected catch is ≈ λ′ × γ_s/ln(1+γ_s) for small λ′, so
  within a species catch is still proportional to λ, but across species the
  factor γ_s/ln(1+γ_s) (≈ 270 arabiensis, 850 funestus) is not in λ. Maps of
  λ under M4 compare places, not species; a map of expected catch would
  need that factor.

### M3 (NB2 + matching PA link) against M0

Fit 23:22-00:51 (88 min, <1% bad proposals). Rank R-hat max 1.27 (β_raw),
300 parameters over 1.1 (M0 132); α 11 of 18 over 1.1, ζ_raw 24, bias γ 2,
log k 1 (max 1.14); `sampling_re` all under 1.05 (better than M0's 1.25).

- **elpd (M3 − M0), all far outside M0b's:** count + PA +13,986 (SE 1,310):
  counts +7,602 (1,283), +3,830 (185) without counts ≥ 1,000; PA +6,384
  (259); PO +5,942 (157); background +393 (289, but 207 background rows
  with Pareto k > 0.7, so that one is unreliable). PA Pareto k > 0.7: 0 (M0
  54). The largest gain of any single change, on every data type.
- **Counts:** share above 0, all species 31% (M0 9%, M4 33%); arabiensis
  58%, funestus 35%, gambiae 61%. Coverage near nominal for the first time:
  90% 85%, 99% 99% (M0 52%, 74%); arabiensis 94/99%, funestus 96/99%,
  gambiae 94/99%. Mean PIT residual 0.22 (arabiensis −0.41: now slightly
  over-predicted). Counts ≥ 1,000: 99% coverage 98%, summed elpd −980
  (M0 −4,752); funestus 342,645 elpd −17 (Pareto k −0.1).
- **The other 15 species' counts:** elpd up for all 15 (leesoni +11 to
  pharoensis +1,144), but the predicted share above 0 is lower than M4's for
  14 of them: 2-16% against 20-67% observed (coluzzii 51% against 94%). 90%
  coverage is below M4's for 9 (e.g. leesoni 47%, pretoriensis 34%,
  maculipalpis 33%).
- **PA:** better for 15 species (pretoriensis +3, SE 17, and rivulorum +9,
  SE 12, within 1 SE), worse for 3: moucheti (−239, SE 15), nili (−246, 23)
  and ziemanni (−14, 22, within 1 SE). Yet
  the predicted P(present) at reported PA records is lower than M0's for
  every species (coluzzii 0.66 → 0.52, moucheti 0.34 → 0.06, nili 0.20 →
  0.06): the elpd gain is in the ranking of records, not the level.
- **The NB2 PA link caps P(present) when k is small.** P = 1 − (1 + λ′/k)^(−k)
  ≈ k ln(λ′/k) once λ′ ≫ k. The counts set k at 0.0019 (pretoriensis) to
  0.065 (gambiae); funestus 0.026, arabiensis 0.055. At pretoriensis's k,
  P(present) is 0.017 at λ′/k = 10⁴ and 0.042 at 10¹⁰; at funestus's, 0.22
  and 0.45. So for the species with the most overdispersed counts, P(present)
  hardly responds to λ, and their maps of p are nearly flat and low.
- **k: prior against posterior.** Prior log k ~ N(−2, 2) (median k 0.14).
  Posterior log k −6.3 (pretoriensis) to −2.7 (gambiae), tight (90%
  intervals 0.07-0.63 wide on log k). All 18 below the prior median, and the 10 smallest
  (log k < −5) in the prior's lower 7%, so the data, not the prior, set k;
  if anything the prior pulls the smallest up.
- **λ loses its scale.** α rises by 2.4-15.3 for 15 species and falls for
  3 (melas −16.3, moucheti −9.5, merus −3.0; α alone is confounded with the
  land-cover coefficients, so read it with the maps); the bias intercepts
  fall by 4.1-15.5 to compensate in the PO likelihood, δ 17.5 → 11.4. Median λ (indoor HLC) is 10^1.3
  (merus) to 10^6.7 (pharoensis) times M0's; the posterior mean catch for
  the funestus 342,645 record is 3 × 10⁸. As in the simulation check,
  NB2's mean level is weakly identified when k is this small: λ is no
  longer catch per HLC.
- **The spatial pattern changes too, not just the level:** the 5-95% spread
  of the log10 ratio over the range is 0.85-5.5 (M0b 0.01-0.06), so the
  normalised ratio maps differ by orders of magnitude within species.
- **Ranges at maxSSS change beyond M0b for all 18**, often wildly:
  rufipes ×0.02, pharoensis ×0.11, leesoni ×0.22, squamosus ×5.2, coustani
  ×4.3, moucheti ×3.0; focal: arabiensis ×0.67, funestus ×1.18, gambiae
  ×0.90 with Jaccard overlap only 0.39-0.44. With p capped and flat for
  small k, the maxSSS threshold is poorly determined.

### M2 (ζ's SD estimated) against M0

Fit 00:51-02:10 (79 min, 4% bad proposals in warm-up). **Not converged:**
rank R-hat max 4.95 (σ_ζ itself), 3,907 of 3,908 parameters over 1.1,
minimum bulk ESS 21 of 6,000 draws. σ_ζ starts at M0's 0.1; by sampling
every chain has it at 3.8-5.2 (chain means; within-chain SD 0.04-0.18),
and the lowest chains were still rising (chain 19: 3.53 → 4.16,
chain 17: 3.85 → 4.44). So the pooled 4.7 (90% 4.0-5.2) is a lower bound,
not an estimate. The prior, half-normal(0, 1), puts 6 × 10⁻⁵ above 4: the data
set σ_ζ. M0b does not bound noise of this size, so the M2 numbers below are
directions, not magnitudes. **The directions hold in all 20 chains:** the
mean ζ over sources is 3.66-3.81 in each, and the share of counts predicted
above 0 is 0.342-0.347 with each source's ζ and 0.046-0.048 with ζ = 0.

- **elpd (M2 − M0):** count + PA +6,451 (SE 1,245); counts +7,953 (1,240),
  +5,652 (161) without counts ≥ 1,000; PA −1,501 (30); PO +337 (15);
  background +29 (101). Count rows with Pareto k > 0.7: 89 (M0 17).
- **The count gain is in ζ, not in λ.** ζ acts as a per-source level: a
  source's posterior mean ζ correlates 0.67 with its share of count records
  above 0. The 29 sources with no positive count have median ζ −2.1; the
  other 245 have +3.9. The most negative is source 2666, at −4.9 (704 count
  records, 556 of them inferred, none above 0). Sources with one record
  have median ζ 7.2. Funestus 342,645 (source 1002459, ζ 12.7) is predicted
  at a mean of 342,429. By source size the count elpd gain is:
  - single-record sources (17): +1,291, of which +1,163 is that funestus
    record;
  - sources with 2-10 records (60): +1,849;
  - sources with 11-30 records (86): +1,672;
  - sources with more than 30 records (111): +3,141.

  PSIS-LOO can't score a single-record source fairly: leaving out its only
  record sends its ζ back to the prior. Twelve of those 17 have k > 0.7.
- **Count metrics with ζ = 0** (`03_count_zeta0.R`; what λ predicts for a
  catch from a new source, i.e. the map):

  | Share of reported counts predicted above 0 | M0 | M2 |
  |---|---|---|
  | All species | 6.7% | 4.7% |
  | Arabiensis | 12.0% | 7.1% |
  | Funestus | 5.1% | 5.4% |
  | Gambiae | 12.6% | 10.2% |

  The observed shares are 55% (all species), 57% (arabiensis), 56%
  (funestus) and 85% (gambiae). M2's share is below M0's for 16 of 18
  species (funestus is higher; coustani equal to 3 decimals). 90% coverage is 47% (M0
  50%): lower for 12 species, equal for 6, higher for none. M4 and M3 are unchanged
  at ζ = 0 (σ_ζ 0.1), so their gains are in λ and the count family. **So
  M2's λ predicts counts slightly worse than M0's.** All of the improvement
  sits in per-source effects, which a map at a new place cannot use. For a
  new source, the mean multiplier E[e^ζ] = exp(σ_ζ²/2) is ≈ 6 × 10⁴ at
  σ_ζ = 4.7, while the median source's is 1. "Catch per average HLC" stops
  having a single meaning.
- **With each source's own ζ**, counts below 1,000 look like M4's (share
  above 0: 33.5% vs 32.4%; 90% coverage: 75.1% vs 75.0%). But M2 fits the
  counts of 1,000 or more worse than M4 and M3 (99% coverage 18.5%; M4 53%,
  M3 98%, M0 0%; summed elpd −2,452, M0 −4,752). ζ sets a source's level,
  not the spread within a source.
- **PA worse for all 18 species** (−12 moucheti to −292 arabiensis), with
  P(present) at reported PA records lower than M0's for all 18 (arabiensis
  0.65 → 0.61, funestus 0.52 → 0.46). The mechanism is the same as M4's:
  once the counts stop pulling λ up, λ is set by occurrence. At the inferred
  PA absences, P(present) is 0.064 (M0 0.076). PA Pareto
  k > 0.7: 2 (M0 54). Count elpd is up for all 18 species (leesoni +38 to
  funestus +2,364). Count + PA is down only for leesoni (−16, SE 17). PO
  +337.
- **Maps:** median λ (indoor HLC) is ×0.36 (pretoriensis) to ×0.83
  (moucheti) of M0's. Ranges at maxSSS:
  - arabiensis ×0.54 (Jaccard 0.54);
  - pretoriensis ×0.31;
  - squamosus ×0.55;
  - leesoni ×0.72;
  - coustani ×1.46;
  - gambiae ×1.21;
  - funestus ×0.92.

  Ziemanni ×0.61 and moucheti ×0.99 are within M0b's seed noise (×1.85,
  ×1.66). With M2 unconverged, M0b understates M2's own noise.
- **Verdict:** M2 does not serve the purpose. Its count gain is per-source
  fitting that the λ map cannot carry, and PA is worse. Quantifying σ_ζ would
  need a much longer run, but the decoupling argues against M2 whatever its
  value.

### M1a (inferred records dropped) against M0

Fit 02:10-02:55 (46 min; M1a fits 17,586 count + PA records against M0's
97,335). Convergence is better than M0's: rank R-hat max 1.19 (β_raw), 86
parameters over 1.1 (M0 132); α 10 of 18 over 1.1 (M0 17); `sampling_re` all
under 1.05; minimum bulk ESS 79.

- **elpd (M1a − M0):**
  - count + PA +12,153 (SE 341);
  - counts +4,582 (162), or +4,073 (122) without counts ≥ 1,000;
  - PA +7,571 (299);
  - PO +1,118 (55);
  - background −36 (203).

  Rows with Pareto k > 0.7: 2,094 PA (M0 54) and 41 counts (M0 17). On the
  11,092 PA rows with k ≤ 0.7 in both fits, the PA gain is +8,040 (SE 179),
  so it is not a PSIS artefact.
- **Don't rank M1a on its count + PA total.** The PA gain is presences
  +10,718 minus reported absences −3,146. At the 1,062 reported PA absences,
  P(present) doubles (0.30 → 0.60), where M3 (+326) and M4 (+176) gain. 92%
  of the scored PA rows are presences, so a fit trained without absences is
  favoured by construction. At the 1,961 reported zero counts M1a (−704)
  loses about as much as M3 (−610) and M4 (−889).
- **The count gain is in λ:** mean ζ is 0.03, and with ζ = 0 the share of
  reported counts predicted above 0 is 30.8% (M0 6.7%, M4 32.6%, M3 31.4%;
  observed 55%). NB1 is unchanged and γ_nb barely moves (×0.52-×1.39 of
  M0's). In M0, then, the inferred zeros pulled the level down; the
  dispersion was not the cause.
- **It helps the low-data species most, the focal species least.** For 13 of
  the 15 non-focal species, M1a's share above 0 (ζ = 0) beats both M4's
  and M3's (17-70%, against 5-59% and 2-51%); coluzzii and melas are the
  exceptions. Examples:
  - leesoni 8% → 65% (observed 47%);
  - maculipalpis 2% → 53% (63%);
  - rivulorum 6% → 70% (67%).

  The focal three gain less than under M4 or M3:
  - arabiensis 29% (M4 54%, M3 58%);
  - funestus 21% (37%, 35%);
  - gambiae 52% (62%, 61%).

  90% coverage is 69% over all species (M4 74%, M3 85%); for the non-focal
  species it is 57-84%, the highest of the three for 8 of 15.
- **Counts ≥ 1,000 are not helped:** 99% coverage is 2.5% (M0 0%, M4 53%,
  M3 98%), and summed elpd is −4,243 (M0 −4,752). The funestus 342,645 record
  gets −1,125 (M0 −1,175).
- **At the inferred records** (`04_inferred_check.R`; a diagnostic, not
  elpd, and one-sided: M1a held these records out, every other fit was
  fitted on them):
  - At the 65,806 inferred PA absences, M1a's mean P(present) is 0.66: M0
    0.076, M4 0.066, M3 0.091, M2 0.064.
  - Per species it is 0.74-0.80 for the focal three, and 0.19 (melas) to
    0.82 for the rest.
  - At the 13,943 inferred zero counts, M1a's share above 0 is 0.37 (M0
    0.012).

  `_cx` already removed inferred zeros contradicted by a presence of the
  species or its complex. So M1a implies the species was present but
  unreported at about two-thirds of the inferred zeros that remain. Whether
  that is plausible (for example, how often the rarer species go
  unidentified) is a question about the data, for the user. These numbers
  can't settle it.
- **Maps:** median λ (indoor HLC) is ×10^0.49 to ×10^2.60 of M0's:
  - arabiensis ×3.1;
  - funestus ×8.7;
  - gambiae ×27;
  - leesoni ×400.

  The 5-95% spread of the log10 ratio is 0.70-2.29, so the pattern changes,
  not just the level. Ranges at maxSSS change beyond M0b for 17 of 18
  species (ziemanni within):
  - pretoriensis ×6.9;
  - squamosus ×5.3;
  - moucheti ×3.4;
  - gambiae ×1.97;
  - nili ×0.32;
  - arabiensis ×0.58.

  Jaccard overlap is 0.11 (maculipalpis) to 0.83 (melas), and 0.48-0.50 for
  the focal three.
- **Verdict:** M1a is the only single change whose count gain is in λ with
  λ's meaning intact (NB1, ζ ≈ 0). It is also the fastest and best mixed.
  Its cost is an assumption about the data: that the inferred zeros carry
  no information. On the agreed rows it over-predicts presence at the
  reported absences, and its maps differ from M0's by orders of magnitude
  for the low-data species. Whether it is right turns on the inferred
  zeros, which this comparison can't score.

### M1b (inferred records at w = 0.1) against M0

Fit 02:55-04:12 (77 min). Convergence a little better than M0's: rank R-hat
max 1.21 (β_raw), 109 parameters over 1.1 (M0 132); α 14 of 18 over 1.1
(M0 17); `sampling_re` max 1.06 (M0 1.25); minimum bulk ESS 70.

- **elpd (M1b − M0):**
  - count + PA +8,804 (SE 138);
  - counts +2,842 (66), or +2,643 (55) without counts ≥ 1,000;
  - PA +5,962 (120): presences +7,173, reported absences −1,210 (P 0.30 →
    0.47);
  - PO +459 (16);
  - background −4 (105).

  PA rows with Pareto k > 0.7: 417 (M0 54, M1a 2,094). At the reported zero
  counts M1b loses −186 (M1a −704, M3 −610, M4 −889). Count and PA elpd are
  both up for all 18 species (counts +15 leesoni to +541 funestus; PA +128
  maculipalpis to +692 funestus).
- **Counts, with ζ = 0:** 15.6% of reported counts are predicted above 0
  (M0 6.7%, M1a 30.8%; observed 55%), about 37% of M1a's gain.
  - arabiensis 21%;
  - funestus 12.5%;
  - gambiae 30%;
  - the other 15 species 6-40%.

  90% coverage is 61% (M0 52%, M1a 69%), or 38-77% for the non-focal
  species (M0 31-73%). Counts ≥ 1,000 are not helped: none falls in its 99%
  interval, and summed elpd is −4,553. γ_nb is ×0.91-×1.10 of M0's.
- **Inferred records:** P(present) at the inferred PA absences is 0.255,
  and the share of inferred zero counts predicted above 0 is 0.063 (M0
  0.076 and 0.012; M1a 0.66 and 0.37). M1b was fitted on these records at
  w = 0.1, so its figures are in-sample.
- **Maps:** median λ (indoor HLC) is ×2.2 (arabiensis) to ×8.4 (leesoni) of
  M0's. The 5-95% spread of the log10 ratio is 0.11-0.56, against M1a's
  0.70-2.29. Ranges change beyond M0b for 17 of 18 (ziemanni within):
  - moucheti ×5.95 (Jaccard 0.17; M0b alone moves it ×1.66);
  - arabiensis ×0.43 (Jaccard 0.43);
  - nili ×0.55;
  - coustani ×0.64;
  - squamosus ×0.64;
  - gambiae ×1.47;
  - funestus ×0.88.

  Jaccard overlap is 0.17-0.91.
- **Verdict:** M1b sits between M0 and M1a on every measure:
  - about a third of M1a's count gain;
  - well under half its losses at reported absences (−1,210 against
    −3,146) and reported zero counts (−186 against −704);
  - smaller map changes.

  Over these three fits (M0 at w = 1, M1b at 0.1, M1a at 0) the count fit
  improves as the inferred zeros are given less weight. w = 0.1 is a choice,
  not an estimate. Like M1a, it does nothing for the large counts.

### M1b_M4 (inferred at w = 0.1 + hurdle) against M0

Fit 04:14-05:14 (61 min, 3% bad proposals in warm-up). Convergence like
M4's, worse than M0's:
- rank R-hat max 1.38 (β_raw), with 393 parameters over 1.1 (M4 261, M0
  132);
- α 18 of 18 and `sampling_re` 9 of 9 over 1.1 (max 1.13), ζ_raw 18;
- log γ_nb max 1.09;
- minimum bulk ESS 45.

- **elpd (M1b_M4 − M0):**
  - count + PA +13,030 (SE 1,222);
  - counts +8,513 (1,215), or +4,883 (193) without counts ≥ 1,000;
  - PA +4,517 (93): presences +5,149, reported absences −632 (P 0.30 →
    0.43);
  - PO +521 (29);
  - background +12 (207).

  Rows with Pareto k > 0.7: counts 8, PA 90 (M0 17, 54). Count and PA elpd
  are both up for all 18 species (counts +25 leesoni to +2,140 funestus;
  PA +118 melas to +598 gambiae).
- **Counts, the best of any fit so far:** with ζ = 0 (it changes nothing
  here), 47.1% of reported counts are predicted above 0 (observed 55%; M4
  32.6%, M1b 15.6%, M0 6.7%). The two changes more than add up: M4 adds 26
  points and M1b 9; together they add 40.

  | Predicted above 0 (observed) | M4 | M1b_M4 |
  |---|---|---|
  | Arabiensis (57%) | 54% | 62% |
  | Funestus (56%) | 37% | 51% |
  | Gambiae (85%) | 62% | 79% |
  | Coluzzii (94%) | 59% | 72% |

  The other 14 species reach 22-43%, against 20-67% observed. 90% coverage
  is 79% (M4 74%, M3 85%); 99% coverage is 94%; the mean PIT residual is
  0.17 (M0 1.41). For the 15 non-focal species, 90% coverage is 70-85%.
  Counts ≥ 1,000: 99% coverage 72% (M4 53%, M3 98%), summed elpd −1,123
  (M4 −1,169, M3 −980). Funestus 342,645: −78 (M0 −1,175).
- **The cost is at the zeros:**
  - Reported zero counts lose −1,809 (P(y > 0) 0.38; M0 0.045, M4 0.24),
    the largest such loss of any fit.
  - Reported PA absences lose −632.
  - At the inferred PA absences, P(present) is 0.22 (M1b 0.26, M0 0.076;
    in-sample at w = 0.1). Inferred zero counts are predicted above 0 at
    0.19 (M0 0.012).
- **γ_nb is M4's** (×0.87-×1.01 of M4's; 50 to 7,602), so λ means what it
  means under M4: the occurrence intensity, with each species' catch factor
  γ/ln(1 + γ) outside λ.
- **Maps:** median λ (indoor HLC) is ×0.56 (arabiensis) to ×4.6 (leesoni) of
  M0's; funestus ×0.82, gambiae ×1.7. The 5-95% spread of the log10 ratio is
  0.22-0.68. Ranges change beyond M0b for 16 of 18 (not leesoni or
  ziemanni):
  - squamosus ×0.11 (Jaccard 0.11);
  - maculipalpis ×0.26 (0.26);
  - moucheti ×6.8 (0.15; M0b alone moves it ×1.66);
  - funestus ×0.48 (0.44);
  - pretoriensis ×0.47;
  - arabiensis ×0.72 (0.65);
  - gambiae ×1.47 (0.67).

### M1a_M4 (inferred dropped + hurdle) against M0

Fit 05:14-05:54 (39 min). **Convergence is the worst of any fit but M2:**
- rank R-hat max 1.45 (β_raw), with 1,570 parameters over 1.1 (1,426 of
  them β_raw);
- α 18 of 18, ζ_raw 124 and log γ_nb 2 over 1.1;
- `sampling_re` under 1.1 (max 1.06);
- minimum bulk ESS 41.

- **elpd (M1a_M4 − M0):**
  - count + PA +14,606 (SE 1,247), the largest total of any fit;
  - counts +8,199 (1,225), or +4,554 (238) without counts ≥ 1,000;
  - PA +6,407 (217): presences +8,112, reported absences −1,705 (P 0.30 →
    0.54);
  - PO +1,359 (62);
  - background −34 (244).

  Rows with Pareto k > 0.7: PA 968, counts 36. Count and PA elpd are up for
  all 18 species.
- **Counts:** with ζ = 0, 56.1% of reported counts are predicted above 0
  (observed 55.4%), and the mean PIT residual is −0.04. That is calibrated
  on average, the only fit to manage it:
  - arabiensis 63% (observed 57%), funestus 55% (56%), gambiae 86% (85%);
  - the other 15 species 33-78% (observed 20-94%).

  90% coverage is 78%, 99% coverage 93%; counts ≥ 1,000 have 73% in their
  99% intervals (summed elpd −1,106). Yet on counts it is worse than M1b_M4
  (paired difference −313, SE 75).
- **The cost at the zeros is the largest of any fit:**
  - reported zero counts −2,804 (P(y > 0) 0.47);
  - reported PA absences −1,705;
  - at the held-out inferred PA absences, P(present) 0.57 (M1a 0.66);
  - inferred zero counts predicted above 0 at 0.50.
- **γ_nb** is ×0.52-×1.13 of M4's (33 to 7,568).
- **Maps:** median λ (indoor HLC) is ×0.50 (arabiensis) to ×167 (leesoni)
  of M0's, with a 5-95% spread of the log10 ratio up to 2.45. Ranges change
  beyond M0b for 17 of 18 (not ziemanni):
  - quadriannulatus ×0.03 (Jaccard 0.02);
  - squamosus ×0.03 (0.02);
  - pharoensis ×0.11;
  - maculipalpis ×7.0;
  - pretoriensis ×6.9;
  - coustani ×4.6;
  - moucheti ×3.7.

  Focal Jaccard is 0.43-0.57.

## Summary and recommendation (reduced fits, 27 Nov 2026)

All runs are reduced: 20 chains, 500 + 300 iterations, full data, this
laptop. They use the targets store's data as built for the 2026-11-22 fit
(`raw_data_file` = `va.data_20260616.csv`). `_targets.R` now points at
`va.data_20261116.csv`, so a full-length pipeline fit would change the data
and the model at once. Every number is against the reduced M0 on the
records common to all fits, unless marked. The table is
`tables/summary_all_fits.csv` (`05_summary_table.R`); the figures are in
`figures/`.

Column meanings:
- **R-hat max (n > 1.1) / ESS min:** rank-normalised, all traced
  parameters.
- **> 0 (ζ = 0):** share of the 4,397 reported counts predicted above 0
  (observed 55%), with every source effect at 0, i.e. what λ predicts.
- **90/99%:** interval coverage at reported counts.
- **≥ 1,000:** share of the 81 counts ≥ 1,000 inside their 99% interval
  (own ζ).
- **Zeros / absences:** elpd at the 1,961 reported zero counts and the 1,062
  reported PA absences.
- **ECE:** PA binned calibration error, on reported PA records (92%
  presences, so it moves with the bias described below).
- **Inferred P:** mean P(present) at the 65,806 inferred PA absences. This
  is a diagnostic, not elpd: held out for M1a and M1a_M4 (\*), fitted for the
  rest.
- **λ × M0:** range over species of the median λ ratio.
- **Ranges:** number of species whose range at maxSSS changes by more than
  ×2 either way.

| Fit | Min | R-hat max (n > 1.1) / ESS min | elpd counts (SE) | elpd PA (SE) | > 0 (ζ = 0) | 90/99% | ≥ 1,000 | Zeros / absences | ECE | Inferred P | λ × M0 | Ranges |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| M0 | 90 | 1.26 (132) / 59 | | | 6.7% | 50/72% | 0% | | 0.39 | 0.076 | | |
| M0b | 84 | 1.22 (114) / 68 | +4 (5) | +5 (1) | 6.7% | 50/72% | 0% | +0 / −1 | 0.39 | 0.076 | 0.97-1.02 | 0 |
| M4 | 64 | 1.39 (261) / 45 | +7,697 (1,208) | −1,580 (33) | 32.6% | 74/91% | 53% | −889 / +176 | 0.43 | 0.066 | 0.45-0.68 | 0 |
| M3 | 88 | 1.27 (300) / 59 | +7,602 (1,283) | +6,384 (259) | 31.4% | 85/99% | 98% | −610 / +326 | 0.48 | 0.091 | 22-4.6 × 10⁶ | 8 |
| M2 | 79 | **4.95** (3,907) / 21 | +7,953 (1,240) | −1,501 (30) | 4.7% | 47/68% | 19% | −417 / +124 | 0.42 | 0.064 | 0.36-0.83 | 1 |
| M1a | 46 | 1.19 (86) / 79 | +4,582 (162) | +7,571 (299) | 30.8% | 68/86% | 2% | −704 / −3,146 | 0.17 | 0.66\* | 3.1-400 | 4 |
| M1b | 77 | 1.21 (109) / 70 | +2,842 (66) | +5,962 (120) | 15.6% | 60/81% | 0% | −186 / −1,210 | 0.24 | 0.26 | 2.2-8.4 | 2 |
| M1b_M4 | 61 | 1.38 (393) / 45 | +8,513 (1,215) | +4,517 (93) | 47.1% | 79/94% | 72% | −1,809 / −632 | 0.29 | 0.22 | 0.56-4.6 | 5 |
| M1a_M4 | 39 | 1.45 (1,570) / 41 | +8,199 (1,225) | +6,407 (217) | 56.1% | 78/93% | 73% | −2,804 / −1,705 | 0.22 | 0.57\* | 0.50-167 | 8 |

**Key parameters** (posterior means; ρ is `sampling_re`; α change against
M0, and α alone is confounded with the land-cover coefficients). ρ for
indoor HLC enters every λ map directly, so it is part of each map ratio.

| Fit | ρ, indoor HLC | ρ, the nine methods | α − M0's α | Dispersion |
|---|---|---|---|---|
| M0 | −0.05 | −0.75 to 0.69 | | γ_nb 5-313 |
| M0b | −0.04 | −0.74 to 0.70 | −0.27 to +0.14 | γ_nb as M0 |
| M4 | −0.25 | −0.37 to 0.70 | −0.88 to −0.01 (all down) | γ_nb 52-7,590 |
| M3 | +0.10 | −0.99 to 1.08 | −16.3 to +15.3 | k 0.0019-0.065 |
| M2 | −0.30 | −0.64 to 0.39 | −1.13 to +0.14 | γ_nb ×0.39-×2.1 of M0's; σ_ζ ≥ 4 (unconverged) |
| M1a | +0.09 | −0.97 to 0.62 | −1.63 to +10.5 (17 up) | γ_nb ×0.52-×1.39 of M0's |
| M1b | −0.01 | −0.84 to 0.66 | +0.05 to +4.0 (all up) | γ_nb ×0.91-×1.10 of M0's |
| M1b_M4 | −0.38 | −0.46 to 0.72 | −1.74 to +4.06 (15 up) | γ_nb 50-7,602 (≈ M4's) |
| M1a_M4 | −0.45 | −0.45 to 0.60 | −5.44 to +9.50 (13 up) | γ_nb 33-7,568 |

### What the comparison shows

1. **M0's under-prediction has two separate causes, and they add up.**
   - **The inferred zeros pull λ down.** This matters most for the
     low-data species, whose records are mostly inferred zeros. Dropping or
     down-weighting them (M1a, M1b) raises λ itself with NB1 unchanged.
   - **NB1 cannot make both the many zeros and the large catches.** The
     hurdle (M4) or NB2 (M3) fixes that. It matters most for the focal
     species and the counts ≥ 1,000.

   Each cause fixes what the other leaves. With ζ = 0:
   - M4 alone gives arabiensis 54% (observed 57%), but 5-19% for 14 of the
     15 other species (observed 20-67%);
   - M1a alone gives the low-data species 18-70%, but arabiensis 29%;
   - M1b_M4 and M1a_M4 give 47% and 56% overall (observed 55%).
2. **The common rows are biased toward discounting the inferred zeros.**
   Reported counts are 55% positive and reported PA records 92% presences.
   So any fit that discounts the inferred zeros gains on them by
   construction, and the PA elpd and ECE columns favour M1a, M1b and their
   combinations for that reason. Every such fit loses at the reported zero
   counts and PA absences, but those rows don't settle the question either.
   They are chosen by outcome, so the fit that predicts more catches loses
   there almost automatically. M1b_M4 predicts a higher P(y > 0) than M4 at
   99.0% of reported counts, and a higher P(present) at 99.9% of PA records
   (checked on the full-length fits). The splits show where each fit gains
   and loses, not which is right.
3. **Pairwise, on the same rows** (difference, SE; split into reported
   positives and reported zeros/absences):
   - **M1b_M4 − M4:**
     - counts +815 (74): positives +1,736 (31), zeros −921 (54);
     - PA +6,097 (96): presences +6,905 (65), absences −808 (58).

     M4 wins on the zeros and absences, and M1b_M4's whole lead is on
     positives. **Choosing between them is the inferred-zero decision**,
     which these rows can't settle.
   - **M1a_M4 − M1b_M4:**
     - counts −313 (75): positives +681 (27), zeros −994 (65);
     - PA +1,890 (138): presences +2,963 (56), absences −1,073 (119).

     M1b_M4 is ahead on counts even though the rows favour M1a_M4, so that
     result is robust: down-weighting beats dropping.
   - **M3 − M4:** counts −95 (141), which is inconclusive; PA +7,964 (262).
   - **M1b_M4 − M3:**
     - counts +910 (163): positives +2,110 (129), zeros −1,200 (88);
     - PA −1,867 (263): presences −908 (248), absences −958 (84).
4. **The M0b yardstick.** Every elpd and count-metric difference above is
   far larger than M0b − M0:
   - elpd count + PA 9 (SE 5);
   - share above 0 at most 0.001;
   - 90% coverage at most 0.006;
   - α at most 0.27.

   Range changes are the exception. Low-data species' maxSSS thresholds move
   between seeds alone (ziemanni ×1.85, moucheti ×1.66). So these range
   changes are within seed noise:
   - ziemanni under every variant but M3;
   - leesoni under M4 and M1b_M4;
   - M4's changes for gambiae, moucheti, nili, pretoriensis, rivulorum and
     rufipes;
   - M2's for coluzzii, maculipalpis and moucheti.

   M2's chains disagree more than M0b differs, so for M2 even the yardstick
   understates the noise.
5. **Residual structure by method** (mean PIT residual at reported counts;
   0 is unbiased).
   - M0 is 0.9-2.0 for all eight methods.
   - M1b_M4 is −0.16 to 0.64: near 0 for indoor and outdoor HLC, indoor
     light traps and HRI. It still under-predicts light traps and HLC
     recorded with unknown placement (0.64, 0.43), outdoor resting (0.42)
     and outdoor light traps (0.34).
   - M1a_M4 is −0.35 to 0.34.
   - **By source** (113 sources with ≥ 10 reported counts), the SD of the
     sources' mean residuals is:
     - M0 1.28;
     - M1b 1.18, M1a 1.13;
     - M4 0.97, M1b_M4 0.94, M1a_M4 0.94;
     - M2 0.71 (own ζ);
     - M3 0.68.

     Sources with |mean residual| > 1 go from 66% (M0) to 24% (M1b_M4) and
     15% (M3). Source-to-source variation remains. ζ at SD 0.1 cannot hold
     it, and M2 shows that estimating its SD lets ζ take over the counts.
6. **No variant both keeps λ as catch per average HLC and fixes the focal
   species' counts.**
   - M1a and M1b keep NB1, so λ keeps its meaning, but the focal species
     stay under-predicted (arabiensis 29% and 21% against 57% observed).
   - Under the hurdle (M4 and its combinations), λ is the occurrence
     intensity. Expected catch is ≈ λ′ × γ_s / ln(1 + γ_s) while λ′ is well
     below that factor. Under M1b_M4 the factor runs from 13 (merus,
     leesoni) through 270 (arabiensis) to 850 (funestus), a 66-fold spread
     between species. So a λ map ranks places within a species, but catch
     per HLC, and any comparison across species (dominant species, abundance
     cubes), would need the factor in the predictions.
   - *Correction, 29 Nov:* ≈ λ′ × γ_s/ln(1 + γ_s) holds only for λ′ well
     below 1. In general the expected catch is
     (1 − e^(−λ′)) × γ_s/ln(1 + γ_s), which saturates as λ′ grows. The
     factor itself pools every method and duration, is set by the largest
     counts (funestus's by one indoor CDC light-trap count of 342,645), and is
     several times too large for a single HLC collection
     (`count_followup.md`, sections 3 and 4).
   - Under M3, λ's level moves by 10^1.3-10^6.7, and its PA link caps
     P(present).

### Effects on the species with little data

The 15 non-focal species have 19 (leesoni) to 489 (pharoensis) reported
counts. They are where M0 is worst: 1-20% predicted above 0 with ζ = 0
(coluzzii the highest) against 20-94% observed.
- **The count families barely help them.** M4 reaches 5-59% (14 of them
  under 20%), M3 2-51%. Under M3, their small k caps P(present), so their p
  maps go low and flat.
- **Handling the inferred records helps them most:** M1a 18-70%, M1b
  6-40%; M1b_M4 22-72%, M1a_M4 33-78%.
- **Their maps change most:**
  - λ for leesoni rises ×8.4 (M1b) to ×400 (M1a);
  - squamosus's range is ×0.11 under M1b_M4 and ×0.03 under M1a_M4;
  - maculipalpis ×0.26 under M1b_M4 and ×7.0 under M1a_M4.

  Their thresholds are also the least stable between seeds, so their range
  changes are the least trustworthy part of this comparison.
- **The hurdle's catch factor is smallest for them** (13-38 for merus,
  leesoni, pretoriensis, rivulorum, maculipalpis, ziemanni, rufipes and
  quadriannulatus, under M1b_M4), so the step from λ to catch differs most
  between them and the focal species.
- **Their counts improve under every variant:** count elpd is up for all
  18 species in every fit, M2 included. Their PA elpd falls under M4 (17 of
  18) and M2 (all 18), and under M3 for moucheti, nili and ziemanni.

### Ranking, for the stated purpose

1. **M4 and M1b_M4, as a pair (both recommended for full-length fits;
   fitted 27-28 Nov, and the results held: "Full-length fits" below).**
   Both carry the count-family fix the focal species and large counts need,
   with λ as occurrence intensity (point 6). They differ only in the weight
   of the inferred zeros, and that is the choice between them.
   - **M4** (inferred zeros at full weight):
     - wins at the reported zero counts (+921, SE 54) and absences (+808,
       58) over M1b_M4, as any fit predicting fewer catches would (point 2);
     - leaves the low-data species under-predicted (5-19% for 14 of them);
     - loses 1,580 on reported PA (presences).
   - **M1b_M4** (inferred zeros at w = 0.1):
     - the best fit to reported positives: 47% predicted above 0 against
       55% observed; 79/94% coverage; 72% of counts ≥ 1,000 inside their 99%
       intervals;
     - count and PA elpd up for all 18 species;
     - λ within ×0.56-×4.6 of M0's;
     - costs: P(y > 0) 0.38 at reported zeros, P(present) 0.22 at the
       inferred absences (in-sample), five ranges changing by more than ×2,
       and w = 0.1 is the only weight tried.

   Both mix about as badly (R-hat 1.39 and 1.38) and run in about an hour
   at reduced length (at full length: 1.053 and 1.044). If the user judges
   the inferred zeros to be real absences, M4 is the variant. If they are
   partly unreliable, M1b_M4 is. The full-length pair (below) shows the
   same effect of the weighting at convergence.
2. **M1a_M4.** It is calibrated on average and has the largest count + PA
   total, but:
   - it is worse than M1b_M4 on counts even on rows biased in its favour;
   - it has the largest losses at reported zeros and absences;
   - it mixes worst (R-hat 1.45, 1,570 parameters over 1.1);
   - its ranges change wildly (8 species by more than ×2, Jaccard down to
     0.02).

   Only if the user concludes that the inferred zeros are mostly not
   absences.
3. **M1b and M1a.** They keep λ's meaning, mix best (M1a fastest), and help
   the low-data species. But they leave the focal species and the large
   counts under-predicted. As the inferred-record half of a combination
   they are covered above.
4. **M3.** It has the best PA of the full-weight fits and near-nominal count
   coverage, and ties M4 on counts. But λ loses its scale (×22 to
   ×4.6 × 10⁶), the NB2 PA link caps P(present) for the most overdispersed
   species, and 8 ranges change by more than ×2 (rufipes ×0.02). It fails
   "λ remains catch per HLC" more badly than the hurdle does. Not
   recommended.
5. **M2.** It did not converge (R-hat 4.95), and its count gain is all in
   the per-source ζ (λ predicts 4.7% above 0, worse than M0's 6.7%). Not
   recommended.

### What is inconclusive

- **M1b_M4 against M4.** On the common rows, M1b_M4 wins on positives and M4
  on zeros and absences. Which is better turns on the inferred zeros.
- **Whether the inferred zeros are absences.** This is a question about the
  data that these scores can't answer. The common rows leave them out, and
  they favour any fit that discounts them (point 2). M1a's 0.66 at the
  inferred absences means "present but not reported" at two-thirds of
  them. Only one weight (0.1) was tried.
- **All fits are short.** M0 has R-hat 1.26; M1b_M4 1.38; M1a_M4 1.45; M2
  4.95; minimum bulk ESS 21-79. Magnitudes may change at full length, and
  M2's will. The directions hold across seeds (M0b) and, for M2, across all
  20 chains. (M4 and M1b_M4 have since been fitted at full length, and
  their results did not move: "Full-length fits" below.)
- **Counts between the count families.** M3 against M4 on counts is −95
  (SE 141). The count SEs (~1,200 against M0) come from the 81 counts
  ≥ 1,000: funestus 342,645 alone is worth ~1,100.
- **Ranges of the low-data species.** maxSSS thresholds for ziemanni,
  moucheti, pretoriensis and leesoni move with the seed alone.
- **PSIS reliability at PA rows** for M1a (2,094 rows with k > 0.7) and
  M1a_M4 (968). On M1a's rows with k ≤ 0.7 the gain was similar (+8,040),
  but those PA totals are approximate.
- **λ's meaning under the hurdle.** It is a modelling decision for the user:
  map occurrence intensity, or add the per-species catch factor to
  `predict_lambda()`.
  - *29 Nov:* that factor is too large for one HLC collection, because it pools
    every method and duration. `count_followup.md` (section 4, proposal A)
    gives the hurdle's size part its own method and duration terms instead.

## Full-length fits of M4 and M1b_M4 (27-28 Nov 2026)

The user asked for item 1 of the ranking. Both variants were fitted on
this laptop with the pipeline's settings: 2000 warm-up + 1000 samples, 40
chains, 8 cores (M4 10.3 h, M1b_M4 8.4 h). Everything is in
`outputs/model_comparison/20261127_full/`; the run log is in
`count_options_progress.md`.

- **Data:** the same `inputs.rds` as the reduced fits. That is the store's
  `model_data_spatial_cx` (from `va.data_20260616.csv`), the data the
  production fit of 2026-11-22 used. Moving to `va.data_20261116.csv`
  needs the user's `tar_make()`, and the fits and the reference would then
  have to be redone on it.
- **Reference:** the production fit itself. It is M0 at full length on
  the same data. It is scored from its 1,000 stored draws
  (`outputs/draws/coef_draws.rds`, 25 per chain), the same thinning
  `co_pars()` gives a full-length variant. `06_reference_from_production.R`
  puts those draws in the layout of a `co_fit_model()` fit, beside the
  reduced M0's data objects. The four hyperparameters not stored
  (`alpha_mean`, `alpha_sd`, `gamma_mean`, `gamma_sd`) are not used in
  scoring.
  - Check: the reference reproduces `extras/count_misfit/README.md`, which
    was computed from the same draws with separate code. It gives 9.0%
    predicted above 0 on the 4,397 reported counts, and 1.2% on the 13,943
    inferred count zeros. That supports `co_fit_model()`'s M0 being the
    production model. Scored with `score_fit.R`, its elpd on the
    common rows is within a few units of the reduced M0's (counts −26,320
    vs −26,314; PA −20,550 vs −20,551): inside the M0-to-M0b gap.
- **Its convergence** in this folder's `tables/convergence.csv` comes from
  25 draws per chain and is rough. The production fit's own values:
  rank-normalised R-hat max 1.17 (`beta_raw`), minimum bulk ESS 172
  (`coef_draws$convergence`); classic R-hat max 1.088.
- **Noise:** there is no seed replicate at full length. The only noise
  yardstick is the reduced M0 vs M0b gap (count + PA elpd 9.1, SE 4.7;
  ranges up to ×1.85).
- **Scored as before.** The scripts are `score_fit.R`, then
  `03_count_zeta0.R`, `04_inferred_check.R`, `02_compare.R` and
  `05_summary_table.R`. One change was needed at 40 chains: `score_fit.R`
  now computes classic R-hat with the pipeline's `R/gelman_rhat.R`, not
  `coda::gelman.diag()`. coda builds every chain's parameter × parameter
  covariance matrix, about 21 GB here, and stopped at R's 16 GB limit. The
  two give identical values on the reduced M0 (`identical()` TRUE).

### M4 at full length against the production fit

M4 took 10.3 h (09:51-20:08; the production M0 took 9.1 h). Tables are in
`20261127_full/tables/`, figures in `20261127_full/figures/`.

**It mixed better than the production fit,** with the same settings
(HMC Lmin 5, Lmax 60) and every term kept. The two fits started
differently, though:
- the production fit from greta's default initial values;
- M4 from the production fit's posterior means plus the hurdle's level
  shift.

So the gain can't be credited to the hurdle alone. In the reduced runs,
where M0 and M4 both started from the production fit's posterior means, M4
mixed worse than M0 (R-hat 1.39 against 1.26).

| | rank-normalised R-hat max (n > 1.05) | classic R-hat max | bulk ESS min |
|---|---|---|---|
| production M0 | 1.17 (`beta_raw`) | 1.088 (84 > 1.05) | 172 |
| M4, full length | 1.053 (4) | 1.032 (0 > 1.05) | 632 (median 5,733) |
| M4, reduced | 1.39 (3,293) | 1.37 | 45 |

None of M4's R-hats is over 1.1. Its worst are `alpha` (1.053),
`beta_raw` (1.052) and `sampling_re` (1.049).

**The results are the reduced M4's.** On the same rows, full-length M4
minus reduced M4 is +0.4 (SE 3.2) on counts and +3.0 (0.7) on PA. The
production M0 minus the reduced M0 is −5 (7) and +0.7 (0.6). Both are the
size of the M0b − M0 yardstick (count + PA 9, SE 5).

| Each against its own M0 | Full length | Reduced |
|---|---|---|
| elpd, counts | +7,703 (1,205) | +7,697 (1,208) |
| elpd, counts < 1,000 | +4,115 (143) | +4,114 (143) |
| elpd, PA | −1,578 (33) | −1,580 (33) |
| elpd, PO | +155 (17) | +158 (17) |
| elpd at zero counts / PA absences | −888 / +177 | −889 / +176 |
| > 0 at ζ = 0 (observed 55%, M0 6.7%) | 32.6% | 32.6% |
| 90/99% coverage (M0 50/72%) | 74/91% | 74/91% |
| counts ≥ 1,000 inside 99% (M0 0%) | 53% | 53% |
| ECE (M0 0.39) | 0.43 | 0.43 |
| P(present), inferred absences (M0 0.076) | 0.066 | 0.066 |
| median λ ratio, range over species | ×0.45-0.65 | ×0.45-0.68 |
| SD of sources' mean residual (M0 1.28) | 0.96 | 0.96 |

- **By species,** the two lengths differ by at most 6 in count elpd
  (coustani) and at most 4 in PA elpd (pharoensis). The share above 0
  differs by at most 0.002, and coverage by at most 0.006.
- **Parameters:**
  - γ_nb runs from 53 (merus) to 7,500 (funestus); reduced 52-7,590.
  - The catch factor γ/ln(1 + γ), at the posterior means, is 13 (merus),
    15 (leesoni), 269 (arabiensis) and 840 (funestus).
  - α minus the production α runs from −0.91 (arabiensis) to +0.02
    (moucheti).
  - ρ for indoor HLC is −0.22 (production −0.04). ρ over the nine
    methods runs from −0.34 to 0.73 (production −0.74 to 0.70).
- **Pareto k > 0.7:** 4 count rows (production 17) and 9 PA rows
  (production 30).
- **Ranges at maxSSS** (ratio to the production fit's, reduced in
  brackets). The two lengths have different references, so a change with
  run length is read from the variant's own range, full over reduced:
  - arabiensis ×0.64 (×0.61), funestus ×0.80 (×0.76) and squamosus
    ×0.48 (×0.51) repeat the reduced result;
  - coustani ×1.20 (×0.75): M4's own coustani range is ×1.76 at full
    length (the production fit's is ×1.09 the reduced M0's). M0b did not
    move coustani (×1.00), so its threshold is unstable between run
    lengths;
  - moucheti ×0.60 (×1.00): the change is all in the reference. M4's own
    moucheti range is the same at both lengths (×1.00), while the
    production fit's is ×1.67 the reduced M0's (M0b's was ×1.66).

**What this means.**
- For M4, the reduced comparison already gave the full-length answer. The
  reduced fit's R-hat of 1.39 did not touch the predictive metrics: they
  match to the third decimal. The parameters that mixed badly barely move
  the predictions.
- At full length M4 mixes acceptably (no R-hat over 1.1), with every term
  kept. Whether it mixes better than M0 from the same start is not known.

### M1b_M4 at full length against the production fit

M1b_M4 took 8.4 h (20:08-04:33). Its starting values were M4's:
`co_initials()` with the same seed and inputs gives the two hurdle fits
identical starts, and ζ_raw starts at greta's default in both.

**It mixed best of the three full-length fits,** with every term kept:

| | rank-normalised R-hat max (n > 1.05) | classic R-hat max | bulk ESS min |
|---|---|---|---|
| production M0 | 1.17 (`beta_raw`) | 1.088 (84 > 1.05) | 172 |
| M4, full length | 1.053 (4) | 1.032 (0 > 1.05) | 632 (median 5,733) |
| M1b_M4, full length | 1.044 (0) | 1.028 (0 > 1.05) | 714 (median 5,696) |
| M1b_M4, reduced | 1.38 (3,421) | 1.33 | 45 |

- The slowest parameters are coustani's and funestus's α (1.040, 1.041)
  and their coefficients for the first five land-cover classes (crop_other,
  irrigated, tree, shrubland, grassland; up to 1.044). Each of those
  coefficients has a posterior correlation of −0.90 to −0.95 with its
  species' α.
- Against M4, from the same start, the difference is small: 1.044 against
  1.053, minimum ESS 714 against 632. With one run each, this is not
  evidence that down-weighting helps mixing.

**The results are the reduced M1b_M4's.** On the same rows, full-length
minus reduced M1b_M4 is +3.8 (SE 2.3) on counts, −4.9 (1.1) on PA, +0.6
(0.5) on PO and −7.3 (6.3) on background points. M0b − M0 was +3.7 (4.7) on
counts and +5.5 (0.75) on PA, so these are the size of the seed noise.

| Each against its own M0 | Full length | Reduced |
|---|---|---|
| elpd, counts | +8,522 (1,217) | +8,513 (1,215) |
| elpd, counts < 1,000 | +4,883 (192) | +4,883 (193) |
| elpd, PA | +4,512 (94) | +4,517 (93) |
| elpd, PO | +522 (29) | +521 (29) |
| elpd at positive counts / PA presences | +10,330 / +5,143 | +10,322 / +5,149 |
| elpd at zero counts / PA absences | −1,808 / −632 | −1,809 / −632 |
| > 0 at ζ = 0 (observed 55%, M0 6.7%) | 47.1% | 47.1% |
| 90/99% coverage (M0 50/72%) | 79/94% | 79/94% |
| counts ≥ 1,000 inside 99% (M0 0%) | 72% | 72% |
| ECE (M0 0.39) | 0.29 | 0.29 |
| P(present), inferred PA absences (M0 0.076) | 0.222 | 0.222 |
| P(y > 0), inferred zero counts (M0 0.012) | 0.194 | 0.194 |
| median λ ratio, range over species | ×0.55-4.35 | ×0.56-4.57 |
| SD of sources' mean residual (M0 1.28) | 0.94 | 0.94 |

- **By species,** the two lengths differ by at most 6 in count elpd
  (coustani) and at most 3 in PA elpd (arabiensis). The share above 0
  differs by at most 0.003 (leesoni), and 90% coverage changed for one
  record (quadriannulatus, 1 of 43). Against the production fit, count and
  PA elpd are up for all 18 species: counts +25 (leesoni) to +2,141
  (funestus), PA +118 (melas) to +598 (gambiae).
- **Share above 0 with ζ = 0** (which changes nothing here; observed in
  brackets): arabiensis 62% (57%), funestus 51% (56%), gambiae 79% (85%),
  coluzzii 72% (94%). The other 14 species reach 21-43% (20-67%).
- **Counts ≥ 1,000:** summed elpd −1,120 (M4 −1,171, production −4,759).
  Funestus 342,645 alone: −76 (M4 −81, production −1,173).
- **Parameters:**
  - γ_nb runs from 52 (leesoni) to 7,532 (funestus), ×0.84-×1.03 of
    full-length M4's.
  - The catch factor γ/ln(1 + γ) is 13 (leesoni, merus), 268 (arabiensis)
    and 844 (funestus).
  - α minus the production α runs from −2.00 (melas) to +4.00 (merus);
    15 of 18 are up (not arabiensis, coluzzii or melas).
  - ρ for indoor HLC is −0.36 (M4 −0.22, production −0.04). Over the nine
    methods ρ runs from −0.44 to 0.73.
- **Pareto k > 0.7:** 10 count rows (production 17, M4 4) and 95 PA rows,
  65 of them over 1 (production 30, M4 9). M1b_M4's PA elpd is
  approximate at those rows. The comparison with M4 below is also given
  without them.
- **Ranges at maxSSS** (ratio to the production fit's, reduced in
  brackets; a change with run length is read from M1b_M4's own range, full
  over reduced):
  - the same at both lengths: squamosus ×0.10 (×0.11), maculipalpis ×0.25
    (×0.26), pretoriensis ×0.46 (×0.47), arabiensis ×0.71 (×0.72) and
    gambiae ×1.52 (×1.47);
  - moucheti ×4.09 (×6.77): the change is in the reference. M1b_M4's own
    moucheti range is the same at both lengths (×1.01);
  - moved with run length: pharoensis ×1.27 (×0.90; own range ×1.41),
    funestus ×0.54 (×0.48; own ×1.14) and ziemanni ×0.71 (×0.91; own
    ×0.73). M0b moved neither pharoensis nor funestus (×1.00), but it moved
    ziemanni ×1.85.

  Four ranges change by more than ×2 (maculipalpis, moucheti, pretoriensis,
  squamosus). The reduced run had five because funestus, at ×0.48, was
  just past ×2.

### M1b_M4 against M4 at full length

The two hurdle fits differ only in the weight of the inferred records.
Paired on the same rows (difference, SE):

| M1b_M4 − M4 | Full length | Reduced |
|---|---|---|
| counts | +819 (73) | +815 (74) |
| at positive counts | +1,739 (32) | +1,736 (31) |
| at zero counts | −920 (53) | −921 (54) |
| PA | +6,090 (97) | +6,097 (96) |
| at presences | +6,898 (65) | +6,905 (65) |
| at absences | −809 (58) | −808 (58) |
| PO | +368 (16) | +363 (16) |
| background | −23 (80) | −7 (82) |

Leaving out the rows where either fit has Pareto k > 0.7 (11 count rows, 95
PA rows) gives the same picture:
- counts +874 (58): positives +1,728 (31), zeros −854 (31);
- PA +6,186 (83): presences +6,898 (64), absences −711 (36).

**By species:**
- M1b_M4 is ahead at reported positive counts and PA presences for all 18
  species. M4 is ahead at reported zero counts and PA absences for all 18.
  That split follows from M1b_M4 predicting a higher P(y > 0) than M4 at
  99.0% of reported counts, and a higher P(present) at 99.9% of PA records.
  So it doesn't decide between them; the totals below are not chosen by
  outcome.
- On PA in total, M1b_M4 is ahead for all 18 (+129 maculipalpis to +784
  funestus).
- On counts in total, M1b_M4 is ahead for 16 of 18, but not for two of
  the three focal species:
  - **arabiensis −151 (SE 25): M4 is better.** Its 531 zero counts (of
    1,225) outweigh M1b_M4's gain on the positives. M1b_M4 predicts 62%
    above 0 against 57% observed (M4 54%).
  - **funestus −3 (30): a tie.**
  - **gambiae +48 (11): M1b_M4 is better.** It predicts 79% above 0
    against 85% observed (M4 62%).
- The differences for nili (+7, SE 11), merus (+9, 8) and melas (+15, 8)
  are also within 2 SE. M1b_M4's largest leads are pharoensis +228 (46),
  rufipes +121 (12) and coustani +107 (13).

**The focal species' maps** (range ratio to the production fit, Jaccard
in brackets):

| | M4 | M1b_M4 |
|---|---|---|
| arabiensis | ×0.64 (0.63) | ×0.71 (0.64) |
| funestus | ×0.80 (0.78) | ×0.54 (0.49) |
| gambiae | ×1.05 (0.93) | ×1.52 (0.65) |

Their median λ ratios to the production fit are ×0.45, ×0.45 and ×0.61
under M4, and ×0.55, ×0.83 and ×1.7 under M1b_M4.

Full length changed none of this. Every difference above is within 16 of
the reduced one, and the largest such change (background) has SE 80.

### Recommendation after the full-length fits

| | production M0 | M4 | M1b_M4 |
|---|---|---|---|
| hours | 9.1 | 10.3 | 8.4 |
| rank R-hat max / bulk ESS min | 1.17 / 172 | 1.053 / 632 | 1.044 / 714 |
| > 0 at ζ = 0: all / arabiensis / funestus / gambiae (observed 55 / 57 / 56 / 85%) | 6.7 / 12 / 5 / 13% | 32.6 / 54 / 37 / 62% | 47.1 / 62 / 51 / 79% |
| > 0 at ζ = 0, the other 15 species (observed 20-94%) | 1-19% | 5-59% | 21-72% |
| 90 / 99% coverage | 50 / 72% | 74 / 91% | 79 / 94% |
| counts ≥ 1,000 inside 99% | 0% | 53% | 72% |
| elpd against production, counts: positives / zeros | | +8,591 / −888 | +10,330 / −1,808 |
| elpd against production, PA: presences / absences | | −1,755 / +177 | +5,143 / −632 |
| P(present) at the inferred PA absences | 0.076 | 0.066 | 0.222 |
| median λ ratio to production, range over species | | ×0.45-0.65 | ×0.55-4.35 |
| ranges changing by more than ×2 | | 1 | 4 |
| catch factor γ/ln(1 + γ) | | 13-840 | 13-844 |

Full length changed none of the comparison, so the reduced ranking stands,
with M4 and M1b_M4 as the pair. Both now exist at the pipeline's settings
and converge with every term kept. Both fix much of the under-prediction
of positive counts. Choosing between them is still the inferred-zero
decision, which the scored rows cannot make.

- **M4, if the inferred zeros are real absences.** It is also the
  conservative choice while that question is open:
  - it is one change from the production model and keeps the inferred
    zeros as built;
  - it is better on arabiensis counts in total (+151, SE 25) and ties on
    funestus. These are totals over all of a species' reported counts, not
    rows chosen by outcome, and the reported rows favour discounting the
    inferred zeros, so M4's lead on arabiensis holds against that bias;
  - its maps stay closest to the production fit's (one range beyond ×2,
    squamosus ×0.48);
  - its P(present) at the inferred PA absences stays at the production
    fit's level (0.066 against 0.076). At the inferred zero counts it
    predicts above 0 at 0.057 (production 0.012, M1b_M4 0.194).

  Its cost is that positive counts stay under-predicted, most for funestus
  (37% above 0 against 56%), gambiae (62% against 85%) and the 14 other
  species besides coluzzii (5-19% against 20-67%). On PA it is behind the
  production fit in total (−1,578, SE 33).
- **M1b_M4, if the inferred zeros are partly unreliable.**
  - On the reported records it is ahead of M4 in total: counts +819 (SE
    73) and PA +6,090 (97); counts for 16 of 18 species and PA for all 18.
    These rows favour discounting the inferred zeros by construction.
  - It is nearest the observed share above 0 among the reported counts,
    overall (47.1% against 55%) and for funestus and gambiae.
  - Count and PA elpd are up against the production fit for all 18
    species.

  Its costs:
  - P(present) is 0.22 at the inferred PA absences (in-sample at w = 0.1;
    M4 0.066);
  - all its gain over M4 is at the reported positives and presences. It
    loses at every species' reported zeros and absences, as a fit that
    predicts more catches at 99% of rows must;
  - it is worse on arabiensis counts, where it predicts 62% above 0
    against 57% observed;
  - its maps change more: funestus's range ×0.54, gambiae's ×1.52, and four
    ranges beyond ×2;
  - w = 0.1 is the only weight tried.
- **Under either fit, λ is no longer catch per average HLC.** It is the
  occurrence intensity, and expected catch is ≈ λ′ × γ/ln(1 + γ). That
  factor runs from 13 (merus, leesoni) to about 840 (funestus). A λ map
  still ranks places within a species. Catch per HLC, and comparisons
  across species (dominant species, abundance cubes), need the factor in
  `predict_lambda()`. This is the user's decision, and it is the same for
  both fits.

### What is still inconclusive (after the full-length fits)

- **M1b_M4 against M4.** The choice turns on the inferred zeros, and no
  scored subset settles it. The common rows favour any fit that discounts
  them. Split by outcome, M4 wins at the reported zeros and absences and
  M1b_M4 at the positives, for every species. That split follows from
  M1b_M4 predicting more catches at 99% of rows. Only one weight (0.1) was
  tried.
- **Funestus counts** are a tie between the two (−3, SE 30). For nili,
  merus and melas the difference is within 2 SE.
- **Ranges.** Some thresholds move with the run alone:
  - with run length: coustani under M4 (own range ×1.76), and pharoensis
    (×1.41), funestus (×1.14) and ziemanni (×0.73) under M1b_M4;
  - between the production fit and the reduced M0: moucheti ×1.67;
  - between seeds (M0b): ziemanni ×1.85, moucheti ×1.66.

  For these species, a range change of up to about ×1.8 can come from the
  threshold alone. Pharoensis has 489 reported counts, so this is not only
  a problem of the species with little data.
- **There is no seed replicate at full length.** The yardstick is still
  the reduced M0 against M0b. The full-length fits match the reduced ones
  to within it.
- **Mixing against the production fit** can't be credited to the hurdle,
  because the starts differed. M4 and M1b_M4 had identical starts, and
  differ little (1.053 against 1.044).
- **PSIS at M1b_M4's PA rows:** 95 rows have k > 0.7. Without them, the
  comparison with M4 keeps its signs and sizes.
