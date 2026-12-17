# Count-options work: progress (read first when resuming)

Plan and results: `count_options.md`. Branch `explore_better_count_preds`;
nothing committed (the user commits). The 12:00 Fri 27 Nov deadline and the
75%/80% usage limits were lifted by the user (Fri 27 Nov 11:13, and "don't
stop at midday today, carry on until this series of tasks is finished"): the
limit is the week's allowance (100% 7-day).

## Follow-up series (from Sat 28 Nov 22:59): read this section first

The user, Sat 28 Nov ~23:05, before going to bed until the next day: do the
**inferred-zero audit** and the **catch-per-HLC maps**, then "think hard about
alternative options. this includes discussions back and forth with advisor
model". New fits, if any: reduced length first. The new raw data
(`va.data_20261116.csv`) stays out. "Do not overwrite any of the main pipeline
or existing results, including results from this session; just add to them."
The inferred-zero refits were offered and not chosen, so no new variant is
fitted ("Add no further variants without asking" stands): alternatives are
written up as proposals. Usage limit: the rest of the week's allowance.

- Outputs: `outputs/model_comparison/20261128_followup/` (new; scripts stop
  rather than overwrite). Write-up: `agent_notes/count_followup.md` (new).
- Done 23:10: `AGENTS.md` count-model open item and notes index point to
  `count_options.md` (asked for by the user).
- Done 23:13–23:24: `07_followup_eval.R` for M0, M4, M1b_M4 (3 min each;
  logs `20261128_followup/logs/eval_<fit>.log`, `eval_done`).
- Done 23:26: inferred-zero audit (`09_inferred_audit.R`, log `audit.log`).
- Done 23:31: residual maps (`08_residual_maps.R`, log `resid.log`).
- Done 23:36: catch per HLC (`10_catch_hlc.R`, log `catch.log`; the first
  scratch run's calibration table was wrong, `n = n()` overwrote the count
  column; fixed before the real run).
- Done 23:40: findings written to `count_followup.md` sections 1–3.
- Done between 23:40 and 23:46: advisor round 1. It asked for HLC-level checks robust to
  the largest records, the counts behind γ, premise checks for each
  alternative, and the missing audit tables.
- Done 23:48–23:55: `11_checks.R` and `12_size_occurrence_profiles.R` (logs
  `checks.log`, `profiles.log`; tables `check_*`, `profile_*`). Each was run on
  a scratch copy first.
- Done between 23:55 and 23:59: advisor round 2. It asked for size models scored on held-out
  sources, coefficients without the largest counts, a like-for-like HLC
  anchor, and the hurdle's two parts at HLC records.
- Done 23:59–00:01: `13_size_cv.R` (log `size_cv.log`; tables `sizecv_*`).
- Done 00:02–00:08: `count_followup.md` section 3 corrected (the hurdles do not
  get the single-collection HLC level right), section 2 completed (what
  licensed the "1 group" zeros, by method), section 4 written (findings,
  proposals A–D, order, inconclusive). Every number was checked against the
  tables. Added a dated correction and a pointer in `count_options.md`, and a
  row in the `AGENTS.md` notes table.
- Done between 00:09 and 00:11: advisor round 3. It asked whether the size
  against λ′ slope holds away from saturation and within method, and how far
  proposal A would fix the single-collection HLC level.
- Done 00:12: `14_headline_checks.R` (log `headline.log`; tables `headline_*`).
  The headline holds (slope 0.03–0.05 everywhere). A, in-sample, takes
  observed ÷ predicted at single-collection HLC records from 0.15 to 1.11.
  Notes updated.
- Read-only `tar_network()`: 83 targets are downstream of `raw_data_file`,
  `model_fit` among them. The uncommitted `_targets.R` edit, not made in this
  series, points `raw_data_file` at `va.data_20261116.csv`.
- Nothing running, nothing fitted, nothing staged or committed. Next, the
  user's decisions: whether to implement proposal A as a reduced fit (on M4,
  and M1b_M4 if wanted), and the inferred zeros (C, with B).
- User, Fri 4 Dec ~22:41: "save this into agent notes as something to follow
  up later". Parked, nothing fitted. The decisions, steps and caveats are in
  the new "To follow up" section at the top of `count_followup.md`; the
  `AGENTS.md` count-model open item points to it.

Last update: Fri 04 Dec 22:46 AEDT | 5h: 9% | 7d: 49%

## Last update (count-options series, finished)

Sat 28 Nov 04:53 AEDT | 5h: 13% | 7d: 52%

## Approved (user, Thu 26 Nov ~18:45)

Plan and settings (20 chains, 500 + 300); M4 log gamma ~ N(3, 2); M3 NB2 with
log k ~ N(-2, 2); M1b kept; output tag 20261126.

## Done

- Status line and usage scripts (`~/.claude/scripts/`); settings backup in
  `~/.claude/backups/`.
- Inputs exported read-only from the store to
  `outputs/model_comparison/20261126/inputs/` (inputs.rds + four 10 km tifs).
- M0 timing; cheap check; plan (`count_options.md`).
- Starting values for every fit (`co_initials()`; see count_options.md
  "Starting values"). NB2 log pmf in log space (greta's negative_binomial
  gave -Inf at NB2's level).
- Smoke tests of all 7 variants (`outputs/model_comparison/20261126/smoke/`):
  R reconstruction (`co_score.R`, `co_check_greta()`) matches greta to
  ~1e-11 relative; all log-likelihoods finite; scoring + maps run for M0, M3,
  M4, M1a.
- Simulation checks M3, M4 passed (results in count_options.md).
- fit_M0 done (19:24-20:54, 90 min, 5% bad in warm-up); score_M0 done
  (20:54-21:16, 21 min alongside the M0b fit). M0 rank R-hat max 1.26
  (beta_raw; alpha 17/18 and sampling_re 9/9 over 1.1), as expected for
  800 iterations; M0b is the yardstick.
- fit_M0b done (20:54-22:18, 84 min); score_M0b done 22:33. M0b rank R-hat
  max 1.22. `02_compare.R outputs/model_comparison/20261126 M0 M0b` run
  (22:35): M0b - M0 elpd, count + pa 9.1 (SE 4.7), counts 3.7 (4.7), pa 5.5
  (0.75); P(y>0) and coverage identical to 3 decimals; range changes up to
  x1.85 (ziemanni), x1.66 (moucheti), x1.26 (pretoriensis): thresholds of
  low-data species are unstable even between seeds.
- 22:40: M2's zeta SD now starts at M0's 0.1 (`co_initials(zeta_sd0=)`);
  combinations M1a_M4, M1a_M3, M1b_M4 added to `run_fit.R`; `co_fit_model()`
  stops on M1b + NB2. Smoke tests `smoke/smoke_init_{M2,M2_M3,M2_M4,M1a_M4,
  M1a_M3,M1b_M4}`: all ran, R matches greta (~1e-11), log-likelihoods finite
  (`smoke/smoke_init_combos_check.log`).
- `02_compare.R` now carries the M0b yardstick (`*_m0b_abs`,
  `*_within_m0b`) in every per-species table; rerun on M0 M0b 22:43.
- count_options.md: "Results" section started (M0 vs M0b written).
- fit_M4: sampled and saved 22:18-23:22 (64 min; `fits/M4.rds` complete), but
  its status says failed (exit 1): Rscript reads a script as it runs, and
  `run_fit.R` was edited at 22:40, so after the fit it read garbage. Being
  scored as `score_M4r` in `runs_rescore/` (started 23:24).
- **Trap:** while `fit_M3` and `score_M3` run (to ~01:15), do not edit
  `run_fit.R` or `score_fit.R`: their command lines use `Rscript <file>`.
  The queued M2, M1a, M1b fit and score lines now use
  `Rscript -e 'source("<file>")' <args>` (parsed whole at start, so edits
  can't break them); combinations must be queued the same way. Queue backups
  `queue.txt.bak_2325`.
- score_M4r done 23:39; `02_compare.R ... M0 M0b M4` run 23:43; M4 results
  written in count_options.md.
- fit_M3 done (23:22-00:51, 88 min), score_M3 done 01:07; compared 01:12
  (`02_compare.R ... M0 M0b M4 M3`); M3 results in count_options.md. The
  `run_fit.R`/`score_fit.R` edit trap is over (all remaining jobs use
  `source()`).
- Leaning for the combinations (decide after M2, M1a, M1b): M3 has the
  biggest elpd but its NB2 PA link caps P(present) at small k and λ loses
  its scale; M2_M3 tests whether an estimated zeta SD raises k. M2_M4 the
  other natural one.
- fit_M2 done (00:51-02:10, 79 min), score_M2 done 02:23; compared 02:28
  (`02_compare.R ... M0 M0b M4 M3 M2`). M2 **not converged** (R-hat 4.95,
  σ_ζ chains 3.8-5.2 and still rising from the 0.1 start). New
  `03_count_zeta0.R` (count metrics with ζ = 0, per-chain checks; caches
  `fits/<id>_zeta0.rds`), run 02:34 on M0 M0b M4 M3 M2: M2's whole count
  gain is in ζ (share above 0 at ζ = 0 is 4.7%, against M0's 6.7%); all 20
  chains agree. M2 results in count_options.md.
- **Combinations: M2_M4 and M2_M3 dropped** (M2 unconverged, gain in ζ not
  λ). Candidates M1a_M4, M1a_M3, M1b_M4 (count_options.md "Combinations").
- fit_M1a done (02:10-02:55, 45 min), score_M1a done 03:11; compared 03:19.
  New `04_inferred_check.R` (predicted P(y>0) / P(present) at the inferred
  records, a diagnostic, not elpd; caches `fits/<id>_inferred.rds`), run
  03:23 on M0 M0b M4 M3 M2 M1a: M1a predicts P(present) 0.66 at the 65,806
  inferred PA absences (M0 0.076).
- **03:27: fit_M1a_M4 and score_M1a_M4 queued at 03:25, then set to `held`**
  (status files say so). M1a's PA gain includes −3,146 at reported absences
  (P 0.30 → 0.60), and it predicts presence at most inferred absences, so
  the inferred-record handling is the open question and M1b answers it.
  Combination 1 is chosen when fit_M1b finishes (from `03_count_zeta0.R` +
  `04_inferred_check.R` on M1b.rds, ~2 min): M1b_M4 if M1b keeps much of
  M1a's low-data count gain with inferred-absence P near M0's, else M1a_M4.
  To run a held job, set its status file (both queues) back to `queued`
  (the runner rescans every 30 s), or append a new line.
- fit_M1b done (02:55-04:12, 77 min). `03`/`04` checks on M1b (04:13):
  share above 0 at ζ = 0 is 15.6% (M0 6.7%, M1a 30.8%); P(present) at
  inferred PA absences 0.255 (M0 0.076, M1a 0.66; in-sample at w = 0.1).
  **Combination 1 = M1b_M4**, queued 04:14 (new lines in both queues;
  backups `queue.txt.bak_0414`), running from 04:14. M1a_M4 stays `held`
  (a candidate for combination 2).
- score_M1b done 04:24; compared 04:32 (`02_compare.R ... M0 M0b M4 M3 M2
  M1a M1b`); M1b results in count_options.md.
- **Combination 2 = M1a_M4**, released from hold 04:33 (both status files
  `queued`); it runs after M1b_M4.
- fit_M1b_M4 done (04:14-05:14, 60 min), score done 05:26; `03`, `04` and
  `02_compare.R` (all but M1a_M4) run 05:27-05:35; M1b_M4 results in
  count_options.md (best count fit so far: 47% predicted above 0 with ζ = 0;
  cost at zeros).
- fit_M1a_M4 done (05:14-05:54, 39 min), score done 06:00. Final `03`,
  `04` and `02_compare.R` on all nine fits 06:00-06:05; summary table
  `tables/summary_all_fits.csv` (`05_summary_table.R`, from the stored
  tables). Figures looked at. M1a_M4 results, "Summary and recommendation",
  ranking and "What is inconclusive" written in count_options.md.
- 06:13: summary rewritten after review. M4 and M1b_M4 are now a
  recommended pair, with the zero/absence-row splits: the common rows favour
  discounting the inferred zeros. Added ECE and ESS for every fit, a key
  parameter table, the hurdle catch factor per species, and the note that
  the reduced fits used the store's data (`va.data_20260616.csv`), not the
  file `_targets.R` now names.
- **All fitting done.** Both runners stopped at 06:09 (`STOP` files in
  `runs/` and `runs_score/`); nothing queued, running or held.
- Scoring tested on the smoke fits of every variant (M2's estimated zeta SD,
  M1b, both combinations: R matches greta, log-likelihoods finite).
  `02_compare.R` runs end to end on smoke scores (test output in the
  session scratchpad, not the repo).

## Full-length fits (user, Fri 27 Nov 09:46: "do number 1")

"Number 1" of the ranking: full-length fits of M4 and M1b_M4, on this laptop
(nothing on Spartan). Everything is in `outputs/model_comparison/20261127_full/`.

- Settings are the pipeline's: 2000 warm-up + 1000 samples, 40 chains, 8 cores,
  seed 1. The data is the same `inputs.rds` as the reduced fits, i.e. the
  store's `model_data_spatial_cx` (from `va.data_20260616.csv`), which is the
  data the production fit (2026-11-22) used. The new raw file would need the
  user's `tar_make()`.
- **Reference = the production fit** (full-length M0 on the same data), from
  its 1,000 stored draws (`outputs/draws/coef_draws.rds`, 25 per chain), so no
  third full-length fit is needed. New script `06_reference_from_production.R`
  writes `fits/M0.rds` (reduced M0's data objects + those draws; the
  hyperparameters `alpha_mean`, `alpha_sd`, `gamma_mean`, `gamma_sd` are not
  stored and are dropped). **Validated** against
  `extras/count_misfit/README.md`, computed independently from the same
  draws: 9.0% predicted above 0 on the 4,397 reported counts (README 9.0%),
  1.2% on the 13,943 inferred count zeros (README 1.2%).
- Its convergence in `tables/convergence.csv` will come from 25 draws per
  chain, so it is rough. Use the production fit's own values instead:
  rank-normalised R-hat max 1.17 (`beta_raw`), minimum bulk ESS 172
  (`coef_draws$convergence`); classic R-hat max 1.088
  (`tar_read(resids_and_rhats)$rhats`).
- 09:51: fit runner started (`runs/`, runner PID 47279): `fit_M4`, then
  `fit_M1b_M4`. Command lines use `Rscript -e 'source(...)'`, so editing a
  script can't break them.
- `05_summary_table.R` changed: the 64-minute M4 override now applies only
  in `20261126`; a fit without a status file (the reference) takes its
  minutes from `fit$timing`.
- Score queue `runs_score/queue.txt`: every job waits until both fits have
  finished (memory), then `score_M4`, `score_M1b_M4`, `03`, `04`, `02_compare`,
  `05` on the fits that were scored. `score_M0` (the reference) was run by
  by hand to test the scoring path (status file written by hand). The first
  try failed: `summarise_draws` rejected the NA hyperparameter columns, so
  06 now drops them. The rerun was done 09:54-10:09 (15 min, beside the fit).
  Its elpd matches the reduced M0's within the M0-to-M0b gap: counts −26,320
  vs −26,314; PA −20,550 vs −20,551; PO −35,875 vs −35,874.

## Full-length runs: done (nothing running)

- `fit_M4` done 09:51-20:08 Fri 27 Nov (10.3 h; `fits/M4.rds` 1.15 GB).
- `score_M4` was run by hand beside the M1b_M4 fit (20:29-20:48). The queued
  score_M4 job was killed at 20:09 so it would not run twice, so its status
  file in `runs_score/status/` says failed (exit 143); the by-hand run then
  rewrote it as done. Its first try (20:09-20:24) hit R's 16 GB vector limit
  in `coda::gelman.diag()` (about 21 GB at 40 chains); `score_fit.R` now uses
  the pipeline's `R/gelman_rhat.R`, checked identical to coda on the reduced
  M0 (log of the first try: `runs_score/logs/score_M4_try1_memory.log`).
- `fit_M1b_M4` done 20:08-04:33 Sat 28 Nov (8.4 h, exit 0; `fits/M1b_M4.rds`
  1.15 GB).
- `score_M1b_M4` done 04:33-04:39; `post_zeta0`, `post_inferred`,
  `post_compare`, `post_summary` (`03`, `04`, `02_compare.R`, `05` on M0 M4
  M1b_M4) done 04:39-04:41, no errors. Tables and figures in
  `20261127_full/tables/` and `figures/`.
- Both runners stopped (`runs/STOP` 04:33:58, `runs_score/STOP` 04:41:08).
- 04:41-04:50: analysis (scratch scripts `b_*.R` in the session scratchpad,
  not the repo) and the write-up in count_options.md:
  - "M1b_M4 at full length against the production fit": the results equal
    the reduced M1b_M4's (full minus reduced: counts +3.8 (2.3), PA −4.9
    (1.1)); rank R-hat 1.044, none over 1.05, minimum bulk ESS 714.
  - "M1b_M4 against M4 at full length": unchanged from the reduced pair
    (counts +819 (73): positives +1,739, zeros −920; PA +6,090 (97):
    presences +6,898, absences −809). By species, M4 is better on
    arabiensis counts (−151, SE 25), funestus ties (−3, SE 30), gambiae
    favours M1b_M4 (+48, SE 11).
  - "Recommendation after the full-length fits" and "What is still
    inconclusive".
  - Corrected in the M4 section: moucheti's apparent range change with run
    length is in the reference (the production fit's moucheti range is ×1.67
    the reduced M0's; M4's own range is unchanged). Deleted the sentence that
    M1b_M4 had more to gain from full length (it did not).
  - Pointers to the full-length results added to the reduced summary.
- 04:51-04:53, after review: the zero/absence and positive/presence splits
  are no longer called the unbiased rows (reduced point 2, ranking, the
  full-length sections). They are chosen by outcome, and M1b_M4 predicts a
  higher P(y > 0) than M4 at 99.0% of reported counts and a higher
  P(present) at 99.9% of PA records, so each split favours one fit almost
  automatically. The M4 lean now rests on totals and on what holds: its
  arabiensis count total (+151, SE 25), one change from production, maps
  closest to production.

## User, Fri 27 Nov 11:13

"Carry on with fits and write results into count_options.md and carry on
runs. You can use full Claude usage budget for the week remaining if
needed." So the 12:00 stop and the 75%/80% limits are lifted. The new limit is
the week's allowance (100% 7-day). Time and usage are still printed at each
step.

## Next action

The series of tasks is finished: both full-length fits are fitted, scored,
compared and written up. Nothing is queued or running. Nothing was staged
or committed.

Open for the user (count_options.md, "Recommendation after the full-length
fits"):
- the inferred-zero decision (M4 at full weight against M1b_M4 at w = 0.1);
- λ under the hurdle: map occurrence intensity, or add the per-species catch
  factor γ/ln(1 + γ) to `predict_lambda()`;
  - *superseded 29 Nov*: that factor pools every method and duration and is
    several times too large for a single HLC collection; see the follow-up
    section above and `count_followup.md`, sections 3–4;
- moving to `va.data_20261116.csv` needs the user's `tar_make()`, and the
  chosen variant would be refitted on it.

Add no further variants without asking. Never rerun a completed fit.
