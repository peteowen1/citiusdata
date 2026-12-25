# THE DEPLOYED CONFIGURATION -- one definition, sourced by every script that
# ships a number.
#
# Why this file exists. On 2026-07-31 an audit found that all five shipping
# scripts were running a materially different model from the one the backtest
# had validated: the harvest (308k rows) instead of the corpus (4.99M), a
# calibration dated three vintages back, and no field prior or aging projection
# at all. Nothing was broken and nothing errored -- each script simply named its
# own inputs as literals, so promoting a winner meant editing five files and
# forgetting one was invisible.
#
# The same failure had already happened twice at smaller scale (wind silently
# dropped when the corpus was promoted; a widened sigma written to a field
# nothing reads). Both were recorded as lessons; neither changed the structure
# that produced them. This does.
#
# RULE: no shipping script names a model input directly. If a script needs an
# artefact or a parameter, it comes from DEPLOYED, and promoting a change is a
# one-line edit here.

DEPLOYED <- list(
  # Bump on every promotion. Written into prediction outputs so any artefact can
  # be traced to the configuration that produced it.
  # Must contain the arm exactly as derived from the calibration FILENAME
  # (`calibration_corpus_wac_coast_0904.rds` -> `wac_coast_0904`), because the
  # stamp is the only thing a reader of a published card can use to tell which
  # model produced it. Dropping the `_0904` made the stamp name a different arm
  # from the file it actually loads.
  # The wiring test extracts `arm` as the filename minus prefix/suffix, VERBATIM
  # with its underscores intact, and demands it appear as one contiguous fixed
  # substring of the stamp -- not just "the same words somewhere". Splitting it
  # with other tags in between (my first attempt) failed the check even though
  # every token was present, because the check is on the literal filename
  # remainder, not on token membership.
  stamp = "2026-12-14 wac_coast_0904_full2_altitude_physics_noroad_refit1031_ss080 (corpus to 2026-11-15, catalogue tiers ed80109b; sigma_context x0.8, ctxsd strip4fam evparams5, debias OFF, blend OFF; thin_blend E + page_rank ON; citius#50 smooth altitude physics + cross_event_prior ON gamma=0.75 source_damp=0.50)",

  # HISTORY -- what the model learns from.
  # The corpus is worth 10-50x every parameter change of the week combined:
  # paired on 28,737 common marks with aging, cohort and outcomes held fixed,
  # marks MAE 2.216% -> 2.007% (t = +23.8), gold Brier t = +18.5, medal t = +24.2.
  # Mean w_total 1.59 -> 7.47. Read through the partitioned store: 0.39s per
  # query against 46.1s for the .rds, because every query filters on event_id.
  history_store = "athletics_corpus_store",
  history_rds   = "athletics_corpus.rds",

  # CALIBRATION -- corpus + wind + sigma rescaled to the forecast context.
  # csigma is the largest placings win recorded: gold Brier 0.05571 -> 0.05428
  # (t = -13.63, p = 3.4e-42), medal 0.12511 -> 0.12354, marks unmoved. Marks
  # staying flat is the point -- sigma is a spread parameter, not a location one.
  #
  # PROMOTED 2026-08-13. THIS IS TWO CHANGES, NOT ONE -- read both before
  # attributing anything to either:
  #
  #   1. CORPUS REBASELINE. The previous file was fitted 2026-07-31; this one on
  #      the current 6,656,700-row corpus. Not separately A/B'd, because the
  #      corpus is the standing default and the previous file predates the
  #      fit_wind_effect() fix.
  #   2. COASTING TRAIT, newly read by estimate_ability(). Heats carry 2.9x the
  #      precision of finals while the population heat offset corrects only
  #      -0.59%, so an elite athlete's jogged qualifiers outweighed their
  #      finals. This is the Werro defect; the mechanism lives with the code in
  #      citius/R/ability.R (.adjust_history_to_target, coasting block) and the
  #      full story in ../../docs/incidents/werro-underrated-2026-08-13.md --
  #      ONE canonical copy each, do not re-expand it here.
  #
  # MEASURED, leakage-controlled -- the trait is per-athlete, so it was refitted
  # with the 98 scored competitions EXCLUDED and rescored, which cost ~20% of the
  # raw gain. Against a same-corpus control (ctrA), 1,330 races:
  #   elite  gold Brier -1.99% (p = 2.3e-07), medal -1.46% (p = 2.0e-07)
  #   majors gold Brier -4.13%, logloss -4.75% (p = 0.048)
  #   favourite wins 47.8% -> 49.3%
  #
  # KNOWN COST, accepted: raw marks regress on the non-judging populations --
  # T2 +0.51% MAE (p = 2.1e-06), all-finals +0.21% (p = 0.0009) -- while CENTRED
  # marks improve (-0.40%). That gap is a level shift: lifting jogged heats
  # raises ability levels, so absolute marks run fast. Correctable, and queued.
  #
  # The DEPLOYED file carries the trait fitted on the FULL corpus. The excluded
  # refit was a measurement device; there is no leakage when forecasting races
  # that have not happened.
  # PROMOTED 2026-09-04, replacing calibration_corpus_csigma_coast.rds. Same
  # corpus and the same coasting trait; the ONE input that differs is which
  # label the tier offsets were fitted on -- the catalogue's meet_tier (WAC:
  # OW/DF/GW/GL -> T1, A/B/C/D -> T2, E/F -> T3) instead of the feed's
  # per-result `tier`, which is internally inconsistent (one meeting can carry
  # four grades across its own results) and whose fitted scale was not even
  # monotonic (mid corrected 1.43% while low corrected only 1.22%).
  #
  # This exact change was REJECTED on 2026-08-29 (T1 marks MAE +3.15% worse,
  # p=3e-15) and that verdict stood until the catalogue underneath it was
  # rebuilt. Re-run 2026-09-04 on 53,311 paired M1 predictions across 74
  # events: marks MAE 2.495% -> 2.428% (-2.68%, p=1.9e-283), gold logloss
  # 0.1675 -> 0.1662 (p=1.3e-04), medal logloss a tie (p=0.785). No metric
  # traded against another, which is the shape of a real fix rather than a
  # tuning knob.
  #
  # PAIRED WITH build_stores.R's join_tier = TRUE. This file names a
  # meet_tier-FITTED calibration, so the history it is applied to must CARRY
  # meet_tier. Promoting one without the other applies offsets fitted on one
  # label set to a different label set -- silent, and no test fails.
  #
  # TWO THINGS TO KNOW BEFORE TRUSTING THIS FURTHER, both recorded rather than
  # buried. (1) The reversal is not attributed: the 2026-09-04 population is
  # not size-matched to the run it overturned, so "the catalogue fixes did it"
  # is likely but unproven, and the test that would settle it was skipped in
  # favour of shipping. (2) It is not uniform -- ~19 of 67 events got WORSE,
  # concentrated in Hammer Throw M (+0.233pp), High Jump M (+0.232) and W, the
  # race walks, and 1500m M. Per-event table:
  # citiusdata/data/wac_reverify_by_event_0904.csv.
  # PROMOTED 2026-09-06 (evening): the same calibration with three tables
  # attached by build_calibration_compose.R -- $condition_sd_context (shared
  # shock per event x tier x round), $spread_scales (per-family multipliers
  # fitted on hold-out residuals, method validated out of sample: 2024 finals
  # 50% interval covers 48.8%, 90% covers 89.7%, from 62.5% / 96.2%), and
  # $race_shock with the EB-shrunk race table (read only when adjust_race is
  # TRUE). Everything the old file had is unchanged in this one.
  # 2026-09-07 05:15: _full2 adds the per-race, family-gated race-shock strip
  # ($race_shock with by_race beta and families = sprint/hurdles/jump/throw,
  # composed from calibration_race_eb_perevent_persist5.rds). Full-simulation
  # arm vs the control: medal logloss pooled -0.41% (sprint -1.93%, throw
  # -0.29%, jump +0.40%, hurdles +0.10%), marks MAE pooled -0.27% (sprint
  # -0.85%, jump -1.08%, throw -1.12%). Jumps are the watch item.
  #
  # PROMOTED 2026-09-18: _altitude_banded_noroad adds $altitude
  # (compose_altitude_calibration.R), a per-(family, sex, band) correction, road
  # zeroed. A LINEAR per-km fit was tried first and rejected: it made 9,677
  # sea-level races significantly worse (t=4.36) because a slope predicts a
  # shift where the true effect is ~0 -- the fit's own banded diagnostic had
  # already shown this and it was read past twice. Refit as a step function,
  # <200m the reference band, beta=0 there by construction. Full-simulation arm
  # vs the control, same 120-meet pool, 748 races: marks significantly better
  # (pooled -0.0027pp, t=-4.14, p<0.0001; MAE -0.0028pp, p=0.0037), concordance
  # flat (+0.0161pp, p=0.685), gold Brier flat (-0.09%, p=0.336), medal Brier
  # flat (+0.05%, p=0.539). Road excluded throughout: its regressor is invalid
  # for the family (alt_m is a start-city point elevation; a road course climbs
  # and descends away from it), confirmed by the >2200m band staying
  # significantly damaged (t=3.46) under banding alone and vanishing exactly
  # (0.0000) only once road was also zeroed.
  # HONEST LIMIT: does not clear the pre-registered gold<=-1% relative
  # threshold that promoted the race-shock strip above -- this is a marks
  # improvement with no measured placings cost, not a placings win. Full
  # evidence: docs/reviews/altitude-arm-2026-09-17.md, DECISIONS.md 2026-09-18.
  #
  # PROMOTED 2026-09-20: `_refit` is the SAME composition refitted on the
  # current corpus (33,431 meets to 2026-09-13, against 32,089 to 08-27). The
  # `0904` in the name is the chain's family name, not the corpus date -- the
  # provenance carries the real dates. Found by the leakage audit
  # (docs/plans/leakage-noleak-chain-2026-09-19.md): seeing its own outcomes
  # bought the old file ~0.2% Brier, while the fresher corpus alone bought gold
  # Brier -0.85% and marks -0.013pp on the same 60-meet M1 pool. Rebuilt with
  # `_run_noleak_chain.ps1` (CITIUS_NL_TAG=refit CITIUS_NL_EXCLUDE=0), ~50 min.
  # Refresh again whenever the corpus moves a season: the vintage is worth
  # more than any single term.
  #
  # PROMOTED 2026-09-20 (Pete, "promote sigma 0.8"): `_ss080` is the refit with
  # `sigma_context$ratio` x 0.8 (the finals-spread scale), nothing else changed;
  # provenance$sigma_scale records it. Measured on the pre-refit file, same
  # composition, 60 M1 meets: gold Brier -2.27% (p=0.0001), medal -1.34%
  # (p=0.0002), log-loss no cost, concordance flat, favourites' gap +9.9pp ->
  # +4.9pp; 0.8 is an interior optimum on log-loss (0.7 turns medal log-loss
  # +1.27%). Not re-measured on the refit itself. Evidence:
  # docs/reviews/sigma-scale-arm-2026-09-19.md. Reversible: name the `_refit`
  # file and drop `_ss080` from the stamp.
  #
  # PROMOTED 2026-10-31 (Pete, "go"): `_refit1031_ss080` is the same
  # composition refitted on 33,955 meets to 2026-10-25 and on the republished
  # catalogue (citiusdata#54: 6 Diamond-League-named E/F meets T1 -> T3), then
  # the same x0.8 (recipe checked: it rebuilds `_refit_ss080` from `_refit`
  # exactly). Unscaled refit vs the 09-20 `_refit`, both scored on today's
  # 60-meet M1 pool (324 races): gold Brier -0.09% (p=0.044), medal -0.05%
  # (p=0.025), marks MAE -0.001pp (p<0.0001, 5,464 rows), concordance +0.03pp
  # (p=0.43); distance marks the one family worse (+0.0048pp, n=114). The
  # pool is an evenly spaced sample of the meet list, so the control was
  # re-run on today's list (bt_cache_refit_ctrl1031) -- the 09-20 cache scored
  # different meets. Reversible: name the `_refit_ss080` file and restore the
  # 2026-09-20 stamp.
  # PROMOTED 2026-12-14 (citius#50): `_altitude_physics_noroad_refit1031_ss080`
  # replaces the legacy 5-band step-function $altitude with citius#50's smooth
  # two-term air-density + hypoxia physics model (fit_altitude_effect(), h0=200m,
  # hierarchical EB shrinkage per event toward family x sex prior, road excluded),
  # fitted on 5.36M outdoor corpus rows. Every other slot is byte-identical to
  # `_altitude_banded_noroad_refit1031_ss080`.
  calibration = "calibration_corpus_wac_coast_0904_full2_altitude_physics_noroad_refit1031_ss080.rds",

  # AGING -- Two-Way FE (calendar-year period-shock controlled) smooth concave
  # difference curve (fixes 2017-2023 super-shoe bias in road running).
  aging = "aging.rds",
  # M6_Hybrid_OU_Age projection (OOS-validated across 1.64M 2024-2026 holdout
  # marks; hyperparameters tuned strictly on <= 2023): additive age delta
  # alpha_age * (mu(age_now) - mu(age_ref)) + OU reversion toward
  # prior_mu + ou_mu_repl_z * sigma_between over inactivity gap.
  aging_projection = list(
    method = "hybrid_ou_age",
    alpha_age = 0.7226,
    ou_tau = 40.4694,
    ou_grace = 0.0057,
    ou_mu_repl_z = -0.3118
  ),

  # HALF-LIFE. 365 selected by A/B on out-of-sample ranking skill over 5,872
  # races, not by fit_half_life() (which optimises next-result MAE and returns
  # 90 for sprints). Road and walk are varied because those two families have
  # real evidence: t = +8.24 on marks, p = 1.8e-16. The mechanism is race
  # FREQUENCY, not physiology -- a marathoner races twice a year.
  #
  # HURDLES=180 added 2026-09-02: fit_half_life() had measured hurdles wanting
  # ~180 days since the original comment above was written, but it was never
  # adopted (same "don't trust fit_half_life() blindly" caution that kept
  # sprints at the default). Adopted now on the same evidence bar as
  # road/walk -- a direct out-of-sample marks-MAE A/B, not the fit -- using
  # the new CITIUS_BT_MARKS_ONLY fast path (backtest_athletics.R skips
  # simulate_event() for a marks-only comparison; see its own comment for why
  # that's exact, not approximate). 277 T1+T2 meets, 2023-01-01 holdout,
  # hurdles=180 vs the 365 default: family-level -5.53% MAE (p=2.04e-16, 100
  # races), and EVERY OTHER FAMILY IS BYTE-IDENTICAL BETWEEN ARMS (p=NaN,
  # zero-variance diff) -- confirming the effect is isolated to the changed
  # variable, not a vintage/pool confound. Per hurdles event: 400mH-M -5.84%
  # (p=2.6e-4, the event that motivated this test), 400mH-W -7.53%
  # (p=1.2e-5), 100mH-W -6.96% (p=1.5e-9), 110mH-M -1.62% (p=0.078, weak).
  # This tests marks MAE only -- MARKS_ONLY cannot produce p_gold/p_medal, so
  # there is no ranking/medal-skill evidence for this specific change, unlike
  # the 365 default itself. That gap is accepted here on the same basis the
  # road/walk precedent already accepted a marks-only justification.
  half_life = 365,
  hl_family = c(road = 1095, walk = 730, hurdles = 180),

  # FIELD PRIOR. Shrink a thinly-evidenced entrant toward the FIELD rather than
  # the unconditional event mean, which includes a long tail of athletes who
  # never contest a final. Weight 0.5: marks MAE 2.642% -> 2.533%, medal Brier
  # t = +8.33, no significant gold cost. Weight 1.0 predicts marks best but
  # damages gold (t = -6.34) by compressing the field.
  prior_weight = 0.5,

  # History depth per estimate. TWELVE YEARS, and do not shorten it on the
  # argument that old marks carry negligible weight -- w_total is a SUM and it
  # drives shrinkage. Cutting to seven years moved p_gold by up to 0.246.
  history_days = 4380L,

  # FAMILY-POOL MARKS DEBIAS, gated to four families. PROMOTED 2026-09-06.
  #
  # WHAT IT CORRECTS. The coasting trait (see CALIBRATION above) lifts jogged
  # heats, which raises ability LEVELS, so absolute marks run fast. That cost
  # was recorded there as "correctable, and queued" on 2026-08-13. Measured on
  # 2026-09-05 (docs/reviews/marks-lose-to-last5-2026-09-05.md) it is a
  # PER-FAMILY level bias that cancels globally: throw +2.03%, jump +1.41%,
  # hurdles +1.37%, sprint +1.30% optimistic, road -1.79% PESSIMISTIC, pooled
  # -0.05%. Every global bias check therefore called the model unbiased.
  #
  # WHAT THIS DOES. Subtracts a fitted per-event level offset (percent of mark,
  # event shrunk toward family x sex, fit by fit_family_pool_offsets.R on the
  # WAC control arm with data strictly before 2020-01-01) from `ability` in
  # deployed_ability(). It is a per-event CONSTANT, so every entrant in a race
  # moves together and placings, p_gold and p_medal are unchanged bit-for-bit;
  # only the predicted mark moves. check_deployed_debias.R asserts both.
  #
  # WHY GATED. Applied blanket on the M1 2020+ goal set the debias took
  # events beating last-5 on marks from 18 to 25 of 54 with zero event-level
  # regressions, but pooled MAE got WORSE (+23.7%) because road/marathon are
  # 36% of predictions and were pushed the wrong way. Per family, control ->
  # debias marks MAE (goal_by_event_fullhistory_0905 vs _debias_0905):
  #   sprint  -21.2% (8 of 8 events better)   road     +40.8% (1 of 6 better)
  #   hurdles -18.3% (5 of 6)                 middle    +9.5% (1 of 6)
  #   jump    -10.4% (8 of 8)                 combined  +5.0% (0 of 2)
  #   throw    -9.8% (7 of 8)                 distance  +3.7% (4 of 8)
  #                                           walk      +1.8% (0 of 2)
  # The gate is the four families where it wins -- exactly the four the family
  # bias table predicted. Every one of the +6 flipped events is in them, so the
  # gated version keeps the whole gain and drops every regression.
  #
  # OPEN, recorded not resolved: road's +40.8% under a ~1pp correction is too
  # large for a level shift alone (Marathon M 2.90% -> 4.27%). Its fitted
  # offset is -0.98 (fs_map road|M) while the family runs 1.79% pessimistic, so
  # the sign should HELP. Something about how the offsets are fitted for road
  # is wrong and has not been chased; the gate makes it moot for shipping.
  # DISABLED 2026-09-07 13:30, hours after the race-shock strip was promoted.
  # The two corrections address the SAME optimism in the SAME four families and
  # now stack. Measured on the gate-verified marks lab (T1 finals 2025-2026, 39
  # scoreable events, a config reproducing estimate_ability() to 0.0000%):
  # turning the debias off improves marks MAE in ALL 27 gated events -- sprint
  # -27.8%, hurdles -26.8%, throw -16.0%, jump -15.7% -- and takes events
  # beating last-5 from 10 to 18 of 39, pooled from +11.5% worse than the
  # baseline to -0.5% better. Ungated families are bit-identical either way.
  #
  # Both promotions were individually correct on their own evidence: the debias
  # won on a PRE-STRIP model (2026-09-05, 18 -> 25 events on the 2020+ set), and
  # the strip won with the debias OFF (2026-09-07 full-sim arm, medal logloss
  # -0.41%, marks -0.27%). Neither arm tested them together. This is the
  # double-count.
  #
  # The offsets are stale as well as redundant: fitted with a 2020-01-01 holdout
  # on a model two calibrations old. Re-enable only after a refit against the
  # CURRENT model, judged on the standard apparatus with the strip on.
  family_debias = NULL,

  # ---------------------------------------------------------------------------
  # LIVE LEVERS THAT MOVE THE LEVEL OF PREDICTIONS. Keep this list current.
  #
  # It exists because on 2026-09-07 the family debias and the race-shock excess
  # strip were promoted eight hours apart, each validated against a control
  # lacking the other, and together they removed the same optimism twice --
  # marks 16-28% worse per family. No fingerprint could catch it, because both
  # arms were internally valid. Before promoting anything that shifts the level
  # of a prediction, read this list and ask what else already shifts the same
  # quantity for the same population.
  #
  #   adjust_race       ON   strips non-persistent race shock from history;
  #                          lowers ability in sprint/hurdles/jump/throw
  #   family_debias     OFF  refuted on top of the strip, see below
  #   marks_blend       OFF  withdrawn 2026-09-07: blending with the baseline
  #                          is not a way to beat the baseline. See below.
  #   race_context      ON   changes spread, not centre
  #   event_params      ON   fitted per-event half_life, races_half_life,
  #                          trim_tactical and context_scale. Promoted 2026-09-09;
  #                          REPLACES hl_family rather than composing with it.
  # ---------------------------------------------------------------------------

  # RACE SHOCK, excess strip with fitted persistence. Built 2026-09-06,
  # PROMOTED 2026-09-07 alongside calibration_corpus_wac_coast_0904_full2.rds,
  # which carries the $race_shock table this needs. (Comment corrected
  # 2026-09-09: it still read "NOT YET PROMOTED -- flip to TRUE" while the
  # setting below was already TRUE, contradicting the LIVE LEVERS table above.
  # In the one file that exists to be the single source of truth, a comment
  # that disagrees with the value beside it is the whole failure mode.)
  # estimate_ability(adjust_race = TRUE) strips
  # (1 - beta) * (race effect - expected effect for that event x tier x round)
  # from every historical mark; beta by tier of the shocked race (top 0.53,
  # high 0.72, mid 0.86, low 1.02 on the 2026-09-06 fit). Judged by the
  # marks-only arm `backtest_excess_strip.rds` against ctrl_tierfix.
  adjust_race = TRUE,

  # RACE CONTEXT for the simulation. Built 2026-09-06, PROMOTED 2026-09-07
  # alongside calibration_corpus_wac_coast_0904_full2.rds, which carries the
  # $condition_sd_context and $spread_scales tables this needs. (Comment
  # corrected 2026-09-09; see the race-shock note above for why.)
  # Enabled, every shipping simulate_event() call gets
  # list(meet_tier, round_class) via deployed_race_context(), so the shared
  # shock and the mark-distribution spread are the cell's values (a T1 final
  # shares 0.33-0.96 of the event-wide shock by family) rather than the
  # corpus-wide ones. Judged by pit_coverage_check.R on 2024 and 2025 finals.
  race_context = list(enabled = TRUE, meet_tier = "M1"),

  # MARKS RECENCY BLEND: OFF, and it is a diagnostic lever rather than a model
  # component. Deployed at 0.5 on 2026-09-07 and withdrawn the same day.
  #
  # Pete's objection, which is right: "You can't blend with a baseline to beat a
  # baseline cause then you're stealing the baseline's info." A model containing
  # last-5 cannot be honestly scored against last-5; the term does nothing for
  # an athlete with no recent history, which is where prediction is hardest; and
  # it could only ever touch MARKS, never the ranking. That last point was sold
  # as a safety property and is really the tell -- a term that has to be kept
  # away from the quantity deciding medals is a patch on a metric.
  #
  # What it measured is still valuable and is now an open defect: mixing in a
  # plain unweighted mean of five raw marks improves held-out mark error by ~4%
  # and takes events beating that baseline from 18 of 44 to 36. So `ability` is
  # systematically wrong as a point forecast in a way a dumb average is not.
  # Finding and fixing THAT is the work. docs/reviews/marks-blend-2026-09-07.md.
  #
  # `estimate_ability()` still emits `recent_mean` -- it is the ingredient, and
  # the diagnostics need it. Nothing consumes it while this is 0.
  marks_blend = 0,

  # RACES-SINCE DECAY: not promoted. Inf is off, which is what runs today.
  #
  # A result carries half weight once the athlete has run this many more races
  # in the event, on top of the calendar `half_life`. Measured on 2024+ held out
  # against a like-for-like last-5 baseline, 44 events:
  #
  #   half_life 365, races Inf   28 of 44   MAE 2.1487   <- deployed
  #   half_life 730, races Inf   17 of 44   MAE 2.2420
  #   half_life 365, races 5     36 of 44   MAE 2.0939
  #   half_life 730, races 5     37 of 44   MAE 2.0791
  #
  # PROMOTE THE PAIR OR NEITHER. 730 alone is much worse than the deployed 365,
  # because a 365-day half-life had been doing two jobs -- discounting stale
  # form, and crudely capping how many results accumulate. Only once races-since
  # handles the second can the calendar decay relax to its real value.
  #
  # Blocked on the medal arm: this changes `ability`, so it moves finishing
  # orders, and nothing about marks licenses that.
  # docs/reviews/marks-blend-2026-09-07.md
  races_half_life = Inf,

  # PER-EVENT PARAMETER TABLES. PROMOTED 2026-09-09, after the medal arm.
  #
  # `scripts/fit_event_params.R` writes `data/event_params.rds`: one row per
  # event carrying `half_life`, `races_half_life`, `trim_tactical`,
  # `context_scale` and `peak_gamma`, each fitted on the fit years then shrunk
  # twice -- the event toward its family, the family toward the global value,
  # each in proportion to its own evidence.
  #
  # WHAT THE GATE ACTUALLY SAID. `_run_event_params_arm_chunked.ps1` ran both
  # arms to completion over 395 meets (2026-09-09), ctrl = this config without
  # the table, event = with it. On M1, 1,760 races / 28,457 predictions:
  #   medal Brier   -3.16%  p = 4.5e-06
  #   medal logloss -2.34%  p = 0.000138
  #   gold logloss  -1.66%  p = 0.041
  #   marks MAE     -1.18%  p = 1.6e-05
  #   favourite picked correctly 48.4% -> 49.6%
  # Against last-5 rather than against ctrl, the same arm reads marks MAE
  # -7.26% (p = 2.9e-75) and medal logloss -6.90% (p = 1.8e-20).
  #
  # THE MARKS NUMBERS ABOVE ARE POST-CORRECTION, and the correction matters:
  # the arm as first run applied a championship offset to 92% of races that
  # were not championships, which made marks look WORSE. Fixed in
  # backtest_athletics.R (gated on .is_championship); placings were bit-
  # identical either way (0.0000000000), so the medal verdict is unaffected by
  # it. The corrected marks figures come from applying the fix analytically to
  # the completed arms rather than re-running seven hours -- verified to
  # reproduce a real re-run to 0.000000% across 8,142 rows.
  #
  # SETTING THIS DISABLES `hl_family` ABOVE. The table carries a half-life per
  # event, and leaving the family override on would stack two corrections that
  # were each fitted with the other absent -- the same shape as the debias and
  # the strip double-counting on 2026-09-07. Enforced below in
  # .deployed_ability_raw(), and by backtest_athletics.R; any other consumer
  # must too.
  #
  # AND IT WAS NOT SAFE TO PROMOTE UNTIL 2026-09-09. Emptying hl_family routes
  # .deployed_ability_raw() to its no-map branch, which was silently omitting
  # `adjust_race` and so would have turned the race-shock strip off for every
  # family while the stamp still read `strip4fam`. Fixed in the same session;
  # see that branch's own comment.
  event_params = "event_params.rds",

  # CROSS-EVENT NEIGHBOUR COMBINE. PROMOTED 2026-09-16, Pete's call despite a
  # null result -- read this before trusting or extending it.
  #
  # combine_neighbour_ability() (citius/R/neighbour_combine.R) lets an
  # athlete's OTHER middle/long-distance events inform their rating in this
  # one: Ingebrigtsen was rated 2nd-worst of 844 Budapest finalists because
  # his own 5000m history was three tactical championship finals, while three
  # fast Diamond League 1500ms the same month were invisible to that card.
  #
  # MEASURED ON THE PROPERLY-POWERED TEST, 2026-09-16: 1,766 R1 races (races
  # whose OWN tier code is elite, not their meet's -- see
  # docs/reference/modelling-traps.md, "R1 vs M1"), 201 M1 meets,
  # 376,674 pairwise comparisons for concordance.
  #   gold Brier    +0.04%  p=0.54  (wrong direction)
  #   medal Brier   +0.00%  p=0.96  (exactly flat)
  #   marks, target -0.84%  p=0.13
  #   concordance   +0.08pp p=0.10  (closest to significant all session)
  # NOTHING CLEARS SIGNIFICANCE. The marks gain also SHRANK every time the
  # sample got bigger (meet-tier n=166: -2.2% -> race-tier n=269: -1.6% ->
  # this run n=1,808: -0.84%) -- the signature of a real-zero effect
  # regressing as noise washes out, not a real effect becoming clearer with
  # more power.
  #
  # SHIPPED ANYWAY. It targets a real, named defect and passes do-no-harm: no
  # metric moved significantly in either direction, on any of the three cuts
  # tried (meet-tier T1, small race-tier, this properly-powered race-tier
  # run). It is NOT validated to help; it is validated not to measurably
  # hurt. The population-average correlation this uses treats every athlete
  # as an equally-plausible cross-event double, which is very plausibly why
  # it is a wash rather than a win -- revisit by restricting the neighbour
  # term to athletes who have genuinely raced both events recently, per
  # docs/reference/modelling-traps.md, before trusting this further.
  neighbour_combine = list(
    enabled = TRUE,
    events = c("AT-800Metres-M", "AT-1500Metres-M", "AT-3000Metres-M",
               "AT-5000Metres-M", "AT-10000Metres-M"),
    link_days = 1825L,
    link_athletes = 25000L
  ),

  # CROSS-EVENT EMPIRICAL-BAYES TRANSFER PRIOR (citius#50, promoted 2026-12-14).
  # Replaces each athlete's unconditional event-mean shrinkage target prior_mu
  # with a precision-weighted EB prior from rated neighbouring events across 64
  # directed pairs (100m<->200m, 400m<->800m, 1500m<->5000m, 5k<->10k<->HM<->Mar,
  # Indoor<->Outdoor, plus extended track/road neighbours). OOS-validated
  # (-30.1% debutant RMSE) at gamma = 0.75, source_damp = 0.50.
  # Code: citius::fit_cross_event_transfer(), citius::apply_cross_event_prior().
  cross_event_prior = list(
    enabled = TRUE,
    file = "cross_event_transfer_20261214.rds",
    gamma = 0.75,
    source_damp = 0.50,
    include_debutants = FALSE
  ),

  # THIN-RECORD ADJUSTMENT, "version C". FAILED the championship backtest
  # 2026-11-09 (2025+ R1 races: concordance -1.33, CI -2.58 to -0.14; DECISIONS
  # 2026-11-09) and stays OFF; kept only as the measured negative result. Its
  # successor is version E (CITIUS_THIN_BLEND in backtest_athletics.R), not this.
  # An athlete with a thin recent record is shrunk towards the mean of EVERYONE
  # in the event, so an inactive star reads as a club runner (Kipyegon 4:08.1
  # against 13 races at 3:48-4:04). C keeps the shrinkage weight but pulls
  # towards the athlete's own record (half-lives x hl_mult), then adds a measured
  # offset by days since the last result. Measured on the 6 events below only
  # (diagnostics/backtest_thin_record_prior.R, verdict on 2025 cuts): marks
  # error 2.250% -> 2.081%, concordance 67.296% -> 68.302%. The offsets file is
  # fitted on 2024 cuts by fit_gap_offsets.R. Code: citius/R/thin_record.R.
  # THIN-RECORD BLEND, "version E". PASSED the championship backtest 2026-11-10
  # (719 M1 meets on R1 races; 2025+ marks error 1.480% -> 1.413%, CI -0.143 to
  # -0.003; concordance flat; all-years concordance +0.58, CI +0.13 to +1.00;
  # DECISIONS 2026-11-10). rating = a*recent + (1-a)*own record, no event-mean
  # pull; recent = refit with half-lives x hr_mult, own record = refit at long_days.
  # LIVE 2026-11-10 alongside the ratings-page availability rule
  # (docs/plans/ratings-availability-2026-11-10.md); on its own it would rank
  # athletes unraced for 12 months at the top. Code: citius::apply_record_blend().
  thin_blend = list(
    enabled = TRUE,   # LIVE 2026-11-10 (Pete's go; ITG #1181 on prod; checks: medal sums exact, finals = page top N)
    events = c("AT-800Metres-M", "AT-800Metres-W", "AT-1500Metres-M",
               "AT-1500Metres-W", "AT-5000Metres-M", "AT-5000Metres-W"),
    hr_mult = 2,
    kappa_mult = 0.5,
    long_days = 365,
    # Round weighting inside the two refits (tune_round_weights.R winner, Pete
    # 2026-11-10): heats/quarters/semis x round_weight, a round the athlete WON x
    # won_round_weight on top; finals x1. 1 / 1 = OFF (no weight column passed).
    # LIVE 0.5 / 0 from 2026-11-13 (Pete's go): the clean-split re-pick
    # (tune_round_weights_cleansplit.R, 2024 targets capped at 2025-01-01) chose it,
    # and its championship arm vs a same-data control (_run_thin_blend_on_postfix.ps1)
    # gave R1 2025+ concordance +0.58 pp [+0.07, +1.06] over 152 races, marks n.s.
    round_weight = 0.5,
    won_round_weight = 0
  ),

  # RATINGS-PAGE RANK (Pete 2026-11-10): the page ranks the thin_blend events by
  #   page_score = ability - k * sqrt(sd_fit^2 + sd_avail^2)
  # sd_fit: fitted uncertainty of the version E estimate (from blend_wR and days
  #   since the athlete's last race in the event; model in sd_model, fitted on 2024
  #   R1 racers by diagnostics/confident_rating.R, 2025 check: predicted 2.64% vs
  #   observed 2.71% RMS error);
  # sd_avail: sigma_between * (1 - 0.5^(days since last race in ANY event / avail_half_life))
  #   -- availability as shrinkage, continuous, no cut-off (Pete: no cliffs).
  # k and avail_half_life are CHOICES (absent athletes cannot be scored; see
  # docs/reference/backtests.md rules 2-3); everything else is fitted. Forecasts
  # and medal odds keep `ability`; this only orders the page.
  page_rank = list(
    events = c("AT-800Metres-M", "AT-800Metres-W", "AT-1500Metres-M",
               "AT-1500Metres-W", "AT-5000Metres-M", "AT-5000Metres-W"),
    k = 1.5,
    avail_half_life = 365,
    sd_model = "confident_rating_sd_model.csv"
  ),

  thin_record = list(
    enabled = FALSE,
    events = c("AT-800Metres-M", "AT-800Metres-W", "AT-1500Metres-M",
               "AT-1500Metres-W", "AT-5000Metres-M", "AT-5000Metres-W"),
    hl_mult = 5,
    min_shrinkage = 0,
    gap_offsets = "gap_offsets_middle_distance.csv"
  )
)
Sys.setenv(CITIUS_MARKS_BLEND = as.character(DEPLOYED$marks_blend))

# --- accessors ---------------------------------------------------------------

deployed_calibration <- function(dir) readRDS(file.path(dir, DEPLOYED$calibration))

#' The per-event parameter table DEPLOYED names, or NULL when none is set.
#'
#' Aborts rather than falling back if the file is named but missing: a silent
#' NULL here would run the global parameters while every stamped artefact
#' claimed `evparams5`, which is precisely the promoted-config-not-reaching-the-
#' consumer failure this file exists to prevent.
deployed_event_params <- function(dir = here::here("citiusdata", "data")) {
  nm <- DEPLOYED$event_params
  if (is.null(nm) || !nzchar(nm)) return(NULL)
  f <- file.path(dir, nm)
  if (!file.exists(f)) cli::cli_abort(c(
    "x" = "DEPLOYED$event_params names {.file {nm}} but it is not at {.path {f}}.",
    "i" = "Build it with {.code scripts/fit_event_params.R}, or set
           {.code event_params = NULL} if the global parameters are intended."))
  ep <- data.table::as.data.table(readRDS(f))
  # `family` is required because .col() below subsets it unconditionally. Left
  # out of this list, a table without it failed deep inside estimate_ability()
  # with "column not found: [family]" mid-prediction, rather than here with the
  # message that names the fix.
  need <- c("event_id", "family", "half_life", "races_half_life",
            "trim_tactical", "context_scale")
  miss <- setdiff(need, names(ep))
  if (length(miss)) cli::cli_abort(
    "{.file {nm}} is missing column{?s}: {.field {miss}}.")

  # COVERAGE, NOT PRESENCE. citius:::.event_param() resolves an absent event by
  # matching its FAMILY against the table -- and match() takes the first row with
  # that family, which in a one-row-per-event table is an arbitrary sibling's
  # already-twice-shrunk value, not a family average. That is a silent, plausible
  # wrong answer. It cannot happen while the table covers the registry, so check
  # that here rather than relying on the fit and the registry never drifting.
  reg <- citius::citius_events()$event_id
  gap <- setdiff(reg, ep$event_id)
  if (length(gap)) cli::cli_abort(c(
    "x" = "{.file {nm}} covers {nrow(ep)} events but the registry has {length(reg)};
           {length(gap)} missing: {.field {utils::head(gap, 8)}}.",
    "i" = "An event absent from the table silently inherits an arbitrary sibling's
           fitted value. Rebuild with {.code scripts/fit_event_params.R}."))

  # A row that was never fitted is a legitimate state -- it now inherits its
  # family rather than the flat global -- but it is worth naming, because 4 of
  # these are live athletics events and reading it off a value fingerprint is how
  # the 730 -> 180 race-walk regression was found rather than prevented.
  if ("fitted" %in% names(ep) && any(!ep$fitted)) cli::cli_inform(
    "{.file {nm}}: {sum(!ep$fitted)} of {nrow(ep)} events carry family-inherited
     parameters rather than their own fit.")
  ep
}

deployed_aging <- function(dir) {
  f <- file.path(dir, DEPLOYED$aging)
  if (!file.exists(f)) {
    cli::cli_abort("Deployed aging curve {.file {DEPLOYED$aging}} is missing.")
  }
  readRDS(f)
}

#' The cross-event EB transfer table DEPLOYED names, or NULL when disabled.
#'
#' Aborts loudly if enabled and the file is absent so a missing transfer table
#' never silently turns off the cross-event prior.
deployed_cross_event_transfer <- function(dir = here::here("citiusdata", "data"),
                                          cfg = DEPLOYED$cross_event_prior) {
  if (!isTRUE(cfg$enabled)) return(NULL)
  nm <- cfg$file
  if (is.null(nm) || !nzchar(nm)) {
    cli::cli_abort("DEPLOYED$cross_event_prior is enabled but names no transfer file.")
  }
  f <- file.path(dir, nm)
  if (!file.exists(f)) {
    cli::cli_abort(c(
      "x" = "DEPLOYED$cross_event_prior names {.file {nm}} but it is not at {.path {f}}.",
      "i" = "Build it with {.code Rscript citiusdata/scripts/fit_altitude_physics_and_transfer.R}."
    ))
  }
  tf <- data.table::as.data.table(readRDS(f))
  need <- c("src_event_id", "event_id", "alpha", "beta", "tau2")
  miss <- setdiff(need, names(tf))
  if (length(miss)) {
    cli::cli_abort("{.file {nm}} is missing required column{?s}: {.field {miss}}.")
  }
  tf
}

#' Apply citius#50 Empirical-Bayes cross-event transfer prior to an ability table.
deployed_cross_event_prior <- function(ab,
                                       transfer = deployed_cross_event_transfer(),
                                       cfg = DEPLOYED$cross_event_prior,
                                       include_debutants = isTRUE(cfg$include_debutants)) {
  if (!isTRUE(cfg$enabled) || is.null(transfer) || !nrow(ab)) return(ab)
  before <- data.table::copy(ab$ability)
  out <- apply_cross_event_prior(
    ab,
    transfer = transfer,
    gamma = if (!is.null(cfg$gamma)) cfg$gamma else 0.75,
    source_damp = if (!is.null(cfg$source_damp)) cfg$source_damp else 0.50,
    include_debutants = isTRUE(include_debutants)
  )
  n_hit <- sum(out$transfer_n_sources > 0L, na.rm = TRUE)
  n_moved <- if (length(before) == nrow(out)) {
    sum(is.finite(before) & is.finite(out$ability) & abs(out$ability - before) > 1e-12)
  } else {
    n_hit
  }
  cli::cli_alert_info(
    "cross_event_prior ({cfg$file}, gamma={cfg$gamma}, damp={cfg$source_damp}): informed {n_hit} and shifted {n_moved} of {nrow(out)} ability rows."
  )
  out
}

#' Read deployed history for a set of events and a date window.
#'
#' The store is a derived read layer over `history_rds`; rebuilding it is cheap
#' and it is the only route fast enough to use during a live meet.
#'
#' TODO(pete): decide the missing-store behaviour -- see the note below.
#'
#' DELIBERATELY DOES NOT widen `events` for `DEPLOYED$neighbour_combine`.
#' Reviewed 2026-09-16 (silent-failure-hunter): an earlier version of this
#' function unconditionally unioned in the 5 neighbour events for every one
#' of this function's ~30 callers, on the claim that it "mirrors
#' backtest_athletics.R's per-meet widening" -- checked directly and that
#' claim was WRONG. The backtest's per-meet read (`meet_events <-
#' unique(block$event_id)`, backtest_athletics.R:1258) is NEVER unioned with
#' `NEIGHBOUR_COMBINE_EVENTS`; only the once-a-year population-reference
#' builder that FITS the links does that widening (`.neighbour_links_for()`,
#' via the separate `NEIGHBOUR_EVENTS` global). So the validated arm only
#' ever gave an athlete's own OTHER-event history to `combine_neighbour_ability()`
#' when that athlete's CURRENT meet happened to also contest a neighbour
#' event on its own card -- which is common for a multi-day championships
#' (Ingebrigtsen's Budapest 1500m and 5000m were both on that programme) but
#' NOT for a standalone Diamond League leg. Widening here would have shipped
#' a materially richer information flow than the one the do-no-harm result
#' was measured on. `deployed_neighbour_links()` still gets the full 5-event
#' population it needs for FITTING the links, because it requests
#' `cfg$events` explicitly -- it never relied on this widening.
deployed_history <- function(dir, events, from, to) {
  store <- file.path(dir, DEPLOYED$history_store)
  if (dir.exists(store)) {
    return(read_results_store(store, events = events, from = from, to = to))
  }
  .deployed_history_fallback(dir, events, from, to)
}

# What happens when the deployed store is absent (Pete's call, 2026-07-31).
#
# The original framing was abort-versus-degrade, and it was a false choice. The
# store is a BUILD ARTEFACT derived from `history_rds`, not an input: during a
# Games it is built once from pre-Games data and never changes, so a missing
# store is a setup error rather than a runtime condition. The answer is to
# rebuild it and carry on.
#
# What is NOT acceptable is the silent degrade. Dropping to the 308k harvest
# store is how the shipping path came to run a materially worse model for a week
# while producing entirely plausible numbers. Better data slowly beats worse data
# quickly, and no data at all beats worse data presented as good.
#
# Order of preference:
#   1. rebuild the store from the deployed history and read it (minutes, once)
#   2. read the deployed .rds directly -- correct data, ~46s per query
#   3. abort, naming the command that fixes it
.deployed_history_fallback <- function(dir, events, from, to) {
  src <- file.path(dir, DEPLOYED$history_rds)
  if (!file.exists(src)) {
    cli::cli_abort(c(
      "Neither {.file {DEPLOYED$history_store}} nor {.file {DEPLOYED$history_rds}} exists.",
      i = "Deployed history is missing entirely; there is nothing correct to predict from.",
      i = "Fetch the release assets, then run {.code Rscript scripts/build_stores.R}."
    ))
  }
  cli::cli_alert_warning(
    "Deployed store {.file {DEPLOYED$history_store}} is missing; rebuilding it from {.file {DEPLOYED$history_rds}}."
  )
  ok <- tryCatch({
    d <- flag_implausible(data.table::setDT(readRDS(src)))
    # This fallback MUST carry meet_tier, because DEPLOYED$calibration is now
    # fitted on meet_tier (promoted 2026-09-04). It was reverted to feed-tier
    # on 2026-08-30 when the calibration was feed-tier-fitted, and is restored
    # here for exactly the same reason it was removed: the label the history
    # carries has to match the label the offsets were fitted on. A rescue
    # rebuild that silently dropped meet_tier would apply WAC-fitted offsets
    # to feed-tier labels on every prediction it served, with nothing failing.
    # Mirrors build_stores.R's join_tier = TRUE.
    ctl_f <- file.path(dir, "competition_catalogue.parquet")
    if (file.exists(ctl_f)) {
      ctl <- data.table::as.data.table(
        arrow::read_parquet(ctl_f, col_select = c("competition_id", "meet_tier")))
      ctl[, competition_id := as.character(competition_id)]
      d[, .cid := as.character(competition_id)]
      d <- merge(d, ctl, by.x = ".cid", by.y = "competition_id",
                 all.x = TRUE, sort = FALSE)
      d[, .cid := NULL]
      # Coverage, asserted rather than assumed. The catalogue round-trips
      # competition_id through parquet as character while the harvest holds an
      # integer, so a type mismatch here matches nothing and leaves meet_tier
      # 100% NA -- which looks exactly like "the join did nothing" and falls
      # back to the feed tier silently. Same trap as everywhere else in this
      # repo; the difference is that this one says so out loud.
      cov <- 100 * mean(!is.na(d$meet_tier))
      # 50% was a floor for a TOTAL join failure (a type mismatch leaves it
      # ~0%), not a partial one. Measured 2026-09-09 on championship_results:
      # every row carries a competition_id and every one resolves to a
      # meet_tier -- the healthy baseline is 100%, not some lower ceiling from
      # structurally unjoinable rows. So a join that's actually degraded to,
      # say, 70% would pass this guard silently with only an info line, while
      # serving WAC-fitted offsets to the 30% that didn't match. Caught in
      # review, 2026-09-09.
      if (cov < 95) cli::cli_abort(c(
        "Rescue rebuild: meet_tier attached to only {round(cov, 1)}% of rows.",
        i = "DEPLOYED$calibration is meet_tier-fitted, so this store would
             serve predictions on mismatched labels. Check the
             competition_id type on both sides of the join.",
        i = "Measured baseline is 100% coverage when the join is healthy."))
      cli::cli_alert_info("meet_tier attached to {round(cov, 1)}% of rescue-rebuild rows.")
    } else {
      cli::cli_abort(c(
        "Rescue rebuild needs {.file competition_catalogue.parquet} and it is missing.",
        i = "DEPLOYED$calibration is fitted on the catalogue's meet_tier; without
             it this store can only carry the feed's race_code, which is the wrong
             label set for those offsets."))
    }
    # alt_m is here for the same reason meet_tier is: estimate_ability() applies
    # a per-family altitude term when the calibration carries one, and a column
    # the rescue rebuild drops is a term that silently stops firing on exactly
    # the path taken when something has already gone wrong.
    keep <- c("athlete_id", "event_id", "date", "perf", "mark", "age", "round",
              "race_code", "meet_tier", "competition_id", "comp_start", "place",
              "race_key", "sex", "discipline", "wind", "indoor", "comp_name",
              "alt_m")
    d <- d[, intersect(keep, names(d)), with = FALSE]
    data.table::setorderv(d, intersect(c("event_id", "date"), names(d)))
    write_results_store(d, file.path(dir, DEPLOYED$history_store))
    TRUE
  }, error = function(e) {
    cli::cli_alert_warning("Rebuild failed ({conditionMessage(e)}); reading the .rds directly.")
    FALSE
  })
  if (ok) {
    cli::cli_alert_success("Store rebuilt. Predictions are on the deployed history.")
    return(read_results_store(file.path(dir, DEPLOYED$history_store),
                              events = events, from = from, to = to))
  }
  # Correct data, slow path. flag_implausible() is global, so it runs on the
  # whole table before slicing -- applying it to a slice computes different
  # thresholds and silently flags different marks.
  d <- flag_implausible(data.table::setDT(readRDS(src)))
  d[d$event_id %in% events & d$date >= from & d$date <= to]
}

#' Estimate ability the validated way: per-family half-life.
#'
#' `estimate_ability()` takes a single half-life, so the history is split by
#' family and stacked. Each event belongs to exactly one family, so no
#' athlete-event is estimated twice.
#' The race context every shipping simulate_event() call passes, or NULL while
#' DEPLOYED$race_context$enabled is FALSE (then simulate_event() behaves exactly
#' as before). `round_class` is "final" for a medal forecast; the live Glasgow
#' script passes the round it is simulating.
deployed_race_context <- function(round_class = "final",
                                  meet_tier = DEPLOYED$race_context$meet_tier) {
  if (!isTRUE(DEPLOYED$race_context$enabled)) return(NULL)
  list(meet_tier = meet_tier, round_class = round_class)
}

deployed_ability <- function(past, as_of, calibration,
                             debias = deployed_debias_offsets(),
                             event_params = deployed_event_params()) {
  ab <- .deployed_ability_raw(past, as_of, calibration, event_params)
  if (isTRUE(DEPLOYED$neighbour_combine$enabled)) {
    links <- deployed_neighbour_links(as_of, calibration)
    if (!is.null(links) && nrow(links)) {
      before <- data.table::copy(ab$ability_raw)
      ab <- combine_neighbour_ability(ab, links)
      # LOGGED, not silent. Reviewed 2026-09-16: a genuinely broken instance
      # (empty history, every pair failing fit_neighbour_links()'s min_n) is
      # otherwise statistically indistinguishable from a healthy run, because
      # this mechanism's own validated effect is near-zero either way -- so
      # "nothing visibly happened" is the expected good outcome AND the
      # silent-failure symptom. Same shape as deployed_debias()'s own
      # "shifted N of M rows" line just below.
      n_hit <- sum(!is.na(before) & !is.na(ab$ability_raw) &
                     abs(before - ab$ability_raw) > 1e-12)
      cli::cli_alert_info(
        "neighbour_combine ({nrow(links)} link{?s}): adjusted {n_hit} of {nrow(ab)} ability rows.")
    } else {
      cli::cli_alert_info("neighbour_combine: 0 usable links this call; no rows adjusted.")
    }
  }
  ab <- deployed_cross_event_prior(ab)
  ab <- deployed_thin_record(ab, past, as_of, calibration, event_params)
  ab <- deployed_thin_blend(ab, past, as_of, calibration, event_params)
  deployed_debias(ab, debias)
}

# Version E of the thin-record change (DEPLOYED$thin_blend): the one that passed
# the championship backtest. A no-op unless enabled (in DEPLOYED or via `cfg`).
# Same placement as version C: after neighbour_combine, before debias. Only the
# configured events are touched; rows keep their order; blended rows get
# shrinkage 0 (see citius::apply_record_blend()).
deployed_thin_blend <- function(ab, past, as_of, calibration,
                                event_params = deployed_event_params(),
                                cfg = DEPLOYED$thin_blend) {
  if (!isTRUE(cfg$enabled)) return(ab)
  if (isTRUE(DEPLOYED$thin_record$enabled))
    cli::cli_abort("DEPLOYED$thin_blend and DEPLOYED$thin_record are both enabled; they are alternatives.")
  ab <- data.table::as.data.table(ab)
  in_scope <- ab$event_id %in% cfg$events
  if (!any(in_scope)) {
    cli::cli_alert_info("thin_blend: no rows in its {length(cfg$events)} events; nothing changed.")
    return(ab)
  }
  if (is.null(event_params)) cli::cli_abort("thin_blend needs event_params: hr_mult multiplies the per-event half-lives.")
  ep <- data.table::as.data.table(event_params)
  past_s <- data.table::as.data.table(past)[event_id %in% cfg$events]
  rw <- if (is.null(cfg$round_weight)) 1 else cfg$round_weight
  ww <- if (is.null(cfg$won_round_weight)) 1 else cfg$won_round_weight
  wcol <- NULL
  if (!(rw == 1 && ww == 1)) {
    stopifnot(rw >= 0, rw <= 1, ww >= 0, ww <= 1)
    rc <- .round_class(if ("round" %in% names(past_s)) past_s$round else NA_character_)
    is_round <- rc %in% c("heat", "quarter", "semi")
    won <- is_round & "place" %in% names(past_s) & !is.na(past_s$place) & past_s$place == 1
    past_s[, .tb_w := 1][is_round, .tb_w := rw][won, .tb_w := .tb_w * ww]
    wcol <- ".tb_w"
  }
  rec <- .deployed_ability_raw(past_s, as_of, calibration, data.table::copy(ep)[, half_life := half_life * cfg$hr_mult],
                               weight_col = wcol)
  lng <- .deployed_ability_raw(past_s, as_of, calibration,
                               data.table::copy(ep)[event_id %in% cfg$events, half_life := cfg$long_days],
                               weight_col = wcol)
  # Preserve cross-event EB prior_mu on thin-blend events so low-sample athletes
  # in 800m/1500m/5000m shrink toward their cross-event prior rather than the
  # unconditional event mean, while deep-record athletes keep version-E blend.
  if ("transfer_n_sources" %in% names(ab) && "prior_mu" %in% names(ab) && "prior_mu" %in% names(lng)) {
    eb_mu <- ab[in_scope & transfer_n_sources > 0L & is.finite(prior_mu),
                .(athlete_id = as.character(athlete_id), event_id, .eb_mu = prior_mu)]
    if (nrow(eb_mu)) {
      lng_key_type <- class(lng$athlete_id)
      lng[, athlete_id := as.character(athlete_id)]
      lng[eb_mu, prior_mu := i..eb_mu, on = c("athlete_id", "event_id")]
      if (identical(lng_key_type, "integer")) lng[, athlete_id := as.integer(athlete_id)]
    }
  }
  part <- apply_record_blend(ab[in_scope], rec, lng, kappa_mult = cfg$kappa_mult)
  out <- data.table::copy(ab)
  stopifnot(nrow(part) == sum(in_scope))
  out[in_scope, `:=`(ability = part$ability, shrinkage = part$shrinkage,
                     blend_wR = part$blend_wR, blend_applied = part$blend_applied)]
  out[]
}

# Version C of the thin-record change (DEPLOYED$thin_record). A no-op unless
# enabled, either in DEPLOYED or by the caller passing `cfg` (the backtest arm).
# Runs AFTER neighbour_combine and BEFORE debias, which is where the measured
# prototype applied it (both were no-ops on the measured events: 0 rows moved).
# Only the configured events are touched; every other row passes through.
deployed_thin_record <- function(ab, past, as_of, calibration,
                                 event_params = deployed_event_params(),
                                 cfg = DEPLOYED$thin_record,
                                 dir = here::here("citiusdata", "data")) {
  if (!isTRUE(cfg$enabled)) return(ab)
  ab <- data.table::as.data.table(ab)
  in_scope <- ab$event_id %in% cfg$events
  if (!any(in_scope)) {
    cli::cli_alert_info("thin_record: no rows in its {length(cfg$events)} events; nothing changed.")
    return(ab)
  }
  if (is.null(event_params)) cli::cli_abort("thin_record needs event_params: hl_mult multiplies the per-event half-lives.")
  ep_long <- data.table::copy(data.table::as.data.table(event_params))[, half_life := half_life * cfg$hl_mult]
  past_s <- data.table::as.data.table(past)[event_id %in% cfg$events]
  long <- .deployed_ability_raw(past_s, as_of, calibration, ep_long)
  off <- data.table::fread(file.path(dir, cfg$gap_offsets))
  part <- apply_own_record_prior(ab[in_scope], long, min_shrinkage = cfg$min_shrinkage)
  part <- apply_gap_offsets(part, as_of, off[, .(gap, offset)])
  keep <- names(ab)
  out <- data.table::rbindlist(list(ab[!in_scope], part[, ..keep]), use.names = TRUE)
  stopifnot(nrow(out) == nrow(ab))
  out[]
}

# One set of links per calendar year of `as_of` PER (calibration, config),
# not per call -- an offset, a correlation and a quantile are population
# quantities that move slowly, but they are fitted FROM a specific
# calibration and event set and must not leak across a different one.
#
# KEYED ON MORE THAN THE YEAR, fixed 2026-09-16 (silent-failure-hunter): the
# first version keyed only on `format(as_of, "%Y")`, so two calls in the same
# R session for the same year but DIFFERENT calibrations -- e.g. a
# diagnostic comparing a candidate calibration against the deployed one --
# would have silently served the FIRST call's links, fitted under the wrong
# calibration, to the second. No caller in this repo triggers it today (every
# existing call site sources one calibration per process), but the function's
# own signature takes `calibration` as a real argument, so the cache must
# honour it rather than assume it never varies.
.NEIGHBOUR_LINK_CACHE <- new.env(parent = emptyenv())

#' Fit (and cache) the cross-event links `DEPLOYED$neighbour_combine` names
#'
#' Same sampling as the backtest arm that measured this: a uniform sample of
#' up to `link_athletes` athletes and `estimate_ability(..., only = ids)`,
#' which is citius/CLAUDE.md's fast path -- population priors are computed
#' over everyone regardless, `only=` skips the expensive per-athlete body for
#' the rest. `NULL` if the mechanism is off, so callers can `if (!is.null())`
#' without checking the flag twice.
#'
#' Reads `cfg$events` directly via `deployed_history()`, not through a
#' widened caller request -- this is the ONE place the neighbour events'
#' history genuinely needs a full-population read, matching how
#' backtest_athletics.R's `.neighbour_links_for()` reads `NEIGHBOUR_EVENTS`
#' straight from the store rather than via any per-meet widening.
deployed_neighbour_links <- function(as_of, calibration,
                                     dir = here::here("citiusdata", "data")) {
  cfg <- DEPLOYED$neighbour_combine
  if (!isTRUE(cfg$enabled)) return(NULL)
  key <- digest::digest(list(year = format(as.Date(as_of), "%Y"),
                             calibration = calibration, cfg = cfg))
  cached <- mget(key, envir = .NEIGHBOUR_LINK_CACHE, ifnotfound = list(NULL))[[1]]
  if (!is.null(cached)) return(cached)
  nb_hist <- deployed_history(dir, events = cfg$events,
                              from = as.Date(as_of) - cfg$link_days,
                              to = as.Date(as_of) - 1L)
  nb_hist <- nb_hist[!is.na(perf)]
  # sort(): the store read returns rows in partition order, which is not stable
  # between runs, so the seeded sample below drew a different 25,000 each time
  # (24,809 vs 24,805 rows adjusted on two back-to-back Zurich runs, 2026-09-20).
  ids <- sort(unique(as.character(nb_hist$athlete_id)))
  if (length(ids) > cfg$link_athletes) {
    set.seed(20260914L)   # same sample as the backtest arm that measured this
    ids <- sample(ids, cfg$link_athletes)
  }
  pop <- estimate_ability(nb_hist, as_of = as.Date(as_of) - 1L,
                          calibration = calibration, only = ids)
  links <- fit_neighbour_links(pop, target_events = cfg$events,
                               neighbour_events = cfg$events)
  cli::cli_alert_info(
    "neighbour_combine links {format(as.Date(as_of), '%Y')}: {nrow(links)} pair{?s} fitted across {length(ids)} athlete{?s}.")
  assign(key, links, envir = .NEIGHBOUR_LINK_CACHE)
  links
}

#' Persist the ability table a card run has already computed.
#'
#' Every prediction script calls deployed_ability() without `only=`, so it rates
#' EVERY athlete in every carded event, then keeps five columns for the entrants
#' of their own event and discards the rest when the function returns. The
#' Budapest 2026 run rated tens of thousands of athlete-events and persisted 326
#' rows. Ingebrigtsen's 1500m rating was computed on 2026-09-09 and dropped on
#' the floor, and answering "how would the 1500m have ranked that 5000m field"
#' then cost a four-minute re-estimate per question (2026-09-14).
#'
#' The table is the input the card was built from, so it carries the same
#' provenance stamp: a snapshot whose config or cutoff cannot be read back is
#' indistinguishable from one built under a different model.
#'
#' Since 2026-09-20 the snapshot is also READ BACK: `deployed_ability_or_snapshot()`
#' returns it instead of re-estimating when the stamp, as_of, cutoff and the
#' history the card was built from all match. Predict was 80-90% of every card
#' run and a repeat run under an unchanged model recomputed it every time.
#'
#' The file therefore holds the RAW table (before the two publication guards)
#' with a `kept` column marking rows that survived drop_impossible_sigma() and
#' temper_unevidenced(); the guards are deterministic and take under a second,
#' so a reader re-runs them. "What the card used" is `kept == TRUE` (the
#' tempered rows differ only in ability_se; re-run temper_unevidenced() for
#' those exact values).
#'
#' @param ability_raw Ability table straight from deployed_ability().
#' @param ability_kept The same table after both guards (its keys mark `kept`).
#' @param dir,meet Output directory and meet_id.
#' @param cutoff The stamped cutoff (the data boundary, not the requested date).
#' @param as_of The as_of the ability was estimated at.
#' @param history_key Fingerprint of the history rows, from
#'   `deployed_history_key()`.
#' @param stamp Configuration stamp; defaults to the deployed one.
#' @return The path written, invisibly.
deployed_ability_snapshot <- function(ability_raw, ability_kept, dir, meet, cutoff,
                                      as_of, history_key, stamp = DEPLOYED$stamp) {
  ab <- data.table::copy(data.table::as.data.table(ability_raw))
  if (!nrow(ab)) {
    cli::cli_alert_warning("Ability snapshot skipped: table is empty.")
    return(invisible(NULL))
  }
  kept <- unique(data.table::as.data.table(ability_kept)[, .(event_id, athlete_id = as.character(athlete_id))])
  ab[, kept := data.table::`%chin%`(paste(event_id, as.character(athlete_id)),
                                    paste(kept$event_id, kept$athlete_id))]
  ab[, `:=`(meet = meet, cutoff = as.Date(cutoff), as_of = as.Date(as_of),
            history_key = history_key, config = stamp, generated_at = Sys.time())]
  f <- .ability_snapshot_path(dir, meet, cutoff)
  arrow::write_parquet(ab, f)
  cli::cli_alert_success(
    "Ability snapshot: {format(nrow(ab), big.mark = ',')} athlete-event{?s} across {data.table::uniqueN(ab$event_id)} event{?s} ({sum(!ab$kept)} not kept by the guards) -> {.path {basename(f)}}")
  invisible(f)
}

.ability_snapshot_path <- function(dir, meet, cutoff) {
  file.path(dir, paste0(meet, "_ability_", format(as.Date(cutoff), "%Y%m%d"), ".parquet"))
}

#' Fingerprint of everything the ability estimate reads besides the stamp.
#'
#' The history rows (only the columns the estimate reads, so a store rebuild
#' that changes nothing the model sees still hits; ~0.5s on a few hundred
#' thousand rows) PLUS the md5 of the deployed input files -- calibration,
#' event_params, debias -- and the neighbour_combine config. The stamp is a
#' hand-typed string, so `event_params.rds` overwritten in place without a
#' stamp bump would otherwise serve a stale snapshot (review, 2026-09-20).
deployed_history_key <- function(past, dir = here::here("citiusdata", "data")) {
  p <- data.table::as.data.table(past)
  cols <- intersect(c("athlete_id", "event_id", "date", "perf", "wind", "race_key",
                      "competition_id", "round", "place", "alt_m"), names(p))
  files <- c(DEPLOYED$calibration, DEPLOYED$event_params, DEPLOYED$family_debias$file)
  files <- file.path(dir, files[!vapply(files, is.null, logical(1))])
  md5 <- unname(tools::md5sum(files[file.exists(files)]))
  key <- list(n = nrow(p), cols = cols,
              body = p[, cols, with = FALSE][order(athlete_id, event_id, date, perf)],
              inputs = md5, neighbour = DEPLOYED$neighbour_combine,
              adjust_race = DEPLOYED$adjust_race)
  # Thin-record switch: in the key ONLY when on, so every snapshot written with
  # it off stays valid, while turning it on (or refitting the offsets file,
  # hashed because fit_gap_offsets.R rewrites it in place) forces a re-estimate
  # instead of serving the old numbers. Review finding, 2026-11-09.
  tb <- DEPLOYED$thin_blend
  if (isTRUE(tb$enabled)) key$thin_blend <- tb
  tr <- DEPLOYED$thin_record
  if (isTRUE(tr$enabled))
    key$thin_record <- list(tr, unname(tools::md5sum(file.path(dir, tr$gap_offsets))))
  cep <- DEPLOYED$cross_event_prior
  if (isTRUE(cep$enabled))
    key$cross_event_prior <- list(cep, unname(tools::md5sum(file.path(dir, cep$file))))
  digest::digest(key)
}

#' deployed_ability(), or the snapshot of the last identical call.
#'
#' Returns the RAW ability table (guards not yet applied) either from
#' `deployed_ability()` or, when a snapshot for this meet/cutoff exists whose
#' stamp, as_of and history fingerprint all match, from that file. Set
#' `CITIUS_CARD_NOCACHE=1` to force the estimate. The result carries
#' `attr(, "snapshot_hit")` and `attr(, "history_key")`; a caller that got a
#' miss writes the snapshot with `deployed_ability_snapshot()` after the guards.
deployed_ability_or_snapshot <- function(past, as_of, calibration, dir, meet, cutoff,
                                         stamp = DEPLOYED$stamp) {
  hk <- deployed_history_key(past, dir)
  f <- .ability_snapshot_path(dir, meet, cutoff)
  meta <- c("meet", "cutoff", "as_of", "history_key", "config", "generated_at", "kept")
  if (!nzchar(Sys.getenv("CITIUS_CARD_NOCACHE")) && file.exists(f)) {
    ab <- data.table::as.data.table(arrow::read_parquet(f))
    if (all(meta %in% names(ab)) && nrow(ab) &&
        identical(ab$config[1], stamp) && identical(ab$history_key[1], hk) &&
        isTRUE(as.Date(ab$as_of[1]) == as.Date(as_of))) {
      cli::cli_alert_success(
        "Ability read from snapshot {.path {basename(f)}} (written {format(ab$generated_at[1], '%Y-%m-%d %H:%M')}; stamp, as_of and history all match) -- {format(nrow(ab), big.mark = ',')} rows.")
      ab[, (meta) := NULL]
      data.table::setattr(ab, "snapshot_hit", TRUE)
      data.table::setattr(ab, "history_key", hk)
      return(ab[])
    }
    why <- if (!all(meta %in% names(ab))) "written before read-back existed" else
      if (!identical(ab$config[1], stamp)) "stamp differs" else
      if (!isTRUE(as.Date(ab$as_of[1]) == as.Date(as_of))) "as_of differs" else "history differs"
    cli::cli_alert_info("Ability snapshot {.path {basename(f)}} not reused: {why}; re-estimating.")
  }
  ab <- deployed_ability(past, as_of = as_of, calibration = calibration)
  data.table::setattr(ab, "snapshot_hit", FALSE)
  data.table::setattr(ab, "history_key", hk)
  ab
}

.deployed_ability_raw <- function(past, as_of, calibration, event_params = deployed_event_params(),
                                 weight_col = NULL) {
  hl_map <- DEPLOYED$hl_family
  # THE TABLE REPLACES THE FAMILY MAP, enforced here rather than trusted to a
  # comment. It already carries a half-life per event; leaving hl_family on top
  # would stack two corrections each fitted with the other absent.
  if (!is.null(event_params)) hl_map <- NULL
  if (!length(hl_map)) {
    # EVERY ADJUSTMENT THE OTHER BRANCH PASSES MUST BE PASSED HERE TOO.
    # `adjust_race` was missing from this call while the per-family branch below
    # passed it, so this branch silently fell back to estimate_ability()'s own
    # default of FALSE -- the race-shock strip off, no error, no stamp change.
    # Exactly the failure this file's header describes ("promoting a change
    # meant editing five files and forgetting one was invisible"), and exactly
    # the one the per-family branch's own history already records.
    #
    # WAS DORMANT WHEN FOUND (2026-09-09 review), NOW THE ACTIVE BRANCH: this
    # fix landed in the same commit that promoted event_params.rds, which
    # empties hl_map and makes this the branch every deployed_ability() call
    # takes. Left dormant it would have turned adjust_race off for every
    # family the moment the promotion shipped, with the stamp still reading
    # `strip4fam`. Fixed here, so both branches now pass adjust_race correctly.
    .col <- function(cn, fallback) if (is.null(event_params)) fallback else
      event_params[, c("event_id", "family", cn), with = FALSE]
    return(estimate_ability(past, as_of = as_of,
                            half_life = .col("half_life", DEPLOYED$half_life),
                            races_half_life = .col("races_half_life", DEPLOYED$races_half_life),
                            trim_tactical = .col("trim_tactical", 0.25),
                            context_scale = .col("context_scale", 1),
                            peak_gamma = if (is.null(event_params) ||
                                             !"peak_gamma" %in% names(event_params)) 0 else
                              event_params[, c("event_id", "family", "peak_gamma"), with = FALSE],
                            calibration = calibration,
                            adjust_race = isTRUE(DEPLOYED$adjust_race),
                            weight_col = weight_col))
  }
  if (!is.null(weight_col)) cli::cli_abort("weight_col is supported on the event_params path only (the per-family path has no measured round weighting).")
  reg_f <- data.table::as.data.table(citius_events()[, c("event_id", "family")])
  pf <- merge(data.table::as.data.table(past), reg_f, by = "event_id", all.x = TRUE)
  # `split()` DROPS rows whose grouping value is NA, silently. An event_id absent
  # from the registry (or present with no family) therefore loses its entire
  # history here: no ability row is produced, the entrants join finds nothing,
  # and the event is skipped downstream for "fewer than 3 rated entrants" -- a
  # message that describes a registry gap as a thin field. Nothing errors.
  # Kept rather than aborted: the corpus store carries an `__unmatched__`
  # partition, so an unfamilied event is a real state. They take the global
  # half-life, which is what the no-map branch above does for every event.
  n_nofam <- sum(is.na(pf$family))
  if (n_nofam) {
    ev_nofam <- unique(pf$event_id[is.na(pf$family)])
    cli::cli_alert_warning(
      "{n_nofam} history row{?s} across {length(ev_nofam)} event{?s} have no registry family ({.val {utils::head(ev_nofam, 5)}}); estimated at the global half-life.")
    pf[is.na(family), family := ""]
  }
  data.table::rbindlist(lapply(split(pf, pf$family), function(g) {
    fam <- g$family[1]
    hl <- if (!is.na(fam) && fam %in% names(hl_map)) hl_map[[fam]] else DEPLOYED$half_life
    estimate_ability(g[, !"family"], as_of = as_of, half_life = hl,
                     races_half_life = DEPLOYED$races_half_life,
                     calibration = calibration,
                     adjust_race = isTRUE(DEPLOYED$adjust_race))
  }), fill = TRUE)
}

#' Read the family-pool marks offsets DEPLOYED names, or NULL when none is set.
#'
#' Returns the fitted list from fit_family_pool_offsets.R (`mu0`, `fs_map`,
#' `ev_map`, provenance) with the family gate and file name attached.
deployed_debias_offsets <- function(dir = here::here("citiusdata", "data")) {
  cfg <- DEPLOYED$family_debias
  if (is.null(cfg)) return(NULL)
  f <- file.path(dir, cfg$file)
  if (!file.exists(f)) cli::cli_abort(c(
    "DEPLOYED names family-pool offsets {.file {f}} but the file does not exist.",
    "i" = "Run {.file citiusdata/scripts/fit_family_pool_offsets.R} first."))
  o <- readRDS(f)
  if (!all(c("mu0", "fs_map", "ev_map") %in% names(o))) cli::cli_abort(
    "{.file {f}} is not a family-pool offsets object (needs mu0, fs_map, ev_map).")
  o$families <- cfg$families
  o$file <- cfg$file
  o
}

#' Subtract the fitted per-event level offset from `ability`, gated by family.
#'
#' The offset is a per-event CONSTANT (percent of mark): every entrant in a race
#' moves by the same amount, so placings and every probability are unchanged
#' and only the predicted mark moves. Lookup order matches the backtest arm
#' that measured it (backtest_athletics.R, CITIUS_BT_FAMILY_DEBIAS): event map,
#' else family x sex map, else the grand mean. Events outside the family gate
#' get 0. `ability_peak` is shifted too when present so the two columns keep
#' their relationship; medal_probs() reads the mark from `ability`.
#'
#' Adds a `debias_offset` column (pp, 0 where not applied) so any output can be
#' audited for what was subtracted.
deployed_debias <- function(ab, offsets = deployed_debias_offsets()) {
  if (!data.table::is.data.table(ab)) ab <- data.table::as.data.table(ab)
  if (is.null(offsets) || !nrow(ab)) {
    ab[, debias_offset := 0]
    return(ab[])
  }
  reg <- data.table::as.data.table(citius_events())[, c("event_id", "family", "sex")]
  reg[, fs := paste(family, sex, sep = "|")]
  k   <- match(ab$event_id, reg$event_id)
  fam <- reg$family[k]
  fs  <- reg$fs[k]
  off <- unname(offsets$ev_map[ab$event_id])
  miss <- is.na(off)
  off[miss] <- unname(offsets$fs_map[fs[miss]])
  off[is.na(off)] <- offsets$mu0
  gate <- !is.na(fam) & fam %in% offsets$families
  off[!gate] <- 0
  # A gated family with every offset zero means the lookup matched nothing --
  # the same "flag is on, behaviour is off" shape as the meet_tier no-op of
  # 2026-09-06. Say so instead of shipping the control model under a new stamp.
  if (any(gate) && !any(off[gate] != 0)) cli::cli_abort(
    "family-pool debias: {sum(gate)} ability rows are in gated families and every offset resolved to zero.")
  ab[, debias_offset := off]
  ab[, ability := ability - debias_offset / 100]
  if ("ability_peak" %in% names(ab)) ab[, ability_peak := ability_peak - debias_offset / 100]
  n_hit <- sum(off != 0)
  cli::cli_alert_info(paste0(
    "family-pool debias ({offsets$file}): shifted {n_hit} of {nrow(ab)} ability rows ",
    "across {length(unique(ab$event_id[off != 0]))} events in {.val {offsets$families}}; ",
    "mean offset {round(mean(off[off != 0]), 3)}pp."))
  ab[]
}

#' Apply the field-conditional prior and the aging projection to one race field.
#'
#' ORDER MATTERS and matches the backtest: prior first, then aging.
#' `project_ability()` scales its shift by (1 - shrinkage), so it must see the
#' shrinkage the prior produced, not the unconditional one.
#'
#' @param entrants ability rows for this field, in the order to simulate in
#' @param ages named vector or data.table of athlete_id -> age on the day, or
#'   NULL to skip the aging projection
#' @param venue_alt_m Venue altitude in metres for the race being predicted, or
#'   NULL. Supplying it applies the ALTITUDE ADD-BACK: the counterpart of the
#'   subtraction `estimate_ability()` performs on history.
#'
#'   Two halves, and shipping only the first is a known defect. History is made
#'   altitude-neutral so a Kenyan's Eldoret marks stop reading as slow; without
#'   putting the target venue's altitude back, a race AT altitude is then
#'   predicted from sea-level-neutral ability and comes out systematically fast.
#'   `backtest_athletics.R` documents the identical asymmetry for the race shock
#'   ("nothing put it back for the race being forecast"), which is the same bug
#'   found twice in two different terms.
#'
#'   UNIFORM ACROSS THE FIELD. Venue altitude is a property of the race, so every
#'   entrant shifts by the same amount and the ordering cannot change -- placings
#'   are bit-identical by construction, the property the family-pool debias also
#'   relies on. The per-ATHLETE part of altitude already happened in history.
#'
#'   Inert unless the calibration carries `$altitude`, so passing it against the
#'   deployed calibration changes nothing.
#' @param calibration Required only when `venue_alt_m` is supplied; the add-back
#'   reads `$altitude` from it. Defaults to NULL rather than to
#'   `deployed_calibration()`, which takes a `dir` argument and would error the
#'   moment it was evaluated -- surviving only on R's lazy defaults, which is a
#'   trap rather than a design.
deployed_field <- function(entrants, aging = NULL, ages = NULL,
                           venue_alt_m = NULL, calibration = NULL,
                           as_of = NULL) {
  if (!is.null(venue_alt_m) && is.null(calibration)) {
    cli::cli_abort(c(
      "x" = "{.arg venue_alt_m} was supplied without a {.arg calibration}.",
      "i" = "The add-back reads {.field $altitude} from the calibration; without it the call would silently do nothing."))
  }
  entrants <- data.table::as.data.table(entrants)
  if (DEPLOYED$prior_weight > 0) {
    entrants <- condition_prior(entrants, field = entrants$athlete_id,
                                weight = DEPLOYED$prior_weight)
  }
  # The docstring promises "named vector or data.table" and the code only ever
  # handled the table: `nrow(<named vector>)` is NULL and `&& NULL` is an
  # error, so the documented vector form crashed with an unrelated-looking
  # message. Normalise first, then one code path.
  if (is.numeric(ages) && !is.null(names(ages))) {
    ages <- data.table::data.table(athlete_id = names(ages),
                                   age_now = as.numeric(ages))
  }
  proj_cfg <- DEPLOYED$aging_projection
  if (!is.null(aging) && !is.null(ages) && nrow(data.table::as.data.table(ages))) {
    entrants[data.table::as.data.table(ages), on = "athlete_id", age_now := i.age_now]
  }
  if (!is.null(aging)) {
    use_hybrid <- !is.null(as_of) && !is.null(proj_cfg) &&
      identical(proj_cfg$method, "hybrid_ou_age") &&
      "last_date" %in% names(entrants)
    if (use_hybrid) {
      proj <- suppressWarnings(project_ability(
        entrants, aging,
        method = "hybrid_ou_age",
        as_of = as_of,
        alpha_age = proj_cfg$alpha_age,
        ou_tau = proj_cfg$ou_tau,
        ou_grace = proj_cfg$ou_grace,
        ou_mu_repl_z = proj_cfg$ou_mu_repl_z
      ))
      entrants[proj, on = "athlete_id", ability := i.ability]
    } else if (all(c("age_now", "age_ref") %in% names(entrants))) {
      ok <- entrants[!is.na(age_now) & !is.na(age_ref)]
      if (nrow(ok)) {
        alpha <- if (!is.null(proj_cfg$alpha_age)) proj_cfg$alpha_age else 1
        proj <- suppressWarnings(project_ability(ok, aging, alpha_age = alpha))
        entrants[proj, on = "athlete_id", ability := i.ability]
      }
    }
  }

  # ALTITUDE ADD-BACK, after aging and the prior, immediately before the caller
  # simulates -- the same position the backtest applies it, so the two paths
  # cannot drift.
  if (!is.null(venue_alt_m) && is.finite(venue_alt_m) &&
      !is.null(calibration$altitude) && NROW(calibration$altitude) &&
      "event_id" %in% names(entrants)) {
    .sh <- citius::altitude_effect(venue_alt_m, entrants$event_id,
                                   calibration$altitude, has_cr = TRUE)
    .sh[!is.finite(.sh)] <- 0
    if (any(.sh != 0)) {
      entrants[, ability := ability + .sh]
      if ("ability_peak" %in% names(entrants)) {
        entrants[, ability_peak := ability_peak + .sh]
      }
      .fam <- citius::citius_events()
      .fv <- .fam$family[match(entrants$event_id, .fam$event_id)]
      cli::cli_alert_info(
        "altitude add-back: {venue_alt_m} m applied to {sum(.sh != 0)} of {nrow(entrants)} entrant{?s} ({length(unique(.fv[.sh != 0]))} famil{?y/ies}).")
    } else if (as.numeric(venue_alt_m) > 200) {
      # Loud above h0=200m, because a calibration WITH $altitude that moves nothing
      # at elevation is the silently-inert shape that cost two arms on 2026-09-17.
      cli::cli_alert_warning(
        "altitude add-back requested at {venue_alt_m} m but every entrant shift is zero -- nothing applied.")
    }
  }
  entrants[]
}


#' A name key that survives being rendered differently by two sources
#'
#' The World Athletics feed writes "Camryn Rogers"; the results system writes
#' "Camryn ROGERS". Deduplicating the union of the two on `athlete_name` matches
#' nothing, so every podium present in both sources appeared twice -- visibly, as
#' two golds in the same event. Compare an order-free, case-free set of name
#' tokens instead, which also absorbs "Meshack Kitsubuli BABU" against
#' "Meshack Kitsubuli Babu".
.name_key <- function(x) {
  x <- toupper(trimws(gsub("[[:space:]]+", " ", gsub("[^A-Za-z ]", " ", x))))
  vapply(strsplit(x, " ", fixed = TRUE),
         function(w) paste(sort(w[nzchar(w)]), collapse = "|"), character(1))
}

#' Trust the page title over the route it was captured under
#'
#' The results app is a single-page app: a capture sets `location.hash`, waits,
#' then reads the DOM. If the render has not finished, the DOM still holds the
#' PREVIOUS page while the route says otherwise, and the rows are filed under the
#' wrong event. A staleness check that only rejects the schedule shell will not
#' catch this, because what was captured is a perfectly valid results page --
#' just the wrong one.
#'
#' Sweep 2 filed the women's 200m individual medley final under the men's route,
#' putting Jenna Forrester's 2:09.24 in the same event as Duncan Scott's 1:56.38.
#' The heading on the captured page said WOMEN'S, so the disagreement is
#' detectable and repairable: the title describes what is on the page, the route
#' only describes what was asked for.
.repair_sex_from_title <- function(g) {
  g <- data.table::as.data.table(g)
  if (!all(c("title", "sex", "event_id") %in% names(g))) return(g[])
  # Check WOMEN first -- "WOMEN'S" contains "MEN'S" -- which then makes a plain
  # "MEN" test safe. It must be plain: "\bMEN" in an R string is a BACKSPACE
  # followed by MEN, not a word boundary, so it matches nothing and silently
  # repaired only the women's-filed-as-men's direction.
  tsex <- data.table::fifelse(grepl("WOMEN", g$title, ignore.case = TRUE), "W",
          data.table::fifelse(grepl("MEN", g$title, ignore.case = TRUE), "M",
                              NA_character_))
  bad <- !is.na(tsex) & !is.na(g$sex) & tsex != g$sex & !is.na(g$event_id)
  if (any(bad)) {
    g[bad & tsex == "W", event_id := sub("-M$", "-W", event_id)]
    g[bad & tsex == "M", event_id := sub("-W$", "-M", event_id)]
    g[bad, sex := tsex[bad]]
    data.table::setattr(g, "sex_repaired", sum(bad))
  }
  g[]
}

#' The Glasgow 2026 swimming capture, as a single table
#'
#' The Commonwealth results system is scraped by hand, and it was scraped twice.
#' The first sweep (27 July) ran while the meet was still going and holds 17 of
#' the 34 individual events; the second (4 August) re-walked every schedule day
#' and picked up 27, including five the first sweep never listed. Neither is a
#' superset of the other, so **both are read and the union is what counts**.
#'
#' Every caller must go through this rather than naming a file. Five scripts
#' independently hardcoded `glasgow2026_swimming.json`, so a second capture
#' would otherwise have improved coverage for whichever one was edited and left
#' the rest quietly reading half the meet.
glasgow_swimming <- function(dir) {
  fs <- file.path(dir, c("glasgow2026_swimming.json",
                         "glasgow2026_swimming_sweep2.json",
                         "glasgow2026_swimming_sweep3.json",
                         # Carries the women's 1500m freestyle, whose plain
                         # /FNL-/000100 route is empty because the final was swum
                         # in two sections.
                         "glasgow2026_gapfill.json"))
  fs <- fs[file.exists(fs)]
  if (!length(fs)) stop("no Glasgow swimming capture found in ", dir)
  m <- data.table::rbindlist(
    lapply(fs, function(f) .repair_sex_from_title(parse_crs_export(f))),
    fill = TRUE)
  m <- m[is.na(event_id) | grepl("^SW-", event_id)]   # gapfill also holds athletics
  # The same guard glasgow_athletics() applies, for the same reason. Swimming
  # was never hit by the reaction-time-as-mark parse, but nothing about the
  # scrape makes it immune, and the fastest swim in the programme is a ~21s 50m
  # freestyle -- so anything under 5 seconds in a MATCHED individual event is a
  # misparse, not a swim. Drop the mark, not the row: the entry is still real.
  #
  # Scoped to matched events on purpose. Relay rows come out of this scrape with
  # a country in `athlete_name` and a lane number in `mark_string`, so an
  # unscoped threshold flags a dozen of them and says "impossible mark" about
  # something that was never a mark. They all carry `event_id = NA` and are
  # dropped downstream anyway; flagging them here would only train a reader to
  # ignore the warning that matters.
  bad_m <- is.finite(m$mark) & m$mark < 5 & !is.na(m$event_id)
  if (any(bad_m)) {
    warning(sum(bad_m), " swimming marks under 5s in matched events dropped ",
            "as impossible: ", paste(unique(m$event_id[bad_m]), collapse = ", "))
    m$mark[bad_m] <- NA_real_
    m$mark_string[bad_m] <- NA_character_
  }
  # Normalise the round before deduplicating. The same final was captured by more
  # than one sweep under different labels -- "Final", "Final - Fastest Heat",
  # "Final - Slowest Heat 1" -- so keying on the raw label let one race
  # contribute two or three podiums. An athlete swims a given round once.
  m[, .nk := .name_key(athlete_name)]
  m[, .rk := data.table::fifelse(
      grepl("final", round, ignore.case = TRUE) &
        !grepl("semi|qual", round, ignore.case = TRUE), "Final", round)]
  key <- c("event_id", ".rk", ".nk")
  m <- m[!duplicated(m[, ..key])]
  m[, c(".nk", ".rk") := NULL]

  # Distance finals are swum in SECTIONS -- "Final - Slowest Heat 1" and
  # "Final - Fastest Heat" are both the final, and rank restarts in each. Taken
  # at face value the slow section contributes its own 1-2-3, so a swimmer who
  # finished eleventh overall appears on the podium. Re-rank the whole final on
  # time, which is how the medals are actually decided.
  isfin <- grepl("final", m$round, ignore.case = TRUE) &
           !grepl("semi|qual", m$round, ignore.case = TRUE)
  sect <- m[isfin & !is.na(event_id), .N, by = .(event_id, round)][
    , .(nsect = .N), by = event_id][nsect > 1L]
  if (nrow(sect)) {
    for (ev in sect$event_id) {
      # Take EVERY row of the final, not just the ones with a time. A swimmer
      # who was disqualified or did not finish has no mark, so re-ranking only
      # the finite marks would leave them holding the place they were scraped
      # with -- which for a DQ in the slow section is `place = 1`, "winning"
      # their own heat. That duplicates the real champion's place, and their
      # round label stays "Final - Slowest Heat 1", which still matches every
      # downstream `grepl("final", round)` filter. `place` from this function is
      # read as ground truth by predict_glasgow_swimming.R and
      # score_pretournament.R, so a stale 1 is scored as an actual gold.
      j <- which(isfin & m$event_id == ev)
      if (!length(j)) next
      fin <- j[is.finite(m$mark[j])]
      ord <- order(m$mark[fin])                     # lower time is better
      m$place[fin[ord]] <- seq_along(ord)
      m$place[setdiff(j, fin)] <- NA_integer_       # no time means no placing
      m$round[j] <- "Final"
    }
  }
  m[]
}


#' The Glasgow 2026 athletics results, feed and results-system combined
#'
#' Athletics is normally taken from the World Athletics feed, which is why the
#' CRS recipe says not to scrape it. The feed did not deliver for Glasgow: it
#' carries four competition days (27, 28, 30, 31 July) and never populated 29
#' July or 1 August, so 16 of the 40 individual events had no final -- both
#' Miles, both long jumps, 400m men and women, the men's 5000m among them.
#' Re-querying on 4 August returned the identical 1,000 rows.
#'
#' The results system has them, so both are read and the union is returned. The
#' feed is preferred where an event appears in both: it carries the full
#' canonical schema, while the CRS is a rendered-page scrape.
glasgow_athletics <- function(dir) {
  fromfeed <- readRDS(file.path(dir, "glasgow2026_results.rds"))
  fromfeed <- data.table::as.data.table(fromfeed)
  fromfeed[, source_feed := "wa"]
  f <- file.path(dir, "glasgow2026_athletics_crs.rds")
  crs <- if (file.exists(f)) data.table::as.data.table(readRDS(f)) else NULL
  # The gap-fill carries the two athletics events the sweeps could not reach:
  # the women's heptathlon, whose overall points live on the `athletic-summaries`
  # route family rather than `athletic-result`, and the women's 10,000m walk.
  gf <- file.path(dir, "glasgow2026_gapfill.json")
  if (file.exists(gf)) {
    g <- .repair_sex_from_title(parse_crs_export(gf))
    g <- g[!is.na(event_id) & grepl("^AT-", event_id)]
    crs <- if (is.null(crs)) g else data.table::rbindlist(list(crs, g), fill = TRUE)
  }
  if (is.null(crs) || !nrow(crs)) return(fromfeed[])
  crs[, source_feed := "crs"]

  # Drop scraped rows whose mark cannot be a mark for the event. Sprints and
  # hurdles split the results header over three lines, so a parser reading only
  # the "Rank..." line falls back to the first value it finds -- the REACTION
  # TIME -- and files 0.196 as a 400m. Nobody runs a lap in a fifth of a second,
  # and no throw measures under a metre, so this is decidable rather than a
  # judgement call. Feed rows are never dropped; they are the trustworthy source.
  ori <- data.table::as.data.table(citius_events())[, .(event_id, .ori = orientation)]
  crs <- merge(crs, ori, by = "event_id", all.x = TRUE)
  impossible <- is.finite(crs$mark) & !is.na(crs$.ori) &
    ((crs$.ori == -1L & crs$mark < 5) | (crs$.ori == 1L & crs$mark < 1))
  if (any(impossible)) {
    data.table::setattr(crs, "impossible_dropped", sum(impossible))
    crs <- crs[!impossible]
  }
  crs[, .ori := NULL]
  keep <- intersect(names(fromfeed), names(crs))
  both <- rbind(fromfeed[, ..keep], crs[, ..keep], fill = TRUE)
  # Feed rows win on collision: same event, round, athlete and mark. The athlete
  # is compared on a normalised name key, NOT the raw string -- the two sources
  # render the same person differently and a raw comparison deduplicates nothing.
  # Key on event + round + athlete, NOT the mark. Including the mark makes a
  # WRONG mark look like a different row and survive deduplication: the results
  # system reports a reaction time where the feed reports a finishing time for
  # sprints and hurdles, so Emmanuel Eseme appeared twice in the 100m final, once
  # at 9.83 and once at 0.139. One athlete cannot finish a round twice, so the
  # athlete is the key and the feed's value is the one kept.
  both[, .nk := .name_key(athlete_name)]
  key <- c("event_id", "round", ".nk")
  both <- both[order(match(source_feed, c("wa", "crs")))]
  both <- both[!duplicated(both[, ..key])]
  both[, .nk := NULL]
  both[]
}


#' Refuse a per-athlete spread that no athlete could have
#'
#' A merged identity shows up as one number: a fitted `sigma` far above what the
#' event itself measures. Guy BROOKS reached the Glasgow card at 43% on a median
#' 25th place because "Guy BROOKS" and "George Brooks" share the surname-plus-
#' initial loose key and were linked into one person_id (`BROOKSGEORGE`), giving
#' a sigma of 0.7897 where the event median is 0.008 -- ninety-nine times too
#' big. A race is decided by the MINIMUM, so spread converts directly into win
#' probability and a physically impossible sigma buys a podium place outright.
#'
#' This is a guard, not the fix. The fix is in the crosswalk, which should not
#' merge Guy with George; until that lands, an athlete whose spread exceeds the
#' field's by this margin is treated as UNRATED rather than as a live threat.
#' The threshold is set against the event's own fitted distribution rather than
#' as an absolute, so it carries no assumption about a sport's scale: legitimate
#' outliers here run to about 1.7x the median, so 10x is far outside anything
#' real and well inside the defect.
#'
#' @param ab An `estimate_ability()` table.
#' @param factor How many times the event's median sigma is still credible.
#' @return `ab` with impossible rows dropped, and a `dropped` attribute naming
#'   them so the caller can report rather than silently lose athletes.
drop_impossible_sigma <- function(ab, factor = 10) {
  ab <- data.table::as.data.table(ab)
  if (!all(c("sigma", "event_id") %in% names(ab))) return(ab[])
  ab[, .med := stats::median(sigma, na.rm = TRUE), by = event_id]
  bad <- ab[is.finite(sigma) & is.finite(.med) & .med > 0 & sigma > factor * .med]
  if (nrow(bad)) {
    keep <- ab[!(is.finite(sigma) & is.finite(.med) & .med > 0 & sigma > factor * .med)]
    keep[, .med := NULL]
    data.table::setattr(keep, "dropped",
      bad[, .(athlete_id, event_id, sigma, event_median = .med,
              times = round(sigma / .med, 1))])
    return(keep[])
  }
  ab[, .med := NULL]
  ab[]
}


#' Stop an athlete being credited for having no history at all
#'
#' `drop_impossible_sigma()` catches a merged identity, whose spread is absurd.
#' This catches the other half of the same symptom: an athlete whose evidence has
#' decayed to nothing. `ability_se` is `sigma / sqrt(w_total + kappa)`, so at
#' `w_total = 0` it sits at its maximum, the simulator draws that uncertainty,
#' and the athlete wins often enough to reach the card while typically finishing
#' fortieth. James SANDERSON made the men's 100m freestyle top five on a
#' predicted 54.8s exactly this way -- normal sigma, seven results, zero weight.
#'
#' This is the effect ce4881e measured out of sample: athletes with `w_total < 1`
#' were credited 0.0509 gold and won 0.0412.
#'
#' They are real entrants and stay in the field -- they can win, and removing
#' them would misstate everyone else's chances. What is removed is the PREMIUM
#' for knowing nothing: their posterior uncertainty is set to the event's typical
#' value instead of the maximum. Ability itself is untouched; with no evidence it
#' is already the prior mean, which is the honest estimate.
#'
#' @param ab An `estimate_ability()` table.
#' @param min_w Total weight below which an athlete carries no usable evidence.
temper_unevidenced <- function(ab, min_w = 0.05) {
  ab <- data.table::as.data.table(ab)
  if (!all(c("w_total", "ability_se", "event_id") %in% names(ab))) return(ab[])
  # The per-event median is taken over athletes who CLEAR min_w. In an event
  # where nobody does -- the thinly covered ones, which is precisely where this
  # guard matters most -- that subset is empty, `median(numeric(0))` is NA, and
  # every row then fails `is.finite(.se_med)`. The whole event would be skipped
  # silently, while the printed tempered-count still looked like protection had
  # been applied. Fall back to the all-events median, and count the fallback
  # separately so "nothing needed tempering" cannot be confused with "the guard
  # could not run here".
  ab[, .se_med := stats::median(ability_se[w_total >= min_w], na.rm = TRUE), by = event_id]
  se_global <- stats::median(ab$ability_se[ab$w_total >= min_w], na.rm = TRUE)
  n_fallback <- ab[!is.finite(.se_med), uniqueN(event_id)]
  if (n_fallback && is.finite(se_global)) ab[!is.finite(.se_med), .se_med := se_global]

  hit <- is.finite(ab$w_total) & ab$w_total < min_w & is.finite(ab$.se_med) &
         is.finite(ab$ability_se) & ab$ability_se > ab$.se_med
  n <- sum(hit)
  ab[hit, ability_se := .se_med]
  ab[, .se_med := NULL]
  if (n_fallback) {
    if (is.finite(se_global)) {
      warning(n_fallback, " event(s) had no athlete above min_w; used the ",
              "all-events median ability_se instead")
    } else {
      warning(n_fallback, " event(s) could not be tempered: no athlete above ",
              "min_w anywhere, so there is no typical value to fall back to")
    }
  }
  data.table::setattr(ab, "tempered", n)
  data.table::setattr(ab, "temper_fallback_events", n_fallback)
  ab[]
}
