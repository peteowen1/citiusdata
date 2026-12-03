# Swimming calibration and out-of-sample backtest.
#
# Mirrors backtest_championships.R: ability is re-estimated per competition from
# swims dated strictly before it began, and entrants are the athletes who
# actually contested the final. Swimming has a stable athlete key (World
# Aquatics PersonId), so cross-meet linking is exact rather than name-matched.

suppressMessages(devtools::load_all(here::here("citius")))
library(data.table)
source(here::here("citiusdata", "scripts", "_env.R"))

OUT <- here::here("citiusdata", "data")
N_SIMS <- 20000L

# Input is switchable so the multi-source corpus can be compared against the
# single-source history with nothing else changed. Any other difference between
# the two runs would be uninterpretable.
HISTORY <- Sys.getenv("CITIUS_SWIM_HISTORY", "swimming_history.rds")
# 1825 days = 10 half-lives at 180 days; the oldest retained swim carries ~0.1%
# of the weight of a fresh one.
HISTORY_DAYS <- .env_int("CITIUS_HISTORY_DAYS", "1825")
history <- readRDS(file.path(OUT, HISTORY))
cli::cli_alert_info("Input: {HISTORY}")
history <- history[!is.na(event_id) & !is.na(athlete_id)]
cli::cli_alert_info(
  "{nrow(history)} swim{?s}, {uniqueN(history$athlete_id)} athlete{?s}, {uniqueN(history$competition_id)} competition{?s}."
)

# --- calibration -------------------------------------------------------------
clean <- flag_implausible(history)
# Key on the column the per-competition filter uses, so each of those filters is
# a binary search rather than a scan of every row.
if ("comp_start" %in% names(clean)) data.table::setkey(clean, comp_start)
calibration <- calibrate(clean, min_races = 10L, centre = "auto", max_iter = 2000L)
calibration <- apply_v7_calibration_defaults(calibration, sport = "swimming")
# Swimming uses 180 days, NOT the 730 tuned for athletics. Validated on 895
# races: 180 beats 730 on every measure (gold skill 0.253 vs 0.234, mean
# reliability gap 0.035 vs 0.046, 70% vs 67% of races beating baseline).
#
# The half-life is not a global constant or even a sport constant - it tracks
# how often athletes in a discipline actually compete. Swimming's World Cup
# circuit means a 180-day window still holds ample evidence, so shortening it
# buys recency for free. Athletics is sparser: at 180 days most athletes fall
# below w_total = 1, ability_se balloons to ~2x sigma, and favourites get
# under-rated. Do not copy a tuned value across sports.
half_life_fitted <- fit_half_life(clean[!is.na(perf)])
half_life <- .env_num("CITIUS_HALF_LIFE", "180")
cat("\nfitted (next-result MAE) vs used (ranking-tuned):\n")
print(half_life_fitted); cat("using:", half_life, "days\n")

saveRDS(calibration, file.path(OUT, "calibration_swimming.rds"))
saveRDS(half_life, file.path(OUT, "half_life_swimming.rds"))

cli::cli_h2("Swimming calibration")
cat("tail_df:", calibration$tail_df, "\n")
print(calibration$events[calibrated == TRUE][order(-n_races)][1:10,
  .(event_id, sigma_within = round(sigma_within, 4),
    condition_sd = round(condition_sd, 4), cond_share = round(cond_share, 2),
    n_races)])
cat("\nfitted half-lives:\n"); print(half_life)
cat("\nround context:\n"); print(calibration$round)

# --- backtest ----------------------------------------------------------------
# World Aquatics labels the round "Finals" (plural); "Semifinals" must not match.
finals <- clean[!is.na(place) & !is.na(perf) &
                  grepl("^finals?$", round, ignore.case = TRUE)]
cli::cli_alert_info("{uniqueN(finals$competition_id)} competition{?s} with finals.")

all_pred <- list(); all_out <- list()
# The SCORED set must be held fixed while the history varies, or an A/B compares
# two different test sets and any change in skill is uninterpretable. Point
# CITIUS_SCORE_COMPS at a results file and only its competitions are scored --
# the richer corpus is then used purely to estimate ability.
SCORE_FROM <- Sys.getenv("CITIUS_SCORE_COMPS", "")
score_cids <- unique(finals$competition_id)
if (nzchar(SCORE_FROM)) {
  ref <- data.table::as.data.table(readRDS(file.path(OUT, SCORE_FROM)))
  ref_cids <- unique(ref[grepl("^finals?$", round, ignore.case = TRUE),
                         competition_id])
  score_cids <- intersect(score_cids, ref_cids)
  cli::cli_alert_info(
    "Scoring the {length(score_cids)} competition{?s} defined by {SCORE_FROM};      history supplies ability only."
  )
}

# CALIBRATION LEAK, stated rather than left implicit. The per-competition ability
# refit below is strictly out of sample, but `calibrate()` above was fitted on
# the WHOLE history -- including every competition scored here. Anything the
# calibration carries per athlete or per race (sensitivity, sigma_within,
# condition_sd, tail_df) was therefore fitted partly on the races being
# predicted. backtest_athletics.R:54-83 makes the same overlap visible for
# athletics and measured it as small; nothing equivalent has been measured for
# swimming, so the number here is an upper bound on this backtest's honesty, not
# a validated allowance.
#
# Fix properly by calibrating on history before the earliest scored competition.
# Until then this prints instead of hiding.
# Stated as the constant it is, not as a ratio. `score_cids` is derived from
# `finals`, which is derived from `clean`, so the overlap is 100% on every run by
# construction -- a percentage here would read as a diagnostic that could come
# back healthy, and it never can.
cli::cli_alert_warning(c(
  "All {length(score_cids)} scored competition{?s} are inside the calibration ",
  "corpus by construction; this backtest's calibration is NOT out of sample."))

for (cid in score_cids) {
  block <- finals[competition_id == cid]
  cut_date <- min(block$comp_start, na.rm = TRUE)

  # Bound the history window, as backtest_athletics.R already does. Without it
  # every one of the scored competitions re-scans the corpus back to 1959. With
  # a 180-day half-life a swim four years old carries weight 0.5^8 ~ 0.004, so
  # nearly all of that work is arithmetic on numbers that round to nothing.
  # This is exact given the recency decay, not an approximation -- raise
  # CITIUS_HISTORY_DAYS if the half-life is ever lengthened.
  past <- clean[comp_start < cut_date & comp_start >= cut_date - HISTORY_DAYS &
                  !is.na(perf)]
  if (nrow(past) < 500L) next
  ability <- estimate_ability(past, as_of = cut_date, half_life = half_life,
                              calibration = calibration)

  # Keyed by competition+event, and that is CORRECT for swimming even though
  # athletics needs race_key. The rule is how PLACINGS are assigned, and the two
  # sports genuinely differ:
  #
  #   swimming  115 of 116 multi-section groups rank GLOBALLY (one winner across
  #             all heats -- a distance "timed final" is swum in heats but
  #             placed on time overall)
  #   athletics 2,462 of 2,545 rank PER SECTION (each gala section has its own
  #             place 1)
  #
  # Keying swimming per race_key gives 4.5% multi-winner races and 11.1% with NO
  # winner, because it splits a timed final into heats. Per competition+event it
  # is 0.3% and 0.0%. Do not copy the athletics fix across.
  #
  # Note the asymmetry: race_key is still the right unit for the SHARED SHOCK in
  # decompose_races(), since those heats were swum separately in their own
  # conditions. Scoring unit and conditions unit are not the same thing.
  for (ev in unique(block$event_id)) {
    field <- unique(block[event_id == ev], by = "athlete_id")
    entrants <- ability[event_id == ev & athlete_id %in% field$athlete_id]
    if (nrow(entrants) < 4L) next

    sim <- simulate_event(entrants, n_sims = N_SIMS,
                          calibration = calibration, seed = 11L)
    mp <- medal_probs(sim)
    key <- paste(cid, ev)
    mp[, race_id := key]
    # Carry the model's own uncertainty through to the predictions. Task 13 --
    # probabilities too evenly spread -- is a hypothesis ABOUT shrinkage, and it
    # has stayed open partly because shrinkage was never recorded alongside the
    # probability it is supposed to explain.
    mp[entrants, on = "athlete_id",
       `:=`(shrinkage = i.shrinkage, w_total = i.w_total, n_results = i.n,
            ability_se = i.ability_se)]
    all_pred[[length(all_pred) + 1L]] <- mp

    all_out[[length(all_out) + 1L]] <- data.table(
      race_id = key, athlete_id = mp$athlete_id,
      hit = mp$athlete_id %in% field[place == 1L]$athlete_id,
      hit_medal = mp$athlete_id %in% field[place <= 3L]$athlete_id)
  }
}

pred <- rbindlist(all_pred, fill = TRUE)
outc <- rbindlist(all_out, fill = TRUE)

cov <- outc[, .(winner_present = any(hit)), by = race_id]
keep <- cov[winner_present == TRUE]$race_id
cli::cli_alert_info("{nrow(cov)} event{?s}; winner in field for {length(keep)}.")

gold <- score_predictions(pred[race_id %in% keep], outc[race_id %in% keep], "p_gold")
medal <- score_predictions(pred[race_id %in% keep],
                           outc[race_id %in% keep, .(race_id, athlete_id, hit = hit_medal)],
                           "p_medal")

cli::cli_h2("Swimming backtest (winner-in-field)")
cat(sprintf("gold  brier %.4f vs %.4f  skill %+.3f\n",
            gold$overall$brier, gold$overall$brier_baseline, gold$overall$brier_skill))
cat(sprintf("medal brier %.4f vs %.4f  skill %+.3f\n",
            medal$overall$brier, medal$overall$brier_baseline, medal$overall$brier_skill))
print(gold$reliability[n >= 10])

saveRDS(list(gold = gold, medal = medal, predictions = pred, outcomes = outc),
        file.path(OUT, "backtest_swimming.rds"))
