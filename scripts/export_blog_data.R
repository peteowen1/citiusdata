# Export Glasgow 2026 data for the In The Game blog (inthegame.blog/games).
#
# Re-runnable end to end: harvests whatever the feed has, rebuilds every
# artefact from scratch, uploads to R2. A later run supersedes an earlier one.
#
# There is no CI for this yet (citiusdata#2) — it is run by hand through the
# Games. That makes staleness the default failure mode rather than an edge case,
# so every artefact carries `generated_at` and the site renders an "as at" stamp
# off it. Do not remove that column to tidy the schema.
#
# The one thing to understand before editing: **expected and actual medals must
# be counted over the same set of events**, or the two columns sitting next to
# each other on the hub are not comparable and the page lies. Swimming has no
# predictions at all (citiusdata#3) and relays are unmodelled (citius#1), so
# both are excluded from the model-scope table and reported separately under
# `scope == "official"`. See the medal section below.

suppressMessages(devtools::load_all(here::here("citius")))
library(data.table); library(jsonlite); library(arrow)
# Model inputs come from DEPLOYED, never from literals here. See _deployed.R.
source(here::here("citiusdata", "scripts", "_deployed.R"))
source(here::here("citiusdata", "scripts", "_merge_guards.R"))
source(here::here("citiusdata", "scripts", "_display_names.R"))
source(here::here("citiusdata", "scripts", "_p_top8_guard.R"))
source(here::here("citiusdata", "scripts", "_venue_elevation.R"))

OUT     <- here::here("citiusdata", "data")
BLOG    <- here::here("citiusdata", "blog")
GLASGOW <- 7187518L
# Predictions were locked from data strictly before the first day of competition.
# Anything at or after this date is an outcome, never evidence — see citiusdata#1.
GAMES_START <- as.Date("2026-07-27")
BUCKET  <- "inthegame-data"
PREFIX  <- "games"
NOW     <- Sys.time()

dir.create(BLOG, recursive = TRUE, showWarnings = FALSE)

# --- athletics results -------------------------------------------------------
# Prefer a live harvest; fall back to the last saved copy so a feed outage
# degrades to stale-but-labelled rather than to an empty page.
ath <- tryCatch(setDT(athletics_harvest_competitions(GLASGOW)), error = function(e) NULL)
# `harvest_ok` is published to the site. Without it the freshness banner tracks
# when this SCRIPT ran, not how old the DATA is: run it during a feed outage and
# the page shows a green "as at just now" over yesterday's results, which is the
# exact failure the banner exists to prevent.
harvest_ok <- !(is.null(ath) || !nrow(ath))
if (!harvest_ok) {
  cli::cli_alert_warning("Live harvest failed or empty; falling back to saved results.")
  ath <- setDT(readRDS(file.path(OUT, "glasgow2026_results.rds")))
} else {
  # A live harvest can come back THIN without erroring: the day pages are
  # fetched one by one and a failed day is only warned about. Never let that
  # replace a fuller saved copy (citiusdata#37: 29 Jul and 1 Aug dropped, the
  # export saved the 1,000-row result over 1,489 good rows, results stopped at
  # 31 Jul). Races the live call lacks are kept from the saved copy, and said.
  .saved_f <- file.path(OUT, "glasgow2026_results.rds")
  .saved <- if (file.exists(.saved_f)) setDT(readRDS(.saved_f)) else NULL
  ath <- citius_fuller_harvest(ath, .saved)
  if (attr(ath, "from_saved") > 0L) {
    cli::cli_alert_warning(
      "Live harvest was thinner than the saved copy: kept {attr(ath, 'from_saved')} race{?s} from the saved results (dates rescued {paste(format(attr(ath, 'saved_dates')), collapse = ', ')}).")
  }
  citius_atomic_write(ath, .saved_f)
}
cli::cli_alert_info("Athletics: {nrow(ath)} result{?s}, {uniqueN(ath$race_key)} race{?s}.")

# --- corpus freshness --------------------------------------------------------
# Read BEFORE anything is written, so a hard-stale corpus stops the run rather
# than being discovered after artefacts are already on R2.
#
# This exists because the daily refresh had no way to fail on stale INPUT. It
# only ever checked whether its own steps ran, so it published every morning
# over a corpus drifting further behind -- 9 days by 2026-09-14, with August
# holding 4,813 rows against July's 117,988.
#
# Two thresholds, deliberately different:
#   * WARN (CITIUS_CORPUS_WARN_DAYS, default 10) publishes a caveat to the page.
#     Stale-but-labelled beats silently-stale, which is the same trade
#     harvest_ok makes above.
#   * ABORT (CITIUS_CORPUS_MAX_DAYS, default 45) refuses to publish at all.
#     Set well beyond the warn line on purpose: a site frozen at last week is
#     recoverable, a site frozen at last quarter while claiming to be current
#     is not. Raise it explicitly for a deliberate stale republish.
CORPUS_WARN <- as.integer(Sys.getenv("CITIUS_CORPUS_WARN_DAYS", "10"))
CORPUS_MAX  <- as.integer(Sys.getenv("CITIUS_CORPUS_MAX_DAYS", "45"))
CORPUS_THROUGH <- NA
CORPUS_LAG <- NA_integer_
.corpus_f <- file.path(OUT, "athletics_corpus.parquet")
if (file.exists(.corpus_f)) {
  CORPUS_THROUGH <- suppressWarnings(max(
    as.data.table(arrow::read_parquet(.corpus_f, col_select = "date"))$date, na.rm = TRUE))
  CORPUS_LAG <- as.integer(Sys.Date() - as.Date(CORPUS_THROUGH))
  if (is.na(CORPUS_LAG)) {
    cli::cli_alert_warning("Corpus carries no readable date; freshness unknown.")
  } else if (CORPUS_LAG > CORPUS_MAX) {
    cli::cli_abort(c(
      "Corpus is {CORPUS_LAG} days behind (limit {CORPUS_MAX}); refusing to publish.",
      "i" = "Latest corpus date is {as.character(CORPUS_THROUGH)}.",
      "i" = "Harvest and rebuild, or set {.envvar CITIUS_CORPUS_MAX_DAYS} higher for a deliberate stale republish."))
  } else if (CORPUS_LAG > CORPUS_WARN) {
    cli::cli_alert_warning(
      "Corpus is {CORPUS_LAG} days behind (warn at {CORPUS_WARN}) -- publishing WITH a caveat.")
  } else {
    cli::cli_alert_success("Corpus current to {as.character(CORPUS_THROUGH)} ({CORPUS_LAG} day{?s}).")
  }
} else {
  cli::cli_alert_warning("No athletics_corpus.parquet here; corpus freshness unchecked.")
}

# --- swimming results --------------------------------------------------------
# Glasgow swimming ran 24-26 Jul and is FINISHED. This is an archive, not a
# feed: it refreshes only when someone re-runs the CRS browser recipe.
swim <- tryCatch(glasgow_swimming(OUT),
                 error = function(e) NULL)
# Catching `error` is NOT enough: parse_crs_export() returns an EMPTY table
# without erroring when the export has no rows (a truncated or malformed manual
# CRS scrape). Both paths collapse to zero swimming rows, and the site claims
# "across athletics and swimming" in its medal-table caption — so a whole
# finished sport can vanish while the page insists it is included. Publish the
# count and let the page tell the truth.
if (is.null(swim)) {
  cli::cli_alert_warning("Swimming export failed to parse; continuing with athletics only.")
  swim <- data.table()
}
swim_rows <- nrow(swim)
if (!swim_rows) {
  cli::cli_alert_warning("Swimming contributed ZERO rows - the medal table will exclude it.")
}

# --- unify -------------------------------------------------------------------
# The two feeds carry different columns by nature: athletics has wind and no
# nation, swimming has reaction time and lane. Keep the union, fill NA, and do
# not pretend a missing column is a zero.
KEEP <- c("sport", "event_id", "discipline", "sex", "round", "race_key", "date",
          "athlete_id", "athlete_name", "nation", "place", "mark_string", "mark",
          "perf", "wind", "reaction_time")

norm_results <- function(d) {
  if (!nrow(d)) return(NULL)
  d <- copy(d)
  if (!"sex" %in% names(d) && "sex_code" %in% names(d)) d[, sex := sex_code]
  if (!"nation" %in% names(d)) {
    d[, nation := if ("country" %in% names(d)) country else NA_character_]
  }
  for (nm in setdiff(KEEP, names(d))) d[, (nm) := NA]
  d[, athlete_id := as.character(athlete_id)]
  d[, ..KEEP]
}

results <- rbindlist(list(norm_results(ath), norm_results(swim)), fill = TRUE)

# A final is the medal race. Semifinals match "final" as a substring, which is
# how a scoring script quietly scores the wrong races.
results[, is_final := grepl("final", round, ignore.case = TRUE) &
                      !grepl("semi", round, ignore.case = TRUE)]
# Relays are team events that citius does not model (citius#1). They resolve to
# NA event_id by design; matching on the discipline name too catches any that
# slip through a future registry change.
results[, is_relay := is.na(event_id) | grepl("relay", discipline, ignore.case = TRUE)]

# --- nation lookup -----------------------------------------------------------
# The World Athletics competition feed carries no athlete nationality, so the
# official entry list is the only route to one for athletics. Swimming carries
# it natively from the CRS scrape.
entries <- fromJSON(file.path(OUT, "glasgow2026_entries.json"), simplifyVector = FALSE)
ev_names <- unlist(entries$events)
nz <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)
ent <- rbindlist(lapply(entries$rows, function(r) data.table(
  event = ev_names[r[[1]] + 1], nation = nz(r[[2]]), athlete = nz(r[[3]]))), fill = TRUE)
normkey <- function(x) gsub("[^A-Z]", "", toupper(x))
nat_lookup <- unique(ent[, .(key = normkey(athlete), nation)])[, .(nation = nation[1]), by = key]
# Hand-checked fills for athletes the entry list misses, each with its source
# (citiusdata#36). They only fill a gap: an entry-list nation is never replaced.
nat_over <- fread(file.path(OUT, "nation_overrides.csv"), encoding = "UTF-8")
nat_over[, key := normkey(athlete_name)]
if (anyDuplicated(nat_over$key)) cli::cli_abort("{.file nation_overrides.csv} names an athlete twice.")
nat_lookup <- rbind(nat_lookup, nat_over[!key %in% nat_lookup$key, .(key, nation)])

add_nation <- function(d, name_col) {
  d[, .k := normkey(get(name_col))]
  d[nat_lookup, nation_fill := i.nation, on = c(.k = "key")]
  if (!"nation" %in% names(d)) d[, nation := NA_character_]
  d[is.na(nation), nation := nation_fill]
  d[, c(".k", "nation_fill") := NULL]
  d[]
}

results <- add_nation(results, "athlete_name")
# A medallist with no nation is not a cosmetic gap: the medal tables group by
# nation, so the medal lands in an NA row and the real country is short of it
# (citiusdata#36: two silvers). Stop before anything is built or uploaded.
miss <- results[is_final == TRUE & !is.na(place) & place >= 1L & place <= 3L & is.na(nation)]
if (nrow(miss)) {
  cli::cli_abort(c(
    "x" = "{nrow(miss)} medallist{?s} have no nation, so the medal table would count them under NA.",
    "i" = "Add each to {.file data/nation_overrides.csv} with a source for the nation, then re-run:",
    stats::setNames(
      sprintf("%s - place %d, %s (%s)", gsub("[{}]", "", miss$athlete_name), miss$place,
              ifelse(is.na(miss$discipline), "unknown event", miss$discipline), miss$sex),
      rep("*", nrow(miss)))))
}

# --- predictions -------------------------------------------------------------
# TWO prediction sets, and conflating them would destroy the report card.
#
#   forecast - the locked pre-Games entry-list run. Made before a single race
#              was run, so it is the only thing honest to SCORE. Pinned by
#              filename, never "newest file": selecting by mtime picks up the
#              live re-runs below and silently scores the model on races it has
#              already watched.
#   live     - in-Games re-predictions for events still in progress, conditioned
#              on completed heats (p_reach_r2/p_reach_r3/p_final). Legitimate
#              and more accurate, but it is NOT a forecast and is never scored.
# Fallback usage, keyed by pattern, so `card` below can turn it into a
# caveat the PAGE carries -- not just a console line an operator has to be
# watching CI to see. `generated_at` alone can't say this: it is Sys.time()
# whether the file it read was fresh or a fallback, which is exactly the
# "snapshot silently ageing" failure this verse keeps having (see
# export_athletics_blog.R's identical caveats = c(...) convention). Caught in
# review, 2026-09-09.
ARCHIVE_FALLBACK <- list()

pick_newest <- function(pattern) {
  f <- list.files(OUT, pattern = pattern, full.names = TRUE)
  # FABLE-redteam-2026-09-07 F1: the 2026-09-02 cleanup sweep moved every
  # timestamped Glasgow snapshot into _archive/ on the belief nothing read them;
  # this script does, and the export then died here four mornings running and
  # froze the athlete-ratings page (which is built further down this file).
  # Fall back to the archive, loudly, rather than abort.
  if (!length(f)) {
    f <- list.files(file.path(OUT, "..", "_archive"), pattern = pattern,
                    full.names = TRUE, recursive = TRUE)
    if (length(f)) {
      chosen <- f[which.max(file.info(f)$mtime)]
      ARCHIVE_FALLBACK[[pattern]] <<- list(
        file = basename(chosen), mtime = file.info(chosen)$mtime)
      cli::cli_alert_warning(
        "{.val {pattern}} not in {.path {OUT}}; using archived copy {.file {basename(chosen)}}. Restore it to data/ (see FABLE-redteam-2026-09-07 F1).")
    }
  }
  if (!length(f)) return(NULL)
  f[which.max(file.info(f)$mtime)]
}

locked <- pick_newest("^glasgow2026_entrylist_predictions_.*parquet$")
if (is.null(locked)) cli::cli_abort("No locked entry-list prediction file found.")
fc <- setDT(read_parquet(locked))
# pick_newest() matches on filename and mtime, never content. A stray file that
# matches the glob with a newer mtime would sail through and silently zero the
# whole "Against the model" comparison — which renders on the site as an absent
# section, reading as "nothing to show" rather than "something is broken".
if (!nrow(fc)) cli::cli_abort("Locked forecast {.file {basename(locked)}} has ZERO rows.")
fc[, `:=`(athlete_id = as.character(athlete_id), basis = "forecast",
          source_file = basename(locked))]
# The locked entry-list forecast (2026-07-27T21:39 AEST) was generated 2h20m
# before citius commit 73ef6a4e fixed the -1e300 foul-sentinel tie in
# .rank_desc() (citiusdata#67). Remove the exact uniform foul-tie excess in
# p_top8 without re-simulating the locked pre-Games forecast, then assert every
# forecast event sums to min(8, field_size).
if ("p_top8" %in% names(fc)) {
  fc <- citius_debias_foul_tie_top8(fc)
  rep_top8 <- attr(fc, "repaired")
  if (!is.null(rep_top8) && nrow(rep_top8) > 0L) {
    cli::cli_alert_info(
      "Debiased foul-tie p_top8 excess on {nrow(rep_top8)} forecast event{?s} (worst sum {round(max(rep_top8$sum_before), 3)} -> 8.000; citiusdata#67)."
    )
  }
  citius_assert_placing_sums(fc, cols = "p_top8")
}

live_file <- pick_newest("^glasgow2026_live_predictions_.*parquet$")
lv <- NULL
if (!is.null(live_file)) {
  lv <- setDT(read_parquet(live_file))
  lv[, `:=`(athlete_id = as.character(athlete_id), basis = "live",
            source_file = basename(live_file))]
  # The live run carries athlete_name and no nation; align it onto the forecast
  # schema so one table can hold both without a page having to know which is which.
  if (!"athlete" %in% names(lv) && "athlete_name" %in% names(lv)) {
    lv[, athlete := athlete_name][, athlete_name := NULL]
  }
  lv <- add_nation(lv, "athlete")
  lv <- merge(lv, citius_events()[, .(event_id, discipline, sex)], by = "event_id", all.x = TRUE)
}

# Swimming (citiusdata#3). The meet finished on 26 Jul, so these are NOT a
# forecast: ability is estimated from World Aquatics history dated before the
# Games and scored after the fact. Tagged "retrospective" and kept out of both
# the model-scope medal table and the report card's headline, because the claim
# those make is "we published this before a race was run" and this did not exist
# until two days after the meet ended. It is published because a forward-test on
# an independent feed is worth showing — labelled as what it is.
swim_file <- pick_newest("^glasgow2026_swimming_predictions.*parquet$")
rt <- NULL
if (!is.null(swim_file)) {
  rt <- setDT(read_parquet(swim_file))
  rt[, `:=`(athlete_id = as.character(athlete_id), basis = "retrospective",
            source_file = basename(swim_file))]
  if (!"athlete" %in% names(rt) && "athlete_name" %in% names(rt)) {
    rt[, athlete := athlete_name][, athlete_name := NULL]
  }
  # The swimming feed carries nation on the RESULTS, not the predictions, so the
  # lookup is built from the scraped results rather than the athletics entry list.
  # Read off `results` (already normalised, swimming's `country` mapped to
  # `nation`), not the raw `swim` parse, which still calls the column `country`.
  swim_nat <- unique(results[sport == "Swimming" & !is.na(nation),
                             .(key = normkey(athlete_name), nation)]
                     )[, .(nation = nation[1]), by = key]
  rt[, .k := normkey(athlete)]
  rt[swim_nat, nation := i.nation, on = c(.k = "key")]
  rt[, .k := NULL]
  rt <- merge(rt, citius_events()[, .(event_id, discipline, sex)],
              by = "event_id", all.x = TRUE)
  cli::cli_alert_info("Swimming retrospective: {nrow(rt)} row{?s} across {uniqueN(rt$event_id)} event{?s}.")
}

pred <- rbindlist(list(fc, lv, rt), fill = TRUE)
cli::cli_alert_info(
  "Predictions: forecast {nrow(fc)} row{?s}/{uniqueN(fc$event_id)} event{?s} from {.file {basename(locked)}}; live {if (is.null(lv)) 0L else nrow(lv)} row{?s}.")

# The locked forecast must never have seen a Glasgow result (citiusdata#1).
if (!is.null(fc$generated_at) && any(as.Date(fc$generated_at) >= GAMES_START)) {
  cli::cli_alert_warning(
    "Locked forecast was generated on/after the first day of competition - verify it excluded competition {GLASGOW} before publishing a report card.")
}

# --- medal tables ------------------------------------------------------------
# TWO scopes, emitted as one table with a `scope` column so a page cannot
# accidentally put them in the same column and imply they are comparable.
#
#   official - every medal awarded, relays and swimming included. What a
#              newspaper prints. Has no expected counterpart.
#   model    - only events we predicted: individual athletics finals. Expected
#              and actual are counted over exactly the same events, and
#              `expected_todate` is restricted to finals already run, so the
#              two numbers on the hub answer the same question.
medallists <- results[is_final == TRUE & !is.na(place) & place >= 1L & place <= 3L]

official <- medallists[, .(gold   = sum(place == 1L),
                           silver = sum(place == 2L),
                           bronze = sum(place == 3L)), by = nation]
official[, `:=`(scope = "official", expected_todate = NA_real_,
                expected_full = NA_real_, expected_medals_full = NA_real_)]

# Expected always comes from the LOCKED forecast. Using the live re-predictions
# here would mean the "expected" column already knew the heat results.
predicted_events <- unique(fc$event_id)
done_events <- unique(medallists[!is_relay & event_id %in% predicted_events]$event_id)

model_actual <- medallists[!is_relay & event_id %in% predicted_events,
                           .(gold   = sum(place == 1L),
                             silver = sum(place == 2L),
                             bronze = sum(place == 3L)), by = nation]
model_exp <- fc[, .(expected_full = sum(p_gold),
                    expected_medals_full = sum(p_medal)), by = nation]
model_exp_todate <- fc[event_id %in% done_events, .(expected_todate = sum(p_gold)), by = nation]

model <- Reduce(function(a, b) merge(a, b, by = "nation", all = TRUE),
                list(model_actual, model_exp, model_exp_todate))
for (nm in c("gold", "silver", "bronze")) model[is.na(get(nm)), (nm) := 0L]
model[, scope := "model"]

medals <- rbindlist(list(official, model), fill = TRUE)
medals[, `:=`(events_scored = length(done_events),
              events_predicted = length(predicted_events),
              generated_at = NOW)]
setorder(medals, scope, -gold, -silver, -bronze)

# --- scorecard ---------------------------------------------------------------
# Everything score_glasgow2026.R prints, returned as data instead of cat().
card <- list(generated_at = format(NOW, "%Y-%m-%dT%H:%M:%S%z"),
             games = "Commonwealth Games 2026", venue = "Glasgow",
             prediction_file = basename(locked),
             scored_basis = "forecast",
             # Freshness of the DATA, as distinct from freshness of this run.
             # `generated_at` alone cannot tell the site whether the numbers are
             # current: it is Sys.time() whether the feed answered or not.
             harvest_ok = harvest_ok,
             swim_rows = swim_rows,
             results_through = as.character(max(results$date, na.rm = TRUE)),
             # CORPUS freshness, which harvest_ok does NOT cover.
             #
             # harvest_ok answers "did the Glasgow results feed respond". It
             # says nothing about the corpus every rating and prediction on
             # this site is estimated from -- and that is the one that had
             # silently drifted. Audited 2026-09-14: the corpus was 9 days
             # behind, the competition catalogue 18, and this script had run
             # green every morning throughout, republishing with a fresh
             # generated_at over all of it.
             #
             # Published as DATA rather than only warned to the console, for
             # the same reason the archive-fallback caveats below are: a
             # console warning is invisible the moment generated_at stamps
             # Sys.time() over the page.
             corpus_through = as.character(CORPUS_THROUGH),
             corpus_lag_days = CORPUS_LAG)

# STALE-CORPUS CAVEAT. Same mechanism as the archive-fallback caveats below and
# for the same reason -- the page must say so itself, because generated_at
# cannot. Appended rather than assigned, so it coexists with them.
if (!is.na(CORPUS_LAG) && CORPUS_LAG > CORPUS_WARN) {
  card$corpus_stale <- TRUE
  card$caveats <- c(if (is.null(card$caveats)) character(0) else card$caveats, sprintf(
    "Ratings and predictions are estimated from results up to %s, %d days before this page was built -- any more recent form is not reflected.",
    as.character(CORPUS_THROUGH), CORPUS_LAG))
}

# ARCHIVE-FALLBACK CAVEATS, if any of the three pick_newest() calls above used
# one. Written into the manifest, not just the console, so a re-run that falls
# back stays visible on the page rather than reading as current the moment
# generated_at stamps Sys.time() over it.
if (length(ARCHIVE_FALLBACK)) {
  card$source_data_archived <- TRUE
  card$caveats <- vapply(ARCHIVE_FALLBACK, function(x)
    sprintf("Served from an archived snapshot (%s, saved %s) -- the live file was missing when this ran.",
            x$file, format(x$mtime, "%Y-%m-%d %H:%M")),
    character(1), USE.NAMES = FALSE)
} else {
  card$source_data_archived <- FALSE
}

finals <- results[is_final == TRUE & !is.na(place) & place > 0L & !is_relay &
                    event_id %in% predicted_events]
if (nrow(finals)) {
  # Scored against the LOCKED forecast only — never the live re-predictions.
  p <- fc[, .(race_id = event_id, athlete_id, p_gold, p_medal)]
  o <- finals[, .(race_id = event_id, athlete_id,
                  hit = place == 1L, hit_medal = place <= 3L)]
  # Only score races whose actual winner we predicted at all; otherwise this
  # measures entry-list coverage rather than the model. Tested against the
  # PREDICTIONS (p), not `o`: `o` comes from the results, so `any(hit)` is true
  # for every final and excluded nothing (issue #60).
  keep <- unique(o[hit == TRUE, .(race_id, athlete_id)][
    p[, .(race_id, athlete_id)], on = .(race_id, athlete_id), nomatch = NULL]$race_id)
  card$races_scored <- length(keep)
  card$races_skipped_winner_absent <- length(setdiff(unique(finals$event_id), keep))

  if (length(keep)) {
    g <- score_predictions(p[race_id %in% keep], o[race_id %in% keep], "p_gold")
    m <- score_predictions(p[race_id %in% keep],
                           o[race_id %in% keep, .(race_id, athlete_id, hit = hit_medal)],
                           "p_medal")
    card$gold  <- g$overall[c("brier", "brier_baseline", "brier_skill", "n_races")]
    card$medal <- m$overall[c("brier", "brier_baseline", "brier_skill")]
    card$reliability <- g$reliability

    top <- p[race_id %in% keep][order(race_id, -p_gold)][, .SD[1], by = race_id]
    top <- merge(top, o[hit == TRUE, .(race_id, winner = athlete_id)], by = "race_id")
    card$favourite_won <- sum(top$athlete_id == top$winner)
    card$favourite_of  <- nrow(top)

    # Where the winner ranked in our list. "Favourite won" is a harsh binary in a
    # 12-strong field; rank shows whether a miss was a near-miss.
    rk <- p[race_id %in% keep][order(race_id, -p_gold)][,
            .(rank = which(athlete_id == o[race_id == .BY$race_id & hit == TRUE]$athlete_id[1]),
              field = .N), by = race_id]
    card$winner_rank <- rk

    # Probability sitting on athletes who never contested the final is a FIELD
    # error, not a model error. Report it rather than renormalise it away.
    contested <- unique(results[is_final == TRUE & event_id %in% keep, .(race_id = event_id, athlete_id)])
    ghost <- p[race_id %in% keep][!contested, on = .(race_id, athlete_id)]
    ghost[, eliminated := athlete_id %in% unique(results$athlete_id)]
    card$nonstarter_gold_mass <- list(
      eliminated_earlier = sum(ghost[eliminated == TRUE]$p_gold),
      never_at_games     = sum(ghost[eliminated == FALSE]$p_gold))
  }
} else {
  card$races_scored <- 0L
}

# --- swimming retrospective, scored SEPARATELY -------------------------------
# Its own key in the scorecard, never folded into card$gold. The headline claim
# is about a published pre-Games forecast; this is a post-hoc forward-test on a
# different sport and a different feed, and averaging the two would quietly
# launder one into the other.
if (!is.null(rt) && nrow(rt)) {
  sf <- results[sport == "Swimming" & is_final == TRUE & !is.na(place) &
                  place > 0L & !is_relay & event_id %in% unique(rt$event_id)]
  if (nrow(sf)) {
    # The two swimming feeds do NOT share an athlete id: predictions carry World
    # Aquatics UUIDs, the CRS results carry their own. They are joined on
    # athlete_key(), which sorts name tokens so "Hannah STERRY" and
    # "STERRY Hannah" agree - the same key the upstream script uses. Matching is
    # partial by nature (many Commonwealth swimmers have no World Aquatics
    # history at all), which is why races whose WINNER is unmatched are dropped
    # below rather than counted as misses.
    ps <- rt[, .(race_id = event_id, athlete_id = athlete_key(athlete), p_gold, p_medal)]
    os <- sf[, .(race_id = event_id, athlete_id = athlete_key(athlete_name),
                 hit = place == 1L, hit_medal = place <= 3L)]
    ps <- ps[!is.na(athlete_id)]; os <- os[!is.na(athlete_id)]
    # A race counts only if the actual winner is in the predicted field. Without
    # this, the score measures how many swimmers World Aquatics has a history
    # for, not how good the model is.
    # A race counts only if the actual winner is in the predicted field.
    # Otherwise the score measures how many swimmers World Aquatics happens to
    # have a history for, not how good the model is.
    keep_s <- merge(os[hit == TRUE, .(race_id, athlete_id)],
                    ps[, .(race_id, athlete_id)],
                    by = c("race_id", "athlete_id"))$race_id
    card$swimming_retro <- list(
      basis = "retrospective",
      note = "Model re-run on data available before the meet; not a published forecast.",
      races_scored = length(keep_s),
      races_skipped_winner_unrated = length(setdiff(unique(sf$event_id), keep_s)))
    if (length(keep_s)) {
      gs <- score_predictions(ps[race_id %in% keep_s], os[race_id %in% keep_s], "p_gold")
      ms <- score_predictions(ps[race_id %in% keep_s],
                              os[race_id %in% keep_s, .(race_id, athlete_id, hit = hit_medal)],
                              "p_medal")
      card$swimming_retro$gold  <- gs$overall[c("brier", "brier_baseline", "brier_skill", "n_races")]
      card$swimming_retro$medal <- ms$overall[c("brier", "brier_baseline", "brier_skill")]
      tops <- ps[race_id %in% keep_s][order(race_id, -p_gold)][, .SD[1], by = race_id]
      tops <- merge(tops, os[hit == TRUE, .(race_id, winner = athlete_id)], by = "race_id")
      card$swimming_retro$favourite_won <- sum(tops$athlete_id == tops$winner)
      card$swimming_retro$favourite_of  <- nrow(tops)
    }
  }
}

# --- events registry ---------------------------------------------------------
reg <- citius_events()[, .(event_id, sport, discipline, sex, family, tactical, technical)]
status <- results[, .(results = .N,
                      races = uniqueN(race_key),
                      final_done = any(is_final & !is.na(place)),
                      last_date = max(date, na.rm = TRUE)), by = event_id]
# Every event we predicted OR have results for. Restricting to events with
# results would hide the 26 athletics events still to come, which is most of the
# schedule and exactly what a reader visiting mid-Games wants to see.
ids <- union(status[!is.na(event_id)]$event_id, predicted_events)
events <- merge(reg[event_id %in% ids], status[!is.na(event_id)], by = "event_id", all.x = TRUE)
events[is.na(results), `:=`(results = 0L, races = 0L, final_done = FALSE)]
events[, `:=`(predicted = event_id %in% predicted_events, generated_at = NOW)]

# --- athlete history ---------------------------------------------------------
# Career marks for the athletes actually at these Games, so the site can show
# what a result means against a career rather than in isolation. Scoped to
# Glasgow participants on purpose: the full 308k-row history is the wrong thing
# to put behind a per-athlete page, and shipping it would put megabytes on the
# wire for a page that reads one athlete at a time.
HIST_COLS <- c("athlete_id", "athlete_name", "date", "event_id", "discipline",
               "sex_code", "round", "mark_string", "mark", "perf", "place",
               "wind", "race_code", "venue_city", "age", "comp_name")
who <- unique(c(as.character(results$athlete_id), as.character(pred$athlete_id)))
who <- who[!is.na(who)]
# DELIBERATELY championship_results, NOT the corpus -- do not "align" this with
# the ratings source below. This read is for DISPLAY and needs `athlete_name`,
# which the corpus does not carry at all. (An earlier version of this comment
# also claimed `mark_string`, `comp_name` and `venue_city` were missing; the
# corpus does carry those three. Corrected 2026-08-14 -- the reason to keep this
# read is `athlete_name`, and overstating it invites someone to disprove the
# stated reason and then make the swap.)
# Line 390 fills any missing column with NA rather than erroring, so swapping
# this would blank every athlete's name on every per-athlete page and nothing
# would fail. The ratings table is model-facing and joins on athlete_id, which
# is why it moved to the corpus and this did not.
hist <- tryCatch(
  # Exactly HIST_COLS, which the rows are narrowed to four lines below anyway
  # -- without `columns=` this paid for all 33 columns first.
  #
  # NOTE this makes the NA-fill loop below unreachable on the DuckDB path:
  # load_championship_results() validates `columns` against CITIUS_DB_SCHEMA
  # and aborts naming the unknown one, so a HIST_COLS entry the table lacks now
  # fails loudly here instead of arriving as a silent all-NA column. That is
  # the better failure, and the loop still guards the .rds fallback path below.
  with_citius_db_connection(function(conn) load_championship_results(
    conn, columns = HIST_COLS), read_only = TRUE),
  error = function(e) {
    cli::cli_warn("citius.duckdb unavailable ({conditionMessage(e)}); falling back to championship_results.rds.")
    NULL
  }
)
if (is.null(hist) || !nrow(hist)) hist <- setDT(readRDS(file.path(OUT, "championship_results.rds")))
hist <- hist[as.character(athlete_id) %in% who]
for (nm in setdiff(HIST_COLS, names(hist))) hist[, (nm) := NA]
hist <- hist[, ..HIST_COLS]
setnames(hist, "sex_code", "sex")
hist[, `:=`(athlete_id = as.character(athlete_id), generated_at = NOW)]
setorder(hist, athlete_id, -date)
cli::cli_alert_info(
  "Athlete history: {nrow(hist)} row{?s} for {uniqueN(hist$athlete_id)} of {length(who)} Glasgow athlete{?s}.")

# --- evergreen athlete ratings (citius#2) -------------------------------------
# Ability is on each event's own performance scale (log-mark, signed so higher is
# better), so a sprinter's number and a thrower's are not comparable. THREE
# comparable scales are published side by side and the site toggles between them,
# because they answer different questions and each lies in its own way:
#
#   z         - standard deviations above the event mean. Keeps the elite tail
#               legible. Negative for half the field, and its spread depends on
#               how deep the event is.
#   pct_best  - predicted mark as a share of the best mark ON RECORD IN THIS
#               DATASET. Always available, because the denominator is data we
#               actually hold.
#   pct_wr    - predicted mark as a share of the ratified WORLD RECORD, joined
#               from data/world_records.csv. NA wherever that file has no entry
#               for the event, and the site hides the option rather than showing
#               a dash for every row.
#
# Percentile was dropped (2026-07-28, Pete): in the men's 100m the top six read
# 100.0, 100.0, 99.9, 99.9, 99.9, 99.9 - it crushes the only part of the table
# anyone cares about.
#
# A fourth scale Pete asked for - expected medal chance against a reference
# field - is NOT here on purpose. It needs the package's own simulation
# semantics (condition shocks, tail_df, foul rates), and hand-rolling those out
# here would let the site's numbers drift from the model's. Filed as citius#5.
RATING_ACTIVE_DAYS <- 730          # "current" ratings, not an all-time archive
# Without a calibration, estimate_ability() falls back to FLAT context weights —
# heats, finals and every competition tier counted equally. That would still
# produce a plausible-looking table, so load it explicitly rather than let the
# fallback ship silently.
calibration <- deployed_calibration(OUT)

# RESOLVED 2026-08-13: the page is now built from the CORPUS, the same history
# the deployed calibration is fitted on.
#
# The objection recorded here was that the corpus "would multiply the active
# population many times over", shifting `z` and `pct_best` for every athlete.
# MEASURED, and it does not: the 730-day active filter absorbs almost all of the
# extra history, so the active population grows 425,769 -> 458,240 (+7.6%), the
# 800m W field 14,504 -> 15,109, and z moves by ~0.00 for athletes near the top.
# The stated reason not to do this was wrong by two orders of magnitude.
#
# What it buys is the reason to do it. Race keys are built differently in the two
# sources -- championship_results shares 0 of 509,650 keys with the calibration,
# the corpus shares 100% -- so `calibration$race` was UNJOINABLE on this page.
# Fitted race effects cover 73.06% of the corpus's races, which is what lets a
# tactically slow race be corrected rather than charged to the athlete. That is
# the defect behind the Werro case; see
# ../../docs/incidents/werro-underrated-2026-08-13.md.
#
# Age coverage also improves 76.5% -> 84.5%, which moves the aging item closer to
# viable without settling it.
#
# NOTE the consequence for anyone comparing published tables across this date:
# ranks move because the POPULATION moved, not only because the model did.
CITIUS_RATINGS_SOURCE <- Sys.getenv("CITIUS_RATINGS_SOURCE", "athletics_corpus.rds")
clean_all <- flag_implausible(hist_src <- setDT(readRDS(file.path(OUT, CITIUS_RATINGS_SOURCE))))
clean_all <- clean_all[!is.na(event_id) & !is.na(perf)]
# Attach venue elevation so citius#50 smooth altitude physics fires on corpus marks
# (athletics_corpus.rds carries venue_city rather than alt_m).
if (!"alt_m" %in% names(clean_all) && "venue_city" %in% names(clean_all)) {
  .alt_lk <- unique(venue_elevation(OUT, quiet = TRUE)[, .(venue_city, alt_m)], by = "venue_city")
  clean_all[.alt_lk, alt_m := i.alt_m, on = "venue_city"]
  cli::cli_alert_info(
    "Altitude elevation joined onto corpus: {round(100 * mean(is.finite(clean_all$alt_m)), 1)}% of rows carry alt_m.")
}
AS_OF <- max(clean_all$date, na.rm = TRUE)
ratings <- deployed_ability(clean_all, as_of = AS_OF, calibration = calibration)

# estimate_ability() already returns last_date per athlete-event — merging a
# second copy in produced last_date.x / last_date.y and a confusing failure.
ratings[, athlete_id := as.character(athlete_id)]
ratings <- ratings[!is.na(last_date) & as.numeric(AS_OF - last_date) <= RATING_ACTIVE_DAYS]

# Project ability to AS_OF using M6_Hybrid_OU_Age (Two-Way FE smooth concave
# aging curve + OU inactivity reversion toward replacement level; parameters in
# DEPLOYED$aging_projection). Uses latest observed (age, date) per athlete across
# clean_all so aging advances smoothly through inactivity and post-40 decline
# applies consistently, while athletes without recorded age still receive OU
# inactivity reversion with age_shift = 0.
aging <- deployed_aging(OUT)
proj_cfg <- DEPLOYED$aging_projection
ratings[, age_now := NA_real_]
if ("age" %in% names(clean_all)) {
  age_src <- clean_all[!is.na(age) & is.finite(age) & !is.na(date),
                       .(athlete_id = as.character(athlete_id),
                         age = as.numeric(age),
                         date = as.Date(date))]
  if (nrow(age_src)) {
    setorder(age_src, athlete_id, -date)
    age_last <- age_src[!duplicated(athlete_id),
                        .(athlete_id, age_now = age + as.numeric(AS_OF - date) / 365.25)]
    ratings[age_last, age_now := i.age_now, on = "athlete_id"]
  }
}
ratings <- suppressWarnings(project_ability(
  ratings, aging,
  method = if (!is.null(proj_cfg$method)) proj_cfg$method else "hybrid_ou_age",
  as_of = AS_OF,
  alpha_age = proj_cfg$alpha_age,
  ou_tau = proj_cfg$ou_tau,
  ou_grace = proj_cfg$ou_grace,
  ou_mu_repl_z = proj_cfg$ou_mu_repl_z
))
n_aged <- ratings[is.finite(age_shift) & age_shift != 0, .N]
n_ou <- if ("ou_shift" %in% names(ratings)) ratings[is.finite(ou_shift) & ou_shift != 0, .N] else 0L
cli::cli_alert_info(
  "aging (M6_Hybrid_OU_Age): age-projected {n_aged} and OU-reverted {n_ou} of {nrow(ratings)} rating rows to AS_OF ({as.character(AS_OF)}).")

# --- page rank for the thin-record events (DEPLOYED$page_rank, Pete 2026-11-10) ---
# page_score = ability - k * sqrt(sd_fit^2 + sd_avail^2). `ability` (the version E
# best estimate) is unchanged and still drives the predicted mark, scales and medal
# odds; page_score only ORDERS the page, so an athlete unraced for a long time sits
# lower because we are less sure, not because we pretend they got slower. Continuous:
# no cut-offs. Every other event: page_score = ability, page_sd = NA.
PR <- DEPLOYED$page_rank
ratings[, `:=`(page_score = ability, page_sd = NA_real_)]
if (!is.null(PR) && isTRUE(DEPLOYED$thin_blend$enabled)) {
  sdm <- fread(file.path(OUT, PR$sd_model)); sdb <- setNames(sdm$value, sdm$term)
  need_terms <- c("(Intercept)", "log1p(gap/30)", "log(wR_2)", "scale")
  if (!all(need_terms %in% names(sdb))) cli::cli_abort("{.file {PR$sd_model}} lacks terms {.val {setdiff(need_terms, names(sdb))}}.")
  last_any <- clean_all[!is.na(date), .(last_any = max(date)), by = .(athlete_id = as.character(athlete_id))]
  ratings[last_any, last_any := i.last_any, on = "athlete_id"]
  pr_ev <- ratings$event_id %in% PR$events
  ratings[pr_ev, .w_pr := data.table::fifelse(
    is.finite(blend_wR) & blend_wR > 0, blend_wR,
    data.table::fifelse(is.finite(w_total) & w_total > 0, w_total, NA_real_)
  )]
  ratings[pr_ev, .sd_av := sigma_between * (1 - 0.5^(pmax(as.numeric(AS_OF - last_any), 0) / PR$avail_half_life))]
  pr_fit <- pr_ev & is.finite(ratings$.w_pr) & ratings$.w_pr > 0
  ratings[pr_fit, .sd_fit := sqrt(exp(sdb[["(Intercept)"]] +
    sdb[["log1p(gap/30)"]] * log1p(pmax(as.numeric(AS_OF - last_date), 0) / 30) +
    sdb[["log(wR_2)"]] * log(.w_pr))) * sdb[["scale"]]]
  ratings[pr_fit, page_sd := sqrt(.sd_fit^2 + .sd_av^2)]
  # Guard: never allow n = 1 / unblended rows in PR$events to retain page_sd = NA
  # and bypass the uncertainty penalty; fall back to sd_avail (plus ability_se when finite).
  pr_fb <- pr_ev & !is.finite(ratings$page_sd) & is.finite(ratings$.sd_av)
  if (any(pr_fb)) {
    ratings[pr_fb, page_sd := sqrt(data.table::fifelse(is.finite(ability_se), ability_se, 0)^2 + .sd_av^2)]
  }
  ratings[pr_ev & is.finite(page_sd), page_score := ability - PR$k * page_sd]
  n_pr <- ratings[pr_ev & is.finite(page_sd), .N]
  if (n_pr == 0L) cli::cli_abort("page_rank: 0 rows scored in its {length(PR$events)} events; check blend_wR / sigma_between.")
  cli::cli_alert_info("page_rank: {n_pr} rows in {length(PR$events)} events ordered by ability - {PR$k} x sd (median sd {round(100 * median(ratings[pr_ev, page_sd], na.rm = TRUE), 2)}%).")
  ratings[, intersect(c(".sd_fit", ".sd_av", ".w_pr", "last_any"), names(ratings)) := NULL]
}

# Comparable scales, computed WITHIN event over the active population.
ratings[, `:=`(z = (ability - mean(ability)) / stats::sd(ability),
               pct_best = 100 * exp(ability - max(ability))), by = event_id]
ratings[, n_event := .N, by = event_id]
# An event with ONE active athlete has no field to rank against. sd() is NA so z
# takes care of itself, but pct would read 50 (a median percentile in a field of
# one) and pct_best exactly 100 ("matched the best mark on record" — which is
# their own). Both are arithmetically fine and editorially false, so all three
# are reported missing. The earlier version of this guard only nulled z, which
# left the two fabricated numbers shipping under a comment claiming otherwise.
ratings[n_event <= 1L, `:=`(z = NA_real_, pct_best = NA_real_)]

# --- % of world record -------------------------------------------------------
# Records are HAND-MAINTAINED reference data, which is the category most likely
# to be quietly wrong, so they live in one reviewable file with a source and a
# checked-on date per row rather than being embedded here. Any event without an
# entry gets NA and the site hides the option for it; a missing record shows as
# nothing, never as a made-up denominator.
#
# Do NOT populate this from a general web scrape. An attempt on 2026-07-28
# returned the WOMEN'S 100m as 10.61 when the record is 10.49 (Griffith-Joyner,
# 1988, verified), along with stale marks for the 5000m, 10000m and 100m hurdles.
# The failure mode is a summariser mis-reading a large table, and it is silent:
# a wrong denominator makes every athlete in that event read wrong with nothing
# erroring.
#
# Note on the men's marathon, because it caught this session out: 1:59:30 IS the
# ratified record (Sabastian Sawe, London, 26 Apr 2026). It was wrongly dismissed
# as Kipchoge's INEOS exhibition — which was 1:59:40, a different time. Do not
# "correct" a fetched record from memory; check it.
WR_FILE <- file.path(OUT, "world_records.csv")
wr <- if (file.exists(WR_FILE)) fread(WR_FILE) else NULL
if (!is.null(wr)) {
  need <- c("event_id", "mark")
  if (!all(need %in% names(wr))) {
    cli::cli_abort("{.file world_records.csv} must have columns {.field {need}}.")
  }
  wr <- wr[!is.na(event_id) & !is.na(mark)]
  # A header-only file reads back with LOGICAL columns, so the merge below fails
  # on a type mismatch rather than simply matching nothing. Treat it as absent.
  if (!nrow(wr)) wr <- NULL else wr[, event_id := as.character(event_id)]
}
if (!is.null(wr)) {
  # parse_mark() handles the sexagesimal forms a records list actually uses
  # ("1:59:30", "3:50.07") as well as plain "9.58"/"8.95"/"9126", and strips WA
  # annotation suffixes. as.numeric() would silently NA every time-based record.
  wr <- merge(wr[, .(event_id, wr_mark = parse_mark(mark))],
              citius_events()[, .(event_id, orientation)], by = "event_id")
  if (anyNA(wr$wr_mark)) {
    cli::cli_abort(c("Unparseable mark in {.file world_records.csv}.",
                     i = "Rows: {.val {wr[is.na(wr_mark)]$event_id}}"))
  }
  wr[, wr_perf := to_perf(wr_mark, orientation)]
  ratings <- merge(ratings, wr[, .(event_id, wr_perf)], by = "event_id", all.x = TRUE)
  # Same ratio-to-reference as pct_best, against the record instead of our best.
  ratings[, pct_wr := 100 * exp(ability - wr_perf)]
  ratings[, wr_perf := NULL]
  cli::cli_alert_info(
    "World records: {uniqueN(wr$event_id)} event{?s} have one; {uniqueN(ratings[is.na(pct_wr)]$event_id)} do not.")
} else {
  ratings[, pct_wr := NA_real_]
  cli::cli_alert_warning(
    "{.file world_records.csv} is {if (file.exists(WR_FILE)) 'empty' else 'missing'} - the % of WR scale is absent and the site will hide it.")
}

# Scales are computed over the FULL active population above — that is what makes
# a percentile a percentile — but only the top slice is published. The full set
# is 77,755 rows / 5.1 MB, which is not a thing to put on the wire for a page
# nobody scrolls to row 900 of. `n_event` travels with each row so the site can
# say what the rank is out of, and pct/z stay honest because they were never
# computed on the truncated set.
RATING_TOP_N <- 150L
setorder(ratings, event_id, -page_score)
ratings <- ratings[, head(.SD, RATING_TOP_N), by = event_id]

# --- medal forecast (citius#5, DECIDED 2026-11-08, citiusverse DECISIONS) -----
# For each event, today's best athletes go into ONE simulated final the same
# size as that event's Paris 2024 final (Tokyo 2025 for the 35 km walks): 8 in
# sprints/hurdles/800, 12 in the 1500m and field events, ~80 in the marathon.
# p_gold sums to 1 and p_medal to 3 per event; athletes outside the final get
# NA and the site shows nothing for them. The simulation is the package's own
# simulate_event() + medal_probs() with a championship-final context, never
# re-implemented here (the reason this was kept out of the export until now).
# Final sizes come from data/medal_reference_fields.parquet (only its counts).
# A missing file leaves both columns NA with a warning rather than failing the
# whole page. Chances are comparable within an event, not across events: an
# 80-runner marathon is flatter than an 8-runner sprint by construction.
MEDAL_N_SIMS <- 10000L
MEDAL_REF_F <- file.path(OUT, "medal_reference_fields.parquet")
ratings[, `:=`(p_gold = NA_real_, p_medal = NA_real_, medal_final_size = NA_integer_)]
if (!file.exists(MEDAL_REF_F)) {
  cli::cli_alert_warning("{.file {basename(MEDAL_REF_F)}} missing: medal forecast columns left empty.")
} else {
  medal_sizes <- read_parquet(MEDAL_REF_F, col_select = "event_id")
  medal_sizes <- as.data.table(medal_sizes)[, .(size_final = .N), by = event_id]
  medal_done <- 0L
  for (ev_m in intersect(medal_sizes$event_id, unique(ratings$event_id))) {
    # size_final, not n: deployed_ability() returns a column called n, which
    # would shadow it inside data.table brackets.
    size_final <- medal_sizes[event_id == ev_m, size_final]
    # The final is picked by PAGE ORDER (page_score; = ability outside the six
    # thin-record events), so the medal odds agree with the ranking on the same
    # page (Pete 2026-11-10): an athlete the page ranks 91st cannot carry a 19%
    # gold chance. Each finalist is still simulated on `ability`, its best estimate.
    field <- head(ratings[event_id == ev_m & is.finite(ability) & is.finite(sigma)][order(-page_score)], size_final)
    if (nrow(field) < 4L) next
    sim <- simulate_event(field, n_sims = MEDAL_N_SIMS, calibration = calibration,
                          context = list(meet_tier = "M1", round_class = "final"), seed = 1L)
    mp <- as.data.table(medal_probs(sim))[, .(athlete_id = as.character(athlete_id), p_gold, p_medal)]
    # The sums are the whole point of the column: check them, don't assume.
    # A bad event is left blank with a warning, never allowed to stop the
    # 07:30 page build: a hard stop here would freeze the whole ratings page.
    if (abs(sum(mp$p_gold) - 1) > 1e-6 || abs(sum(mp$p_medal) - min(3, nrow(mp))) > 1e-6) {
      cli::cli_alert_warning("Medal forecast for {ev_m} left empty: gold sums to {sum(mp$p_gold)}, medals to {sum(mp$p_medal)}.")
      next
    }
    idx <- which(ratings$event_id == ev_m)
    hit <- match(ratings$athlete_id[idx], mp$athlete_id)
    rows <- idx[!is.na(hit)]
    if (length(rows) != nrow(mp)) {
      cli::cli_alert_warning("Medal forecast for {ev_m} left empty: {nrow(mp)} simulated, {length(rows)} matched back to the ratings.")
      next
    }
    set(ratings, i = rows, j = "p_gold", value = mp$p_gold[hit[!is.na(hit)]])
    set(ratings, i = rows, j = "p_medal", value = mp$p_medal[hit[!is.na(hit)]])
    set(ratings, i = rows, j = "medal_final_size", value = as.integer(size_final))
    medal_done <- medal_done + 1L
  }
  cli::cli_alert_info(
    "Medal forecast: {medal_done} event{?s} simulated ({MEDAL_N_SIMS} runs each); {sum(!is.na(ratings$p_medal))} rated athletes carry a chance.")
}

# NAMES COME FROM A SOURCE THAT HAS THEM.
#
# This read `clean_all` directly, which was right while the page was built on
# championship_results.rds. The ratings source moved to athletics_corpus.rds
# (the block above), and the corpus carries NO `athlete_name` -- 27 columns, all
# keyed on athlete_id. So every run since that switch died here with
#   Object 'athlete_name' not found amongst [source, athlete_id, event_id, ...]
# and exit=1, which is why the published table froze on 2026-08-12 and never
# picked up the 2026-08-13 coasting deploy. The Werro fix broke the page it was
# meant to fix, and the only trace was a FAIL line in blog/refresh.log.
names_src <- if ("athlete_name" %in% names(clean_all)) clean_all else {
  cli::cli_alert_info(
    "{.file {CITIUS_RATINGS_SOURCE}} carries no {.field athlete_name}; taking names from championship_results.rds.")
  # A SECOND, DELIBERATE full read. `hist` at line ~395 is the same file but is
  # immediately narrowed to the Glasgow athletes and to HIST_COLS, while the name
  # lookup needs every athlete who can reach a rating. Do not "simplify" this
  # into a reuse of `hist` -- it would blank the name of anyone outside that meet.
  d2 <- tryCatch(
    # This lookup is only ever athlete_id -> athlete_name: 2 columns of 33.
    with_citius_db_connection(function(conn) load_championship_results(
      conn, columns = c("athlete_id", "athlete_name")), read_only = TRUE),
    error = function(e) {
      cli::cli_warn("citius.duckdb unavailable ({conditionMessage(e)}); falling back to championship_results.rds.")
      NULL
    }
  )
  if (is.null(d2) || !nrow(d2)) d2 <- data.table::setDT(readRDS(file.path(OUT, "championship_results.rds")))
  d2
}
names_lk <- unique(names_src[!is.na(athlete_name),
                             .(athlete_id = as.character(athlete_id), athlete_name)]
                   )[, .(athlete_name = athlete_name[1]), by = athlete_id]
ratings <- merge(ratings, names_lk, by = "athlete_id", all.x = TRUE)
# A ratings table with blank names is worse than no table: it reads as missing
# data about the athlete rather than a broken join.
#
# NOTE WHAT THIS MEASURES: `ratings` is already the top-150-per-event slice, so
# the floor is coverage of the rows that will PUBLISH, not of the corpus. The
# separate 2026-08-14 measurement that put the two sources at 100% overlap was
# over all 354,247 corpus athletes and is not what this line checks -- keeping
# the two claims distinct, because one is a guard and the other is a fact about
# the namespaces.
if (!nrow(ratings)) {
  cli::cli_abort(c("x" = "No rating rows survived to the name join.",
                   "i" = "The coverage check below would compare against nothing."))
}
.name_cov <- mean(!is.na(ratings$athlete_name))
if (.name_cov < 0.99) {
  cli::cli_abort(c(
    "x" = "Only {round(100 * .name_cov, 1)}% of published rating rows resolved to a name.",
    "i" = "{.file {CITIUS_RATINGS_SOURCE}} and the name source must share an
           athlete_id namespace."))
}
ratings <- merge(ratings, citius_events()[, .(event_id, sport, discipline, sex, orientation)],
                 by = "event_id", all.x = TRUE)

# The rating in raw form is a log-scale number nobody can read. The mark it
# implies is the same quantity in units a reader already knows — "9.84" needs no
# explaining, "+3.57 standard deviations" does. Same package formatter as the
# per-event card, so an athlete cannot show one time on the meet page and a
# different one here.
#
# It is a TYPICAL mark, not a peak: the ability is a recency-weighted average, so
# it reads slightly slow against a championship final. The column tooltip says so.
ratings[, c("pred_mark", "mark_unit") := predicted_mark(ability, orientation)]
ratings[, orientation := NULL]

# --- latest race / SB / PB, to sit next to the predicted mark (blog#586) ------
# A predicted mark alone gives a reader nothing to judge it against. These three
# are what they'd compare it to anyway, so publish them rather than make them
# guess. (The comparison is one the model wins: measured on T1 elite, centred
# MAE, leakage-safe -- 10.7% better than latest race, 11.7% than SB, 27.4% than
# PB. It does NOT beat a mean of the athlete's last 5, which is why nothing here
# claims more than "better than the obvious single-number guesses".)
#
# `perf` is orientation-signed (perf = orientation * log(mark)), so HIGHER is
# always better whether the event is timed or measured. That makes "best" a
# plain max() and removes the single biggest way this could go wrong -- sorting
# field events backwards.
#
# Scoped to the athletes that actually publish (top 150 per event), not the full
# 4.5M-row history, and read separately from `hist` above -- that one is narrowed
# to Glasgow participants and would blank every rated athlete who wasn't there.
rated_ids <- unique(ratings$athlete_id)
marks_src <- tryCatch(
  # The six columns mk_all selects below. `legal` and `mark_string` are load
  # bearing here: a DNF/DQ/NM row has no parseable mark but is still an honest
  # "what did they last run", so this deliberately does not narrow to perf.
  with_citius_db_connection(function(conn) load_championship_results(
    conn, columns = c("athlete_id", "event_id", "date", "perf",
                      "mark_string", "legal")), read_only = TRUE),
  error = function(e) {
    cli::cli_warn("citius.duckdb unavailable ({conditionMessage(e)}); falling back to championship_results.rds.")
    NULL
  }
)
if (is.null(marks_src) || !nrow(marks_src)) {
  marks_src <- setDT(readRDS(file.path(OUT, "championship_results.rds")))
}
# NOT filtered on !is.na(perf) here -- a DNF/DQ/no-height row has no parseable
# mark (perf is NA whenever mark doesn't parse), but it is still real, current
# information about the athlete's last competition appearance. Filtering it
# out here silently reports an OLDER valid race as "latest", contradicting the
# comment below. Measured on this corpus: 12.7% of (athlete_id, event_id)
# groups have their true most recent row fail !is.na(perf) -- not a rare edge
# case. SB/PB (below) DO need a genuine comparable mark, so they filter on
# !is.na(perf) themselves, downstream of this unfiltered read.
mk_all <- marks_src[as.character(athlete_id) %in% rated_ids & !is.na(date),
                    .(athlete_id = as.character(athlete_id), event_id, date, perf,
                      mark_string, legal)]

# Latest race takes the most recent result whatever the wind, and whatever the
# outcome -- a DNF/DQ/NM is still an honest answer to "what did they last
# run", not something to skip past. Ties on the same date (one field-event
# session legitimately produces several rows via multiple attempts) resolve to
# the best-perf row via the -perf tertiary key, not an arbitrary one: 6.5% of
# groups have same-day ties, and 94% of those ties have differing perf values,
# so the tiebreak genuinely changes what gets published.
#
# `perf_na` is an explicit tertiary key, NOT redundant with `-perf`: setorder()
# does NOT reliably put NA last for a `-col` (descending) sort key once an
# earlier key has ties -- confirmed directly (setorder(d, g, -d2, -p) left an
# NA `p` row ahead of a real one within a `d2` tie). Without this, a same-day
# DNF/DQ row (perf NA) could win the pick over a same-day row with a real
# mark, publishing a blank latest_mark when a real one was available.
mk_all[, perf_na := is.na(perf)]
setorder(mk_all, athlete_id, event_id, -date, perf_na, -perf)
mk_all[, perf_na := NULL]
latest_mk <- mk_all[, .(latest_mark = mark_string[1], latest_date = date[1]),
                    by = .(athlete_id, event_id)]
# `latest_mark` is legitimately "" for ~5% of athletes: their true most recent
# row has no mark_string recorded at all in the source feed (a scratch/no-show
# with nothing else to show, not a formatting issue this script could recover).
# The blog page should render that as "no result", not as a missing row.

mk <- mk_all[!is.na(perf)]

# SB and PB are record claims, so they take wind-legal marks ONLY. `legal` is
# FALSE on 166k rows and NA on 4.8k, and `%in% TRUE` excludes both -- deliberate,
# because a record claim should fail closed. In the men's 100m alone, two of the
# six best marks by perf are wind-aided (Jacobs 9.67 w+4.1, De Grasse 9.69 w+4.8)
# and would otherwise publish as somebody's personal best.
#
# Indoor and outdoor are pooled, matching how the ability model itself treats
# them. Conventional athletics splits those records; if that becomes a complaint,
# split here rather than in the page.
legal_mk <- mk[legal %in% TRUE]
setorder(legal_mk, athlete_id, event_id, -perf)
pb_mk <- legal_mk[, .(pb_mark = mark_string[1]), by = .(athlete_id, event_id)]
sb_mk <- legal_mk[data.table::year(date) == data.table::year(AS_OF),
                  .(sb_mark = mark_string[1]), by = .(athlete_id, event_id)]

for (tbl in list(latest_mk, sb_mk, pb_mk)) {
  ratings <- merge(ratings, tbl, by = c("athlete_id", "event_id"), all.x = TRUE)
}
cli::cli_alert_info(
  "Marks: latest on {round(100 * mean(!is.na(ratings$latest_mark)))}%, SB on {round(100 * mean(!is.na(ratings$sb_mark)))}%, PB on {round(100 * mean(!is.na(ratings$pb_mark)))}% of rating rows.")

RATING_COLS <- c("athlete_id", "athlete_name", "event_id", "sport", "discipline", "sex",
                 "ability", "ability_se", "z", "pct_best", "pct_wr", "pred_mark",
                 "mark_unit", "latest_mark", "latest_date", "sb_mark", "pb_mark",
                 "n", "w_total", "n_event", "last_date",
                 # medal forecast (citius#5): NA outside each event's simulated final
                 "p_gold", "p_medal", "medal_final_size",
                 # page order for the thin-record events (DEPLOYED$page_rank); = ability elsewhere
                 "page_score", "page_sd")
for (nm in setdiff(RATING_COLS, names(ratings))) ratings[, (nm) := NA]
ratings <- ratings[, ..RATING_COLS]
ratings[, `:=`(as_of = AS_OF, generated_at = NOW)]
setorder(ratings, event_id, -page_score)
cli::cli_alert_info(
  "Ratings: {nrow(ratings)} athlete-event row{?s} across {uniqueN(ratings$event_id)} event{?s}, as of {format(AS_OF)}.")

# --- write + upload ----------------------------------------------------------
# One display form for athlete names (citiusdata#55). The Games feeds write the
# surname in capitals for most athletes and title case for the rest, so the same
# person read "Edwin KURGAT" in the predictions and "Edwin Kurgat" in the
# results. Done HERE, after every join above, because normkey()/athlete_key()
# lookups were built on the raw strings and must keep seeing them. The raw form
# is kept in a second column.
pred[, athlete_raw := athlete][, athlete := citius_display_name(athlete)]
results[, athlete_name_raw := athlete_name][, athlete_name := citius_display_name(athlete_name)]
# The athlete page reads these two as well, so they get the same form; their
# column lists (HIST_COLS, RATING_COLS) stay as they are, with no raw copy.
hist[, athlete_name := citius_display_name(athlete_name)]
ratings[, athlete_name := citius_display_name(athlete_name)]

pred[, generated_at_export := NOW]
results[, generated_at := NOW]

artefacts <- list(
  "cg2026-predictions.parquet" = pred,
  "cg2026-results.parquet"     = results,
  "cg2026-medals.parquet"      = medals,
  "cg2026-athlete-history.parquet" = hist,
  "athlete-ratings.parquet"    = ratings,
  "events.parquet"             = events)

for (nm in names(artefacts)) {
  write_parquet(artefacts[[nm]], file.path(BLOG, nm), compression = "snappy")
  cli::cli_alert_success("{nm}: {nrow(artefacts[[nm]])} row{?s}")
}
write_json(card, file.path(BLOG, "cg2026-scorecard.json"), auto_unbox = TRUE,
           digits = 6, pretty = TRUE, na = "null")

upload <- function(f) {
  key <- sprintf("%s/%s/%s", BUCKET, PREFIX, f)
  # shQuote is not optional: the cache-control value contains a space, and
  # system2() does no quoting on Windows, so it arrives as two arguments and
  # wrangler reports a baffling error about --file instead.
  args <- c("r2", "object", "put", shQuote(key), "--file", shQuote(file.path(BLOG, f)),
            "--cache-control", shQuote("public, max-age=300"), "--remote")
  st <- suppressWarnings(system2("wrangler", args, stdout = TRUE, stderr = TRUE))
  ok <- is.null(attr(st, "status")) || attr(st, "status") == 0
  if (ok) cli::cli_alert_success("uploaded {key}")
  else cli::cli_alert_danger("FAILED {key}: {paste(tail(st, 3), collapse = ' ')}")
  ok
}

if (!nzchar(Sys.getenv("CITIUS_SKIP_UPLOAD"))) {
  # The scorecard carries the freshness stamp the whole site trusts, so it goes
  # LAST and only if every data artefact landed. Uploading it unconditionally
  # publishes a brand-new "as at just now" banner over a medal table that failed
  # to upload and is a run behind — fresh-looking and wrong, with nothing on the
  # page contradicting it.
  ok <- vapply(names(artefacts), upload, logical(1))
  if (!all(ok)) {
    cli::cli_abort(c(
      "{sum(!ok)} data upload{?s} failed - scorecard NOT uploaded.",
      i = "R2 still serves the previous run's scorecard, so the site stays
           self-consistent. Re-run once the cause is fixed."))
  }
  if (!upload("cg2026-scorecard.json")) cli::cli_abort("Scorecard upload failed.")
} else {
  cli::cli_alert_info("CITIUS_SKIP_UPLOAD set - wrote to {.file {BLOG}} only.")
}
