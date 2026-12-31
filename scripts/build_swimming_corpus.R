# Assemble the swimming corpus from all sources, on ONE identity per person and
# with overlapping performances counted once.
#
# WHY: the same swim can legitimately appear in more than one feed. A British
# swimmer's international race is in World Aquatics AND, if the meet was ranked,
# in Swim England. Counting it twice inflates w_total, which REDUCES shrinkage --
# so the athletes we cover best would be the least regressed to the mean, which
# is exactly backwards.
#
# IDENTITY: the four feeds use four disjoint id namespaces. The crosswalk's
# person_id is the single identity; without it one swimmer is several people
# holding partial careers, and empirical Bayes shrinks each of the fragments.
#
# Usage:  Rscript scripts/build_swimming_corpus.R
VERSE <- here::here()
suppressMessages({library(citius); library(data.table)})
source(here::here("citiusdata", "scripts", "_corpus_repairs.R"))
D <- file.path(VERSE, "citiusdata", "data")
say <- function(...) cat(sprintf(...), "\n", sep = "")

xw <- setDT(arrow::read_parquet(file.path(D, "athlete_crosswalk_swimming.parquet")))
id2person <- unique(xw[!is.na(athlete_id), .(source, athlete_id, person_id)])

parts <- list()

f <- file.path(D, "swim_athlete_history.rds")
if (file.exists(f)) {
  wa <- setDT(readRDS(f))
  wa[, `:=`(source = "worldaquatics", is_best = FALSE)]
  parts$wa <- wa
  say("worldaquatics: %s rows", format(nrow(wa), big.mark = ","))
}

# The MEET harvest, which the career harvest cannot replace. Athlete pages give
# a swimmer's results but no competition id, no race grouping and no meet start
# date -- so whole fields, race effects and any competition-level backtest all
# depend on this source specifically. The same swims appear in both routes and
# are merged below.
f <- file.path(D, "swimming_history.rds")
if (file.exists(f)) {
  wm <- setDT(readRDS(f))
  wm[, `:=`(source = "worldaquatics", is_best = FALSE)]
  parts$wm <- wm
  say("worldaquatics (meets): %s rows, %s competitions",
      format(nrow(wm), big.mark = ","), format(uniqueN(wm$competition_id), big.mark = ","))
}

f <- file.path(D, "swimengland_rankings.rds")
if (file.exists(f)) {
  se <- setDT(readRDS(f))
  se[, source := "swimengland"]
  parts$se <- se
  say("swimengland:   %s rows (ranked lists, is_best)", format(nrow(se), big.mark = ","))
}

d <- file.path(D, "swimcloud_cache")
if (dir.exists(d) && length(list.files(d))) {
  cache_files <- list.files(d, full.names = TRUE)
  raw <- lapply(cache_files, function(p) tryCatch(readRDS(p), error = function(e) NULL))
  bad <- cache_files[vapply(raw, is.null, logical(1))]
  if (length(bad)) {
    say("swimcloud cache: %d corrupt file%s dropped silently otherwise: %s%s",
        length(bad), if (length(bad) == 1L) "" else "s",
        paste(basename(head(bad, 10)), collapse = ", "),
        if (length(bad) > 10) sprintf(" and %d more", length(bad) - 10) else "")
  }
  sc <- rbindlist(raw, fill = TRUE)
  if (nrow(sc)) {
    sc[, source := "swimcloud"]
    parts$sc <- sc
    say("swimcloud:     %s rows", format(nrow(sc), big.mark = ","))
  }
}

keep <- c("source", "athlete_id", "athlete_name", "event_id", "discipline",
          "date", "mark", "mark_string", "place", "round", "comp_name",
          # The source's own competition id must survive. Substituting the
          # competition NAME turned Swim England's 17,317 ranked meets into
          # pseudo-competitions and the backtest reported 5,508 "competitions
          # with finals" against a true 43.
          "competition_id", "comp_start", "race_code",
          "course", "is_best", "race_key")
# Fill missing columns with a TYPED NA. A bare NA is logical, and if every
# source lacks a column the result is a logical column that then refuses a
# character or Date assignment later.
na_for <- list(source = NA_character_, athlete_id = NA_character_,
               athlete_name = NA_character_, event_id = NA_character_,
               discipline = NA_character_, date = as.Date(NA),
               mark = NA_real_, mark_string = NA_character_, place = NA_integer_,
               round = NA_character_, comp_name = NA_character_,
               competition_id = NA_character_, comp_start = as.Date(NA),
               race_code = NA_character_, course = NA_character_,
               is_best = NA, race_key = NA_character_)
all <- rbindlist(lapply(parts, function(p) {
  for (m in setdiff(keep, names(p))) p[[m]] <- na_for[[m]]
  p[, ..keep]
}), fill = TRUE)
say("\ncombined: %s rows", format(nrow(all), big.mark = ","))

# ---- repair stale race_key (citiusdata#15) ----------------------------------
# Found 2026-08-25: race_key is `competition_id|event_id|heat_name`, baked in
# at harvest time. For Individual Medley events specifically, event_id was NA
# when race_key was first built (match_event() works fine on "Women's 100m
# Medley" TODAY -- verified -- so whatever caused the original mismatch is
# already resolved for the row's own event_id column, just never propagated
# into the cached race_key string). The stale "|NA|" middle field then made
# calibrate()/the SEQ engine treat every heat sharing a NUMBER as one race
# regardless of event or sex -- 100% of Medley race_keys in swimming_history
# .rds carried this, source of the cross-sex contamination this issue tracked.
# Repair here (not just at swimming_history.rds, which was fixed directly as a
# one-time repair) so a future full re-harvest can't silently reintroduce it:
# substitute the row's own CURRENT event_id into the existing race_key string,
# preserving the original heat-level granularity rather than rebuilding from
# a coarser field (`round` here is phase-level, e.g. "Heats" for every heat of
# an event -- rebuilding from it would merge every heat of one event into one
# block, a different and worse bug).
# Only touch rows whose race_key matches the EXACT expected stale shape for
# THIS row's own competition_id ("<competition_id>|NA|<rest>") -- a bare
# grepl("|NA|") would also match unrelated race_key shapes from other sources
# (swimengland/swimcloud don't share this convention) and a vectorized
# sub()/tstrsplit() across a mixed-format column is exactly the kind of
# per-row assumption that breaks silently on the field it wasn't built for.
expected_prefix <- paste0(all$competition_id, "|NA|")
stale <- !is.na(all$event_id) & !is.na(all$race_key) &
  startsWith(all$race_key, expected_prefix)
n_stale <- sum(stale)
if (n_stale > 0) {
  rest <- substring(all$race_key[stale], nchar(expected_prefix[stale]) + 1L)
  all[stale, race_key := paste0(competition_id, "|", event_id, "|", rest)]
  say("repaired %s stale race_key row(s) (event_id known, race_key still carried the old NA)",
      format(n_stale, big.mark = ","))
}
# Rows that contain "|NA|" somewhere but did NOT match the exact prefix above
# are a different shape -- surfaced, not silently left as a maybe-still-broken
# race_key with no visibility.
n_other_na <- sum(!stale & !is.na(all$race_key) & grepl("\\|NA\\|", all$race_key, fixed = FALSE))
if (n_other_na > 0)
  say("NOTE: %s row(s) contain '|NA|' in race_key but did not match the expected repair shape -- left untouched, worth a look",
      format(n_other_na, big.mark = ","))

# ---- blank race_key where a missing round merged several races (citiusdata#18)
# The CAREER harvest builds race_key as `comp_name|discipline|round|date`, and
# ~3.4% of its rows have no `round` in the source (a per-row scrape gap -- the
# true round is not recoverable, so unlike #15 there is nothing to rebuild the
# key from). With round gone, every heat and final of one event on one date
# shares a single race_key. Where that group is bigger than one pool race can
# be, the key is a merge of several real races, and the place-conflict guard in
# form_ratings_swimming.R only catches it when the merged heats happen to repeat
# a place number (185 of 556 such groups); the other 371 carry globally
# sequential places and would be scored as one big race between athletes who
# never met.
# So blank the race_key on those rows. They stay in the corpus as individual
# marks, exactly like the Swim England ranked lists: the mark-based ability path
# (build_stores.R, predict_glasgow_pretournament.R) carries race_key without
# filtering on it, so they still count there, with no race adjustment. The
# head-to-head form ratings (form_ratings_swimming.R) drop rows with no race_key,
# so they can no longer be paired against athletes they never raced. Groups of <=10 rows are
# left alone: they cannot be told apart from a genuine single heat and blanking
# them would throw away real race evidence.
# Only career-shaped rows are considered (no competition_id, round NA, a key
# already present); meet-harvest keys are heat-level and are not touched.
MAX_ROUND_NA_FIELD <- 10L  # lanes in a pool race; larger => several races merged
rna <- all$source == "worldaquatics" & is.na(all$round) &
  is.na(all$competition_id) & !is.na(all$race_key)
if (any(rna)) {
  rna_n <- all[rna, .N, by = race_key]
  big_keys <- rna_n[N > MAX_ROUND_NA_FIELD, race_key]
  blank <- rna & all$race_key %chin% big_keys
  say("round-NA career rows: %s in %s race_key group(s); %s group(s) larger than %d rows -> blanking race_key on %s row(s)",
      format(sum(rna), big.mark = ","), format(nrow(rna_n), big.mark = ","),
      format(length(big_keys), big.mark = ","), MAX_ROUND_NA_FIELD,
      format(sum(blank), big.mark = ","))
  all[blank, race_key := NA_character_]
} else {
  # Silence here would also be what a changed source shape looks like (career
  # rows arriving with a competition_id), so say it.
  say("round-NA career rows: none found (no worldaquatics rows with round, competition_id and race_key as expected) -- nothing blanked")
}

# ---- one identity ----------------------------------------------------------
all[id2person, on = .(source, athlete_id), person_id := i.person_id]
say("person_id resolved: %.1f%% (unresolved rows keep their source id and stay\n  separate people, which is the safe failure)",
    100 * mean(!is.na(all$person_id)))
all[is.na(person_id), person_id := paste(source, athlete_id, sep = "|")]

# ---- one row per performance -----------------------------------------------
# Match on WHAT HAPPENED -- person, date, event, mark -- not on ids, because the
# whole problem is that the ids differ between feeds. Course is part of the key:
# the same swimmer can record the same time on the same day in two pools only in
# the sense that a short-course and long-course swim are different performances.
before <- nrow(all)
all[, mark_r := round(mark, 2)]
# When the same swim arrives by two routes, KEEP THE RICHEST ROW. The meet
# harvest carries competition_id, comp_start and race_key; the athlete harvest
# carries none of them. Sorting only by is_best kept whichever happened to come
# first and silently discarded the race structure.
all[, richness := (!is.na(race_key)) + (!is.na(competition_id)) +
                  (!is.na(comp_start)) + (is.na(is_best) | !is_best)]
setorder(all, person_id, date, event_id, mark_r, -richness)
all <- unique(all, by = c("person_id", "date", "event_id", "mark_r", "course"))
say("deduped: %s -> %s rows (%s duplicate performance%s removed)",
    format(before, big.mark = ","), format(nrow(all), big.mark = ","),
    format(before - nrow(all), big.mark = ","),
    if (before - nrow(all) == 1) "" else "s")
all[, c('mark_r', 'richness') := NULL]

# ---- put every mark on a long-course footing -------------------------------
# 53% of Swim England is short course, AND 100% of World Aquatics arrives with
# course = NA (mixing 25m World Cups / (25m) champs / ISL with 50m Olympics).
# clean_swimming_courses() keeps explicit feed tags authoritative, separates
# SCY and mixed-course meets, uses empirical WR-ceiling + within-swimmer LCM
# residuals for untagged competitions (so 50m World Cups in 2015/2019/2023 and
# Icelandic "ISL" meets are NOT corrupted), and applies our exact unclamped
# per-event offset (measure_course_offset.R, n >= 30; SW-100mIM has no LCM
# offset and stays unadjusted and flagged).
all[citius_events(), on = "event_id", orientation := i.orientation]
all[!is.na(mark) & mark > 0 & !is.na(orientation), perf := to_perf(mark, orientation)]
off <- setDT(readRDS(file.path(D, "course_offset.rds")))[n >= 30, .(event_id, offset)]
all <- clean_swimming_courses(all, course_offsets = off)
.sa <- attr(all, "swimming_course_audit")
say("\ncourse classification (total=%s): exp_scm=%s | name_scm=%s | emp_scm=%s (%s comps) | emp_lcm=%s | scy=%s | uncertain=%s (%s comps) | unresolved_na=%s",
    format(.sa$n_total, big.mark = ","), format(.sa$n_exp_scm, big.mark = ","),
    format(.sa$n_name_scm, big.mark = ","), format(.sa$n_emp_scm, big.mark = ","),
    format(.sa$n_emp_scm_comps, big.mark = ","), format(.sa$n_emp_lcm, big.mark = ","),
    format(.sa$n_exp_scy + .sa$n_name_scy, big.mark = ","),
    format(.sa$n_uncertain, big.mark = ","), format(.sa$n_mixed_comps, big.mark = ","),
    format(.sa$n_unresolved_na, big.mark = ","))
say("course-adjusted %s short-course row%s onto a long-course footing",
    format(.sa$n_adjusted, big.mark = ","), if (.sa$n_adjusted == 1L) "" else "s")
say("  short-course rows with no measured offset (left unadjusted, flagged): %s",
    format(.sa$n_scm_no_offset, big.mark = ","))

say("\nby source after dedupe:")
print(all[, .(rows = .N, people = uniqueN(person_id)), by = source][order(-rows)])
say("\npeople: %s | events: %s | %s..%s",
    format(uniqueN(all$person_id), big.mark = ","), uniqueN(all$event_id),
    min(all$date, na.rm = TRUE), max(all$date, na.rm = TRUE))
say("results per person: median %s, 90th pct %s",
    median(all[, .N, by = person_id]$N),
    round(quantile(all[, .N, by = person_id]$N, 0.9)))

# Emit the canonical column names the models expect, so this is a drop-in for
# the single-source history. The source's own id is kept alongside for tracing a
# row back to where it came from.
all[, source_athlete_id := athlete_id]
all[, athlete_id := person_id]
# Fall back to the meet name only where a source gives no id of its own.
all[, competition_id := as.character(competition_id)]
all[is.na(competition_id) | !nzchar(competition_id),
    competition_id := paste(source, comp_name, sep = "|")]
all[is.na(comp_start), comp_start := min(date, na.rm = TRUE), by = competition_id]

# A competition is SCOREABLE only if it has real races -- a field, a round, and
# finishing places. Ranked lists have none of those: they are one best per
# swimmer per season and can only ever be history. Marking this explicitly stops
# a downstream consumer from mistaking a ranking for a meet.
all[, scoreable := !is.na(race_key) & !is.na(round) & (is.na(is_best) | !is_best)]
say("scoreable rows (real races): %s of %s across %s competition%s",
    format(sum(all$scoreable), big.mark = ","), format(nrow(all), big.mark = ","),
    format(uniqueN(all[scoreable == TRUE]$competition_id), big.mark = ","),
    if (uniqueN(all[scoreable == TRUE]$competition_id) == 1) "" else "s")
# perf is the LONG-COURSE-equivalent performance; the raw one stays as perf_raw
# so the adjustment can be audited or undone.
all[, perf_raw := perf]
all[, perf := perf_lc]
# Races are only identifiable where a source gives whole fields. Swim England
# ranked lists have no race, so they keep NA and contribute to ability only --
# decompose_races() drops NA race_key rows, which is the correct behaviour.
say("rows carrying a race_key (whole fields, usable for race effects): %s of %s",
    format(sum(!is.na(all$race_key)), big.mark = ","),
    format(nrow(all), big.mark = ","))

# Write atomically: every arm and backtest reads this path directly, so a
# crash or interrupt mid-save must never leave a partial file where a full
# corpus used to be. Write to a sibling temp file, then rename over the
# target in ONE step -- file.rename() overwrites an existing destination file
# on this platform (verified), so there is no delete-first window in which
# neither corpus exists. And CHECK the rename: it returns FALSE on failure
# rather than erroring, and an unchecked FALSE means printing "wrote" while
# the corpus is actually the old file or missing.
atomic_write <- function(write_fn, target) {
  tmp <- paste0(target, ".tmp")
  write_fn(tmp)
  if (!file.rename(tmp, target)) {
    stop("rename of ", tmp, " over ", target,
         " failed; the new corpus is intact at the .tmp path, nothing was deleted")
  }
}
atomic_write(function(p) saveRDS(all, p), file.path(D, "swimming_corpus.rds"))
atomic_write(function(p) arrow::write_parquet(all, p),
             file.path(D, "swimming_corpus.parquet"))
say("\nwrote swimming_corpus.{rds,parquet}")
