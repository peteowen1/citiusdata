# Assemble the athletics corpus from both World Athletics routes.
#
# WHY: the model currently estimates ability from `championship_results.rds` --
# 308k performances, ~3.5 per athlete. The career sweep holds 4.98M for the same
# 85k athletes, 58 per athlete, back to 1974. Ability estimated from 3 results is
# almost entirely prior; the depth is the single largest untapped asset here.
#
# IDENTITY IS FREE, UNLIKE SWIMMING. Both routes are the same feed, so
# `athlete_id` is one namespace and no crosswalk step is needed -- 85,039 of the
# career sweep's 85,045 athletes already appear in the competition harvest.
#
# THE TRAP THIS SCRIPT EXISTS TO HANDLE: the athlete endpoint silently DROPS
# results with no valid mark (documented in citius/CLAUDE.md -- an elite pole
# vaulter's 209-result career contains zero NA marks, which cannot be true).
# Fouls, no-heights, DNF and DNS survive only on the competition route. So the
# union must record WHICH route each row came from, and `foul_rate` must be
# measured on competition rows alone. Pooled, the career rows act as a mass of
# clean denominators and drive every foul rate toward zero -- silently, since
# nothing errors and the output still looks like a rate.
#
# Usage:  Rscript scripts/build_athletics_corpus.R
VERSE <- here::here()
suppressMessages({library(citius); library(data.table)})
# `library(citius)` loads the INSTALLED build, not the source tree. On
# 2026-09-03 that was 0.1.0 against a 0.1.1 source, so the DuckDB write below
# called with_citius_db_connection() -- which did not exist in the installed
# build -- its tryCatch downgraded the failure to a warning, this script exited
# 0, and citius.duckdb silently stopped being updated. Fail before doing 12
# minutes of work against the wrong build.
.t0 <- proc.time()[["elapsed"]]
data.table::setDTthreads(min(2L, data.table::getDTthreads()))
source(here::here("citiusdata", "scripts", "_env.R"))
source(here::here("citiusdata", "scripts", "_corpus_repairs.R"))
citius_version_guard(strict = TRUE)
D <- file.path(VERSE, "citiusdata", "data")
say <- function(...) cat(sprintf(...), "\n", sep = "")

.norm_path <- function(x) sub("/+$", "", normalizePath(x, winslash = "/", mustWork = FALSE))
.out_env <- trimws(Sys.getenv("CITIUS_OUT_DIR", ""))
OUT_DIR <- if (nzchar(.out_env)) .out_env else D
.skip_duckdb <- !identical(.norm_path(OUT_DIR), .norm_path(D))
if (.skip_duckdb) {
  dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(OUT_DIR))
    stop(sprintf("Failed to create CITIUS_OUT_DIR: %s", OUT_DIR), call. = FALSE)
  say("CITIUS_OUT_DIR override active: %s (citius.duckdb update will be skipped)", OUT_DIR)
}

.peak_rss_mb <- function() {
  if (.Platform$OS.type == "windows") {
    out <- tryCatch(
      system2("powershell",
              c("-NoProfile", "-Command",
                sprintf("(Get-Process -Id %d).PeakWorkingSet64 / 1MB", Sys.getpid())),
              stdout = TRUE, stderr = FALSE),
      error = function(e) character(0)
    )
    val <- suppressWarnings(as.numeric(trimws(paste(out, collapse = ""))))
    if (length(val) == 1L && is.finite(val)) return(val)
  } else if (file.exists("/proc/self/status")) {
    ln <- grep("^VmHWM:", readLines("/proc/self/status", warn = FALSE), value = TRUE)
    if (length(ln)) {
      kb <- suppressWarnings(as.numeric(sub("^VmHWM:\\s*([0-9]+).*", "\\1", ln[1L])))
      if (is.finite(kb)) return(kb / 1024)
    }
  }
  NA_real_
}
.say_mem <- function(stage) {
  p <- .peak_rss_mb()
  if (is.finite(p)) say("  [mem] %s: peak_rss_mb=%.1f (elapsed_s=%.1f)",
                        stage, p, proc.time()[["elapsed"]] - .t0)
}

# `race_key` is on this list because the competition route's key is the ONLY
# thing that can separate one heat of a round from another -- it carries the
# race number, which competition|event|round|date cannot reproduce. Dropping it
# here is what let add_race_key() below merge every heat of a championship round
# into one pseudo-race (27.6% of races with more than one winner; see
# ../../docs/incidents/corpus-race-key-merged-heats-2026-08-14.md). The career
# route has none, and gets NA.
keep <- c("source", "athlete_id", "event_id", "discipline", "date",
          "competition_id", "comp_name", "round", "race_code", "race_key",
          "value_raw", "mark_string", "mark", "place", "is_technical",
          "wind", "indoor", "legal", "venue_country", "venue_city",
          "venue_stadium", "age", "sex", "orientation", "perf")
na_for <- list(source = NA_character_, athlete_id = NA_character_,
               event_id = NA_character_, discipline = NA_character_,
               date = as.Date(NA), competition_id = NA_character_,
               comp_name = NA_character_, round = NA_character_,
               race_code = NA_character_, race_key = NA_character_,
               value_raw = NA_real_,
               mark_string = NA_character_, mark = NA_real_, place = NA_integer_,
               is_technical = NA, wind = NA_real_, indoor = NA, legal = NA,
               venue_country = NA_character_, venue_city = NA_character_,
               venue_stadium = NA_character_, age = NA_real_, sex = NA_character_,
               orientation = NA_real_, perf = NA_real_)

# Trim and normalize each source table in place so non-`keep` columns are
# dropped immediately instead of sitting alongside a retained copy during bind.
prep_part <- function(p, pn) {
  # FABRICATING NA FOR A MISSING COLUMN IS HOW comp_name WAS LOST. The loop
  # below is legitimate -- the two routes genuinely carry different columns and
  # the union needs a common shape -- but its failure mode is indistinguishable
  # from success: a renamed or mistyped column yields a full column of NA, and
  # the result still has the right rows, the right names and the right types, so
  # nothing downstream can tell. Say out loud what is being invented, so a
  # mismatch is visible in the log instead of surviving to the deployed corpus.
  miss <- setdiff(keep, names(p))
  if (length(miss)) {
    say("  [%s] no source column for: %s -- filling with NA", pn, paste(miss, collapse = ", "))
    for (m in miss) set(p, j = m, value = na_for[[m]])
  }
  extra <- setdiff(names(p), keep)
  if (length(extra)) set(p, j = extra, value = NULL)
  setcolorder(p, keep)
  if (!is.character(p$competition_id)) {
    set(p, j = "competition_id", value = as.character(p$competition_id))
  }
  p
}

f <- file.path(D, "championship_results.rds")
comp <- setDT(readRDS(f))
comp[, source := "competition"]
# Same column-name mismatch as the career route's `competition`/`comp_name`
# below: this route calls it `sex_code`, `keep` asks for `sex`, and the na_for
# loop fabricated NA for all 4,544,586 rows -- leaving `sex` 52% populated from
# the career route alone. Verified safe to adopt before renaming: sex_code is
# 100% populated, uses the same M/W vocabulary, and agrees with the sex already
# encoded in the -M/-W event_id suffix on 100.00% of the 4,192,328 rows where
# both are known. 4,433 rows are coded X; they are left as X rather than mapped,
# so match_event() returns NA for them instead of guessing a sex.
if ("sex_code" %in% names(comp) && !"sex" %in% names(comp))
  data.table::setnames(comp, "sex_code", "sex")
n_comp_races <- uniqueN(comp$race_key)
say("competition harvest: %s rows | %s athletes | %s competitions",
    format(nrow(comp), big.mark = ","), format(uniqueN(comp$athlete_id), big.mark = ","),
    format(uniqueN(comp$competition_id), big.mark = ","))
comp <- prep_part(comp, "comp")
invisible(gc(verbose = FALSE))
.say_mem("after comp load+trim")

f <- file.path(D, "athletics_history.rds")
car <- setDT(readRDS(f))
car[, source := "career"]
# The career route calls the meet name `competition`; the competition route
# calls it `comp_name`. `keep` below asks for `comp_name`, and the na_for loop
# FABRICATES a column of NA for any name it does not find -- so this one
# mismatch silently discarded 4,978,201 meet names (100% of the career sweep)
# and left comp_name 0% populated on every row of the corpus, while
# `competition` sat there populated and unread. Rename before the union.
if ("competition" %in% names(car) && !"comp_name" %in% names(car))
  data.table::setnames(car, "competition", "comp_name")
say("career sweep:        %s rows | %s athletes | %s..%s",
    format(nrow(car), big.mark = ","), format(uniqueN(car$athlete_id), big.mark = ","),
    min(car$date, na.rm = TRUE), max(car$date, na.rm = TRUE))
car <- prep_part(car, "car")
invisible(gc(verbose = FALSE))
.say_mem("after car load+trim")

# Drain both trimmed tables column-by-column so peak RAM stays ~max(comp+car, all)
# instead of holding comp + car + all simultaneously during rbindlist().
out_cols <- vector("list", length(keep))
names(out_cols) <- keep
for (k in keep) {
  vc <- comp[[k]]
  va <- car[[k]]
  set(comp, j = k, value = NULL)
  set(car, j = k, value = NULL)
  if (!is.factor(vc) && !is.factor(va) &&
      identical(class(vc), class(va)) && identical(typeof(vc), typeof(va))) {
    out_cols[[k]] <- c(vc, va)
  } else {
    out_cols[[k]] <- rbindlist(list(list(v = vc), list(v = va)), use.names = TRUE, fill = TRUE)[[1L]]
  }
  rm(vc, va)
}
rm(comp, car)
all <- setDT(out_cols)
rm(out_cols)
invisible(gc(verbose = FALSE))
.say_mem("after bind")
say("\ncombined: %s rows", format(nrow(all), big.mark = ","))

# COVERAGE, NOT PRESENCE. comp_name was present, correctly typed and 0%
# populated for months. A schema check cannot see that; only a fill rate can.
# Print every column's fill rate and abort on any that is completely empty --
# a column nothing ever populates is either a lost join or a dead column, and
# both are worth failing the build over rather than shipping.
.fill <- vapply(all, function(v) mean(!is.na(v) & (!is.character(v) | nzchar(trimws(v)))), numeric(1))
say("\ncolumn fill rates:")
for (n in names(sort(.fill))) say("  %-16s %5.1f%%", n, 100 * .fill[[n]])
.dead <- names(.fill)[.fill == 0]
if (length(.dead))
  stop(sprintf("column(s) 100%% empty after the union: %s -- a source column was renamed, mistyped or dropped. Fix the mapping rather than shipping an empty column.",
               paste(.dead, collapse = ", ")))
rm(.fill, .dead)

# ---- one row per performance -----------------------------------------------
# Match on WHAT HAPPENED -- athlete, date, event, mark, place -- because the same
# performance genuinely arrives by both routes and counting it twice inflates
# w_total, which REDUCES shrinkage. The athletes we cover best would then be the
# least regressed to the mean, which is backwards.
#
# `place` is in the key deliberately: a heat and a final on the same day at the
# same mark are two performances, and they differ in place far more reliably than
# in round (the career route's round labels are sparser).
# ONE ID PER ATHLETE. Some WA url slugs zero-pad the numeric id ("014164603"),
# which split 6,427 athletes into two (2026-11-10, diagnostics/zero_padded_ids.R).
# Strip the padding BEFORE the dedupe, so the same performance under both forms
# collapses to one row instead of being counted twice.
.padded <- !is.na(all$athlete_id) & grepl("^0+[0-9]", all$athlete_id)
say("zero-padded athlete ids: stripping %s row%s (%s id%s)",
    format(sum(.padded), big.mark = ","), if (sum(.padded) == 1) "" else "s",
    format(uniqueN(all$athlete_id[.padded]), big.mark = ","),
    if (uniqueN(all$athlete_id[.padded]) == 1) "" else "s")
all[.padded, athlete_id := sub("^0+(?=[0-9])", "", athlete_id, perl = TRUE)]
if (any(grepl("^0[0-9]", all$athlete_id[!is.na(all$athlete_id)])))
  stop("zero-padded athlete_id left after stripping -- check the id shapes.")
rm(.padded)

# ---- recover event_ids added to citius_events() after harvest time ----------
# Rows harvested before an event joined citius_events() (3000m, Mile, 60m, 60mH,
# Half Marathon, 10km Road, Heptathlon, Pentathlon, Weight Throw, ...) still carry
# event_id = NA (and Heptathlon/Pentathlon/Weight Throw carried backwards-signed
# perf < 0). Recover BEFORE dedupe and add_race_key() so duplicates collapse and
# authoritative competition race_keys survive line ~274's NA-event_id wipe.
all <- recover_missing_event_ids(all, events_tbl = citius::citius_events())
.er <- attr(all, "event_id_recovery")
say("event_id recovery: %s rows recovered (%s perf recomputed, %s sign-flipped)",
    format(.er$n_recovered, big.mark = ","),
    format(.er$n_perf_recomputed, big.mark = ","),
    format(.er$n_perf_sign_flipped, big.mark = ","))
if (nrow(.er$by_discipline)) print(head(.er$by_discipline, 15))
rm(.er)

# ---- backfill missing race_code from exact wa_careers per-result category ---
# Never copies meet_code or meet_tier into race_code (tier-terminology.md).
# Reads only competition_ids with race_code = NA to keep peak RAM low.
.wc_path <- file.path(D, "wa_careers.parquet")
.rc_na_cids <- unique(all[is.na(race_code) & !is.na(competition_id), as.character(competition_id)])
if (length(.rc_na_cids) && file.exists(.wc_path)) {
  .wc <- setDT(arrow::read_parquet(
    .wc_path,
    col_select = c("athlete_id", "competition_id", "date", "event_id", "discipline", "mark_string", "category")
  ))
  .wc <- .wc[!is.na(competition_id) & as.character(competition_id) %chin% .rc_na_cids]
  all <- backfill_missing_race_codes(all, .wc)
  .rb <- attr(all, "race_code_backfill")
  say("race_code backfill (wa_careers): %s / %s NA rows filled (p1=%s, p2=%s, p3=%s, p4=%s; %s still NA)",
      format(.rb$n_filled_total, big.mark = ","),
      format(.rb$n_input_na, big.mark = ","),
      format(.rb$n_pass1_exact, big.mark = ","),
      format(.rb$n_pass2_ath_event, big.mark = ","),
      format(.rb$n_pass3_ath_disc, big.mark = ","),
      format(.rb$n_pass4_race_uniq, big.mark = ","),
      format(.rb$n_still_na, big.mark = ","))
  rm(.wc, .rb); invisible(gc(verbose = FALSE))
} else if (length(.rc_na_cids)) {
  say("race_code backfill skipped: wa_careers.parquet not found (%s competition_id(s) have NA race_code)",
      format(length(.rc_na_cids), big.mark = ","))
}
rm(.wc_path, .rc_na_cids)

before <- nrow(all)
all[, mark_r := round(mark, 4)]
# Keep the RICHEST row when a performance arrives twice. The competition route
# carries the round label, the venue and the no-mark; the career route carries
# neither reliably. Sorting only by source would keep whichever sorted first and
# discard the round label the context offsets depend on.
all[, richness := (!is.na(round)) + (!is.na(place)) + (!is.na(race_code)) +
                  (!is.na(venue_city)) + (source == "competition") +
                  # a row carrying the real race key outranks one without it:
                  # the key cannot be reconstructed from the columns it loses to
                  (!is.na(race_key))]
setorder(all, athlete_id, date, event_id, mark_r, -richness)
keep_idx <- which(!duplicated(all, by = c("athlete_id", "date", "event_id", "mark_r", "place")))
all[, c("mark_r", "richness") := NULL]
all <- all[keep_idx]
rm(keep_idx)
invisible(gc(verbose = FALSE))
.say_mem("after dedupe")
say("deduped: %s -> %s rows (%s duplicate performance%s removed)",
    format(before, big.mark = ","), format(nrow(all), big.mark = ","),
    format(before - nrow(all), big.mark = ","),
    if (before - nrow(all) == 1) "" else "s")

# ---- recover race groupings ------------------------------------------------
# The career route stores no race_key -- 98.8% of its rows have none -- but it
# keeps competition_id, event_id, round and date, which is exactly what
# add_race_key() needs. Rebuilding it turns a per-athlete history into whole
# (partial) fields and is what makes the depth usable for race effects rather
# than ability alone.
#
# Fields are PARTIAL: a race is recovered only for the athletes the sweep
# happened to include. That makes each race effect noisier, not biased, and
# decompose_races() already de-biases the shared-shock variance for field size.
# NEVER OVERWRITE AN AUTHORITATIVE KEY (fixed 2026-08-14).
#
# `add_race_key()` derives competition|event|round|date, which cannot separate
# the SECTIONS of a round -- and at a championship every heat of a round shares
# all four fields. So calling it on the whole table discarded the competition
# route's real key (which carries the race number) and merged every heat of a
# round into one pseudo-race.
#
# Measured on AT-800Metres-W before this fix: 27.6% of corpus races had more
# than one first place, holding 64.9% of all placed rows, the worst a single
# "final" with 361 athletes and 45 winners. On M1 meets it was 45.9% --
# these are championship heats, not obscure club sections. The competition
# harvest keyed the same event at 0.1%.
#
# This is the defect backtest_athletics.R records as fixed ("16.9% of scored
# races on more than one winner; keyed by race_key it is 0.4%"). That fix landed
# on championship_results and never reached the corpus, which is the DEPLOYED
# history -- so calibration$race, sigma_within, condition_sd and the per-athlete
# sensitivity have all been fitted on merged fields.
auth <- !is.na(all$race_key)
say("\nauthoritative race keys on input: %s of %s rows (%.1f%%)",
    format(sum(auth), big.mark = ","), format(nrow(all), big.mark = ","), 100*mean(auth))
# The first run of this fix printed "0 of 6,656,700 (NaN%)" because `race_key`
# was missing from the `keep` list above -- the preservation logic was in place
# and had nothing to preserve. Ten seconds to catch with this line, an hour
# without it.
if (!any(auth)) {
  cli::cli_abort(c(
    "x" = "No authoritative race keys survived the union.",
    "i" = "The competition route carries {.field race_key}; if none reached here,
           it is missing from the {.var keep} column list."))
}
all[, .auth_key := fifelse(auth, race_key, NA_character_)]
rm(auth)
# Pass only the 4 columns add_race_key() reads (competition_id, event_id, round,
# date) so .one_copy_dt() inside add_race_key() does not duplicate all 26 columns
# (~2 GB extra). Also omit `race_key` so add_race_key() does not warn about
# overwriting keys when its output only feeds `.derived` and the fcase below
# preserves every authoritative key.
derived <- add_race_key(all[, .(competition_id, event_id, round, date)])$race_key
all[, .derived := derived]
rm(derived)
invisible(gc(verbose = FALSE))
.say_mem("after add_race_key")
# A row with no key of its own can only adopt one when the group it belongs to
# holds exactly ONE authoritative race. Where the group holds several, the
# section it belongs to is unknowable and a guess would re-create the merge.
.g <- unique(all[!is.na(.auth_key), .(.derived, .auth_key)])
grp <- .g[, .(n_sections = .N, sole = first(.auth_key)), by = .derived]
rm(.g)
all[grp, on = ".derived", `:=`(.n_sections = i.n_sections, .sole = i.sole)]
rm(grp)
invisible(gc(verbose = FALSE))
.say_mem("after grp join")
# "One authoritative race in this bucket" is NOT the same as "the round had one
# section" -- it means one section we have authority FOR. Where a round was
# sectioned and the competition route captured only one of them (partial
# competition-route coverage is documented at ~1.6% in harvest_partial_races.R),
# an unkeyed row from the missing section would be adopted into the visible one,
# recreating the merge in miniature. Caught in review 2026-08-14.
#
# The cheap, exact test: a row may only join a race whose finishing position it
# does not already occupy. Two athletes cannot both be third. A row with no place
# cannot collide and is allowed -- it contributes to the field, not the ordering.
# Use an exact data.table key join instead of paste(.auth_key, place) so we do
# not allocate ~5.2M new strings into R's global CHARSXP cache.
.cand_idx <- which(is.na(all$.auth_key) & !is.na(all$.n_sections) &
                     all$.n_sections == 1L & !is.na(all$place))
if (length(.cand_idx)) {
  .cand <- all[.cand_idx, .(.sole, place)]
  .cand_keys <- unique(.cand$.sole)
  .taken <- unique(all[!is.na(.auth_key) & !is.na(place) & (.auth_key %chin% .cand_keys),
                       .(.sole = .auth_key, place = place)])
  .hit <- .taken[.cand, on = c(".sole", "place"), which = TRUE, nomatch = NA_integer_]
  .collide_idx <- .cand_idx[!is.na(.hit)]
  rm(.cand, .cand_keys, .taken, .hit)
} else {
  .collide_idx <- integer(0L)
}
rm(.cand_idx)
all[, .collide := FALSE]
if (length(.collide_idx)) set(all, i = .collide_idx, j = ".collide", value = TRUE)
n_collided <- length(.collide_idx)
rm(.collide_idx)
all[, race_key := fcase(
  !is.na(.auth_key),                                    .auth_key,   # keep the real one
  !is.na(.n_sections) & .n_sections == 1L & !.collide,  .sole,       # unambiguous adopt
  is.na(.n_sections),                                   .derived,    # no authority anywhere
  default = NA_character_)]                                          # cannot place it
say("  refused adoption because the place was already taken in that race: %s rows",
    format(n_collided, big.mark = ","))
n_unplaceable <- all[is.na(race_key) & !is.na(.n_sections), .N]
# Count what was ADOPTED, not what was offered -- the refusals above are a
# subset of the same condition, and reporting the gross figure would overstate
# the join by exactly the rows the collision test just rejected.
n_adopted <- all[is.na(.auth_key) & !is.na(.n_sections) & .n_sections == 1L & !.collide, .N]
say("  adopted into a single known race: %s rows", format(n_adopted, big.mark = ","))
say("  left unkeyed because the round was sectioned and the section is unknowable: %s rows",
    format(n_unplaceable, big.mark = ","))
all[, c(".derived", ".n_sections", ".sole", ".collide") := NULL]
rm(n_collided, n_adopted, n_unplaceable)
invisible(gc(verbose = FALSE))
.say_mem("after collision+adopt")
# ---- REPAIR: a race where every athlete is recorded in the same position ------
# The feed sometimes returns a whole heat with place = 1 for everyone. Ypsilanti
# 2024-02-23, women's Mile, raceId 11 raceNumber 1: seven athletes, marks 4:58.69
# through 5:04.57, all "1st" - while raceNumber 2 of the same round comes back
# perfectly numbered 1 to 8. Confirmed upstream by querying the API directly, so
# this is the source being wrong and not our parsing.
#
# In a timed race the finishing order IS the mark order, so the positions can be
# recovered by ranking. Two conditions before touching anything:
#
#   AUTHORITATIVE KEY ONLY. The API supplies raceId and raceNumber, so an
#   authoritative key proves these athletes were one race. A DERIVED key
#   (competition|event|round|date) cannot rule out several sections sharing it,
#   and ranking across sections would invent an order between athletes who never
#   met - the exact fault this corpus already suffers from elsewhere. 2,148
#   derived races look like this and are deliberately left alone; their median
#   field size is 2, which is the signature of partial section capture.
#
#   ONLY WHERE THE MARKS DIFFER. If everyone shares a place AND a mark it is a
#   genuine tie, which is routine in the vertical jumps and must not be reranked.
#
# Worth 74 rows today. It is here because it will keep catching them as the
# corpus grows, not because 74 rows matter.
.rep_dt <- all[!is.na(.auth_key) & !is.na(place) & place > 0 & !is.na(perf),
               .(race_key, place, perf_r = round(perf, 9))]
.rep <- .rep_dt[, .(n = .N, pmin = min(place), pmax = max(place),
                    mmin = min(perf_r), mmax = max(perf_r)),
                by = race_key][n > 1L & pmin == pmax & mmin < mmax, race_key]
rm(.rep_dt)
if (length(.rep)) {
  # rank within the race, best performance first. perf is oriented so higher is
  # better in every family, which is why one rule serves times and distances.
  all[race_key %chin% .rep & !is.na(perf),
      place := frank(-perf, ties.method = "min"), by = race_key]
  say("  repaired flat finishing positions in %s race(s), %s rows",
      format(length(.rep), big.mark = ","),
      format(all[race_key %chin% .rep, .N], big.mark = ","))
} else say("  no races needed a finishing-position repair")
all[, .auth_key := NULL]
rm(.rep)
all[is.na(competition_id) | is.na(event_id) | is.na(date), race_key := NA_character_]
invisible(gc(verbose = FALSE))
.say_mem("after flat repair")

# THE CHECK THAT CAUGHT THIS. One race has one winner; the sport's genuine tie
# rate is well under 1%. A high rate here means keys are merging fields again,
# and every variance estimate downstream is computed on those fields.
if ("place" %in% names(all)) {
  pl <- all[!is.na(place) & place > 0 & !is.na(race_key),
            .(race_key, is1 = as.integer(place == 1L))][, .(n1 = sum(is1)), by = race_key]
  # With `place` absent or all-NA, `pl` is empty, mean() is NaN and `if (NaN > 5)`
  # errors with "missing value where TRUE/FALSE needed" -- a stop, but an
  # unattributable one. A corpus with no placings is itself a defect, so say which.
  if (!nrow(pl)) {
    cli::cli_abort(c(
      "x" = "No placed rows with a race key, so the multi-winner check cannot run.",
      "i" = "Either {.field place} is unpopulated or every row lost its key --
             both are worse than the defect this check exists to catch."))
  }
  pct_multi <- 100 * mean(pl$n1 > 1)
  say("  races with more than one first place: %.2f%% (was 27.6%% on AT-800Metres-W before the fix)",
      pct_multi)
  if (pct_multi > 5) {
    cli::cli_abort(c(
      "x" = "{round(pct_multi, 1)}% of races have more than one winner; keys are merging fields.",
      "i" = "The sport's tie rate is under 1%. Do not publish a corpus in this state --
             decompose_races() would fit a shared shock across several real races."))
  }
  # WHICH keys merge, not just how many. The rate above is one number, and
  # "1.36%" reads as small and settled. Measured 2026-09-15, it is not evenly
  # spread: the authoritative key is
  # competition|wa_eventId|eventName|raceId|discriminator, and where WA returns
  # no raceId -- or the sentinel 0 -- the key loses components and distinct
  # races collapse onto one string. Of the 489 keys spanning more than one date,
  # 440 (90.5%) had multiple winners against the 1.36% baseline, a 66x
  # concentration, and only 33 of them carried all five components.
  #
  # Splitting by component count turns "a small average" into a named
  # population, so a regression in KEY SHAPE is visible here rather than
  # inferred later from a variance estimate that looks slightly off.
  # Chunk strsplit() so we never hold 880k+ split character vectors at once.
  n_pl <- nrow(pl)
  parts_vec <- integer(n_pl)
  chunk_sz <- 100000L
  for (s in seq.int(1L, n_pl, by = chunk_sz)) {
    e <- min(s + chunk_sz - 1L, n_pl)
    idx <- seq.int(s, e)
    parts_vec[idx] <- lengths(strsplit(pl$race_key[idx], "|", fixed = TRUE))
  }
  pl[, parts := parts_vec]
  rm(parts_vec, n_pl, chunk_sz, s, e, idx)
  say("  multi-winner rate by key shape (components in the key; 5 is complete):")
  print(pl[, .(keys = .N, multi = sum(n1 > 1),
               pct = round(100 * mean(n1 > 1), 2)), by = parts][order(parts)])
  rm(pl)
  invisible(gc(verbose = FALSE))
}
# A RACE HAPPENS ON ONE DAY. A key spanning two dates is either a mis-dated
# result or a key collision, and both are worth knowing at build time rather
# than at read time.
#
# Found 2026-08-15 by a contiguity assertion in the form engine, not here:
# `7174333|10229522||11|4` (100mH W round 1, 2023) has five rows on 2023-08-03
# and one athlete dated 2023-08-01. Exactly one key in 165,133. Harmless to any
# code that groups BY KEY, but the corpus race_key carries no date, so anything
# that assumes a race's rows are adjacent in date order would have folded 186
# unrelated races into one -- the same shape as the merged-heats defect this
# file was rewritten to prevent, and just as silent.
#
# Reported, not fatal: one stale date should not block a corpus build, and the
# engine now forces contiguity rather than trusting it. It is here so the count
# is visible and a REGRESSION would be obvious.
if ("date" %in% names(all)) {
  sp_stats <- all[!is.na(race_key) & !is.na(date),
                  .(min_d = min(date), max_d = max(date)), by = race_key]
  n_rk_unique <- all[!is.na(race_key), uniqueN(race_key)]
  sp_keys <- sp_stats[min_d < max_d, race_key]
  rm(sp_stats)
  spanning <- if (length(sp_keys)) {
    all[race_key %chin% sp_keys & !is.na(date), .(nd = uniqueN(date)), by = race_key]
  } else {
    data.table(race_key = character(), nd = integer())
  }
  rm(sp_keys)
  say("\n  race keys spanning more than one date: %s of %s (%.3f%%)",
      format(nrow(spanning), big.mark = ","),
      format(n_rk_unique, big.mark = ","),
      100 * nrow(spanning) / max(1L, n_rk_unique))
  if (nrow(spanning)) {
    ex <- utils::head(spanning[order(-nd)], 3)
    for (i in seq_len(nrow(ex)))
      say("    %s spans %d dates", ex$race_key[i], ex$nd[i])
    rm(ex)
    if (nrow(spanning) > 20L)
      cli::cli_warn(c(
        "!" = "{nrow(spanning)} race keys span more than one date.",
        "i" = "One is a stale source date; twenty is a keying fault. Check
               before trusting any per-race quantity."))
  }
  rm(spanning, n_rk_unique)
}
.say_mem("after multi+spanning")
fld <- unique(all[!is.na(race_key), .(race_key, athlete_id)])[, .(k = .N), by = race_key]
say("\nraces recovered: %s (was %s in the competition harvest alone)",
    format(nrow(fld), big.mark = ","), format(n_comp_races, big.mark = ","))
say("  singleton races: %.1f%% -- these keep c_r = 0 and contribute ability only",
    100 * mean(fld$k == 1))
say("  median field %s | races with 5+ athletes: %s",
    median(fld$k), format(sum(fld$k >= 5), big.mark = ","))
rm(fld)
.say_mem("after fld")

# ---- provenance the variance estimators need -------------------------------
# `has_nomark` marks the rows where an absent mark is INFORMATION rather than an
# absence of data. Only the competition route can say a mark was missing;
# on career rows a missing mark means the feed dropped it.
all[, nomark_observable := source == "competition"]
nm <- all[nomark_observable == TRUE, mean(is.na(mark) | !nzchar(trimws(mark_string %||% "")))]
say("\nno-mark rate on competition rows: %.2f%% (career rows cannot see these and\n  are excluded from foul_rate by `nomark_observable`)", 100 * nm)
rm(nm)

all[, scoreable := !is.na(race_key) & !is.na(place)]
say("scoreable rows: %s of %s", format(sum(all$scoreable), big.mark = ","),
    format(nrow(all), big.mark = ","))

say("\nby source after dedupe:")
print(all[, .(rows = .N, athletes = uniqueN(athlete_id)), by = source][order(-rows)])
d <- all[, .N, by = athlete_id]
say("\nathletes: %s | events: %s | results per athlete: median %s, 90th pct %s",
    format(uniqueN(all$athlete_id), big.mark = ","), uniqueN(all$event_id),
    median(d$N), round(quantile(d$N, 0.9)))
rm(d)
invisible(gc(verbose = FALSE))
.say_mem("before write")

# Write atomically: every arm and backtest reads this path directly, so a
# crash or interrupt mid-save must never leave a partial file where a full
# corpus used to be. Write to a sibling temp file, then rename over the
# target in ONE step -- file.rename() overwrites an existing destination file
# on this platform (verified), so there is no delete-first window in which
# neither corpus exists. And CHECK the rename: it returns FALSE on failure
# (lock, permissions) rather than erroring, and an unchecked FALSE here means
# printing "wrote" while the corpus is actually the old file or missing.
atomic_write <- function(write_fn, target) {
  tmp <- paste0(target, ".tmp")
  write_fn(tmp)
  if (!file.rename(tmp, target)) {
    stop("rename of ", tmp, " over ", target,
         " failed; the new corpus is intact at the .tmp path, nothing was deleted")
  }
}
atomic_write(function(p) saveRDS(all, p), file.path(OUT_DIR, "athletics_corpus.rds"))
invisible(gc(verbose = FALSE))
.say_mem("after saveRDS")
# The parquet is written WITHOUT arrow's R metadata. write_parquet() stores the
# data frame's R attributes in the footer (key `r`, copied again inside
# ARROW:schema); for this corpus that was an 85 MB footer on a 335 MB file, which
# every reader parses before it reads a single row (issue #33). The .rds above
# keeps the full object. Every reader of the parquet wraps it in setDT() /
# as.data.table(), so none needs the data.table class restored from metadata.
write_corpus_parquet <- function(p) {
  tab <- arrow::arrow_table(all)
  tab$metadata$r <- NULL
  arrow::write_parquet(tab, p)
  rm(tab)
  invisible(gc(verbose = FALSE))
  # parquet ends with <footer length: 4-byte little-endian int> "PAR1".
  con <- file(p, "rb")
  on.exit(close(con), add = TRUE)
  seek(con, -8, origin = "end")
  footer_mb <- readBin(con, "integer", n = 1L, size = 4L, endian = "little") / 1e6
  say("parquet footer: %.2f MB", footer_mb)
  if (footer_mb > 1)
    cli::cli_warn(c(
      "!" = "athletics_corpus.parquet footer is {round(footer_mb, 1)} MB; expected KB.",
      "i" = "R metadata should have been stripped above. Check what else writes into the footer."))
}
atomic_write(write_corpus_parquet, file.path(OUT_DIR, "athletics_corpus.parquet"))
.say_mem("after write_parquet")
say("\nwrote %s/athletics_corpus.{rds,parquet}", OUT_DIR)

# citius.duckdb MUST be refreshed on the same cadence as the RDS/parquet
# above, or build_stores.R (which now sources the shipping Arrow store from
# DuckDB, 2026-08-30) silently builds it from a stale corpus with no error
# anywhere in the chain. This is a full rebuild every run (mode = "replace"),
# same as the RDS/parquet writes above.
if (.skip_duckdb) {
  say("skipping citius.duckdb update (CITIUS_OUT_DIR differs from %s).", D)
} else {
  invisible(gc(verbose = FALSE))
  tryCatch({
    citius::with_citius_db_connection(function(conn) {
      citius::store_athletics_corpus(conn, all, mode = "replace")
    })
    say("citius.duckdb athletics_corpus updated to match.")
  }, error = function(e) {
    cli::cli_warn(c(
      "Failed to update citius.duckdb: {conditionMessage(e)}",
      "!" = "athletics_corpus.rds is correct; DuckDB is now BEHIND it.",
      "i" = "build_stores.R falls back to RDS when DuckDB is stale, but fix this before relying on that."
    ))
  })
}

elapsed_s <- proc.time()[["elapsed"]] - .t0
peak_rss_mb <- .peak_rss_mb()
say("build metrics: elapsed_s=%.1f | peak_rss_mb=%s | rows=%s",
    elapsed_s,
    if (is.finite(peak_rss_mb)) sprintf("%.1f", peak_rss_mb) else "NA",
    format(nrow(all), big.mark = ","))
