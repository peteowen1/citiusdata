# Harvest a competition's results from World Athletics' own results page.
#
#   CITIUS_COMP=7212925 CITIUS_MEET=budapest2026 Rscript citiusdata/scripts/harvest_wa_results.R
#
# REWRITTEN 2026-12-22. World Athletics rebuilt its site about 15 Dec 2026 and
# the GraphQL key this script used to discover is gone from it: every meet
# failed with "found no key/edge pair" (Daily harvest run 50924159930, 107 of
# 107). Results now come from citius::athletics_calendar_results(), which reads
# the rebuilt page. Checked against files staged by the old route on 6 meets
# (Budapest 439 rows, Brussels 355, and four small ones): same rows, same
# athlete ids, same marks.
#
# WHERE THE TIER COMES FROM. `race_code` (OW/GW/GL/DF/A-F) varies within a meet
# and the rebuilt page only names it in a group heading, "Diamond Discipline -
# DF", which it shows for titled event groups. For the rest it comes
# from the community mirror, whose `category` is the same field, matched on day,
# event id and group title. A meet whose tier cannot be read is an ERROR, not a
# file with a blank tier: a blank would be merged into the training data and
# the meet would never be fetched again. meet_code is NOT copied into it; the
# two differ in real meets (docs/reference/tier-terminology.md).
# CITIUS_ALLOW_NO_RACE_CODE=1 stages the results anyway (e.g. to score a meet
# on the day while the mirror is down).
#
# WHAT THE REBUILT PAGE NO LONGER SENDS, kept as empty columns: race_id,
# result_id, remark, athlete_hash, iaaf_id, has_profile, per_result_wind. The
# pre-race start list and the event summary are gone too, so the two sibling
# files (_raw_startlist, _raw_summary) are no longer written; an empty one would
# claim we asked and there was none.
#
# It writes `<meet>_raw_results.rds` in the shape `score_meet.R` and
# `_map_harvest_to_championship.R` already expect.

suppressMessages({
  # Once per session: the adapter remembers the page's request id, and
  # reloading the package for every meet of a batch would look it up again.
  if (!"citius" %in% loadedNamespaces()) devtools::load_all(here::here("citius"), quiet = TRUE)
  library(data.table)
  library(cli)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

COMP <- suppressWarnings(as.integer(Sys.getenv("CITIUS_COMP", "")))
MEET <- Sys.getenv("CITIUS_MEET", "")
ALLOW_NO_CODE <- nzchar(Sys.getenv("CITIUS_ALLOW_NO_RACE_CODE", ""))
if (is.na(COMP)) cli_abort("Set {.envvar CITIUS_COMP} to a World Athletics competition id.")
if (!nzchar(MEET)) cli_abort("Set {.envvar CITIUS_MEET} to a calendar meet_id (names the output file).")

cli_h2("Harvest")
src <- athletics_calendar_results(COMP)
# A partly read meet must not be staged: nothing downstream can tell it from a
# whole one.
if (!isTRUE(attr(src, "fetch_ok"))) {
  cli_abort("Competition {COMP}: results could not be read in full ({attr(src, 'fetch_reason') %||% 'no reason given'}).")
}
# backfill_harvest.R looks for "returned no results on days" in the log to mark
# a meet as empty rather than failed. Keep those words.
if (!nrow(src)) cli_abort("Competition {COMP} returned no results on days: any.")

blank_na <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }

# --- tier -----------------------------------------------------------------------
CODES <- c("OW", "GW", "GL", "DF", "A", "B", "C", "D", "E", "F")
HEAD_RE <- sprintf("^(.*) - (%s)$", paste(CODES, collapse = "|"))
heading <- blank_na(src$group_heading)
has_code <- !is.na(heading) & grepl(HEAD_RE, heading)
event_title  <- ifelse(has_code, sub(HEAD_RE, "\\1", heading), heading)
heading_code <- ifelse(has_code, sub(HEAD_RE, "\\2", heading), NA_character_)

# One row per (day, event, title, tier) from the mirror. A day that fails is
# reported; whether it matters is decided by the coverage check below.
mirror_codes <- function(comp, days) {
  rows <- list()
  for (d in days) {
    ev <- tryCatch(
      citius_get_json(paste0(athletics_base_url(), "/competitions/", comp, "/results?day=", d))$events,
      error = function(e) { cli_alert_warning("mirror day {d}: {conditionMessage(e)}"); NULL })
    for (e in ev) rows[[length(rows) + 1L]] <- data.table(
      day = as.integer(d), wa_event_id = as.character(e$eventId %||% NA),
      event_title = blank_na(e$eventName %||% NA), code = blank_na(e$category %||% NA))
  }
  out <- if (length(rows)) unique(rbindlist(rows)) else
    data.table(day = integer(), wa_event_id = character(), event_title = character(), code = character())
  out[!is.na(code)]
}

ids <- data.table(i = seq_len(nrow(src)), day = src$day,
                  wa_event_id = as.character(src$event_id), event_title = event_title)
mirror <- data.table()
race_code <- heading_code
if (anyNA(race_code)) {
  mirror <- mirror_codes(COMP, sort(unique(src$day[is.na(race_code)])))
  # Used only where the mirror gives ONE tier for that day, event and title;
  # two tiers means it cannot say which, and that stays blank.
  one <- mirror[, .(n = uniqueN(code), code = code[1]), by = .(day, wa_event_id, event_title)][n == 1L]
  got <- one[ids, on = .(day, wa_event_id, event_title)]$code
  race_code <- ifelse(is.na(race_code), got, race_code)
}
n_code <- sum(!is.na(race_code))
cli_alert_info("race_code: {sum(!is.na(heading_code))} row{?s} from the page heading, {n_code - sum(!is.na(heading_code))} from the mirror, {nrow(src) - n_code} unknown.")
if (n_code < nrow(src)) {
  msg <- "Competition {COMP}: no tier (race_code) for {nrow(src) - n_code} of {nrow(src)} row{?s}."
  if (!ALLOW_NO_CODE) cli_abort(c(msg,
    i = "Not staged, so the next run tries again. Set {.envvar CITIUS_ALLOW_NO_RACE_CODE}=1 to stage it without."))
  cli_alert_danger(msg)
}

# --- keys the scorer needs ------------------------------------------------------
# The page prints rounds in capitals ("SEMIFINAL - HEAT"). Everything already
# stored has "Semifinal - Heat", and some readers match it case-sensitively.
round_name <- gsub("\\b([a-z])", "\\U\\1", tolower(src$round_label), perl = TRUE)
race_number <- blank_na(src$heat_number)
race_number[is.na(race_number)] <- "0"    # what the old route sent for a single race

# Events whose wind is measured. The old feed flagged these itself; the merge
# uses the flag to tell "a batch of marathons" from "the wind column broke", so
# it must not be derived from whether a wind arrived.
WINDY <- "^(60|100|150|200) Metres|^(60|100|110)(m| Metres) Hurdles|^Long Jump|^Triple Jump|^Decathlon|^Heptathlon"

# For an athlete known only by birth YEAR the page sends 1 January, with nothing
# to say so (102 of 549 athletes on six meets, 2026-12-22; the old route sent
# "1992" for them, which the mapper left blank). A made-up birthday would give a
# wrong age, so 1 January is treated as year-only. That also blanks the few
# really born that day (4 of the 549); birth_date_raw keeps what was sent.
jan1 <- format(src$birthdate, "%m-%d") %in% "01-01"

res <- data.table(
  comp_name = src$comp_name, comp_venue = src$venue,
  comp_start = as.character(src$comp_start), comp_end = as.character(src$comp_end),
  comp_daterange = NA_character_, meet_code = blank_na(Sys.getenv("CITIUS_MEET_CODE", "")),
  day = src$day, event_title = event_title, race_code = race_code,
  event = src$discipline_name, wa_event_id = as.character(src$event_id),
  gender = src$sex_code, is_relay = src$is_relay,
  per_result_wind = NA, with_wind = grepl(WINDY, src$event_name),
  round = round_name, race_id = NA_character_, race_number = race_number,
  date = as.character(src$race_date), day_date = as.character(src$race_date),
  race_wind = src$unit_wind, result_id = NA_character_, remark = NA_character_,
  mark_string = src$mark, nationality = src$nationality, place_raw = src$place,
  points = src$points, qualified = src$qualified %in% c("Q", "q", "qR", "qJ", "qD"),
  qualified_code = src$qualified, records = src$records,
  # Holds the race's wind on the track and the athlete's own in the jumps. The
  # old route left track wind in race_wind only, so every sprint it staged was
  # marked wind-legal by the mapper.
  wind = suppressWarnings(as.numeric(src$wind)),
  athlete_hash = NA_character_, athlete_name = src$athlete_name,
  url_slug = sub("/+$", "", sub("^.*/athletes/", "", src$athlete_url)),
  birth_date = fifelse(jan1, NA_character_, as.character(src$birthdate)),
  birth_date_raw = as.character(src$birthdate), birth_date_jan1 = jan1, birth_year = src$birth_year,
  iaaf_id = NA_character_, has_profile = NA, relay_members = src$relay_members,
  result_numeric = src$result_numeric, race_ref = src$race_ref,
  athlete_id = as.character(src$athlete_id),
  place = suppressWarnings(as.integer(sub("\\.$", "", src$place)))
)

# `event_id` MUST be the registry id ("AT-400Metres-M"), not WA's numeric event
# id, because that is what the prediction cards are keyed on.
res[, discipline := sub("^(Men's|Women's|Mixed) ", "", event)]
res[, event_id := match_event(discipline, gender)]
# Day and title are in the key because the old one (event, round, number) put
# Brussels 2026's Diamond League, U18 and promotional men's 100m in one "race".
# The title is without its tier: one race can be split over a DF and a GW
# heading and must stay one race. If the page lists two races that still look
# the same, its own race reference separates them.
res[, race_key := paste(COMP, wa_event_id, round, race_number, day, fcoalesce(event_title, ""), sep = "|")]
res[, .n := uniqueN(race_ref), by = .(race_key, race_code)]
res[, .n := max(.n), by = race_key]
res[.n > 1L, race_key := paste(race_key, race_ref, sep = "|")]
res[, .n := NULL]
res[, competition_id := COMP]

res[, mark := parse_mark(mark_string)]
placed <- res[!is.na(place)]
parse_rate <- if (nrow(placed)) mean(!is.na(placed$mark)) else 1
cli_alert_info("mark parsed for {round(100 * parse_rate)}% of {nrow(placed)} placed row{?s}.")
if (parse_rate < 0.95) {
  cli_alert_danger("Under 95% of placed marks parsed - do not publish this without looking:")
  print(head(placed[is.na(mark), .(event, round, athlete_name, mark_string)], 10))
}

unmapped <- res[is.na(event_id), .N, by = .(event, gender)]
if (nrow(unmapped)) {
  cli_alert_warning("{nrow(unmapped)} event{?s} did not map to a registry id:")
  print(unmapped)
}

indiv <- res[!(is_relay %in% TRUE)]    # relay teams never carry an athlete id
n_id <- sum(!is.na(indiv$athlete_id))
cli_alert_info("{nrow(res)} row{?s}, {uniqueN(res$event)} event{?s}, {uniqueN(res$race_key)} race{?s}, day{?s} {.val {sort(unique(res$day))}}.")
cli_alert_info("Athlete id present for {n_id} of {nrow(indiv)} individual row{?s}.")
if (n_id < 0.9 * nrow(indiv)) {
  cli_alert_danger("Under 90% of individual rows have an athlete id - the page has changed.")
}
print(res[, .N, by = round][order(-N)])

out <- here::here("citiusdata", "data", paste0(MEET, "_raw_results.rds"))

# harvest_meets_batch.R treats a meet as DONE once this file exists, so it must
# never be half-written: write to a temp name, then rename into place.
save_rds_atomic <- function(x, f) {
  tmp <- paste0(f, ".tmp")
  saveRDS(x, tmp)
  if (!file.rename(tmp, f)) {
    unlink(f)
    if (!file.rename(tmp, f)) stop("could not move ", tmp, " into place")
  }
  invisible(f)
}
save_rds_atomic(res, out)
cli_alert_success("Wrote {.file {basename(out)}} ({nrow(res)} rows).")
cli_alert_info("Score it: {.code CITIUS_MEET={MEET} CITIUS_RESULTS_CACHE={out} Rscript citiusdata/scripts/score_meet.R}")
