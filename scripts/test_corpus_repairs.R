# Unit & regression tests for scripts/_corpus_repairs.R (citius#55 audit).
# Run: Rscript scripts/test_corpus_repairs.R   (stops on first failure)
.self_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
script_dir <- if (length(.self_arg)) {
  dirname(normalizePath(sub("^--file=", "", .self_arg[1L]), winslash = "/", mustWork = TRUE))
} else if (file.exists("scripts/_corpus_repairs.R")) {
  normalizePath("scripts", winslash = "/", mustWork = TRUE)
} else if (requireNamespace("here", quietly = TRUE) &&
           file.exists(here::here("citiusdata", "scripts", "_corpus_repairs.R"))) {
  here::here("citiusdata", "scripts")
} else {
  stop("Cannot locate scripts/_corpus_repairs.R", call. = FALSE)
}
.citius_src <- normalizePath(file.path(script_dir, "..", "..", "citius"), winslash = "/", mustWork = FALSE)

suppressMessages({
  if (!"citius" %in% loadedNamespaces()) {
    if (dir.exists(.citius_src)) {
      devtools::load_all(.citius_src, quiet = TRUE)
    } else {
      library(citius)
    }
  }
  library(data.table)
})
source(file.path(script_dir, "_corpus_repairs.R"))

# ---------------------------------------------------------------------------
# 1. recover_missing_event_ids()
# ---------------------------------------------------------------------------
ath_test <- data.table(
  athlete_id   = c("14653717", "14413305", "14700830", "1", "2", "3", "4"),
  event_id     = c(NA_character_, NA_character_, NA_character_, NA_character_,
                   NA_character_, "AT-1500Metres-W", NA_character_),
  discipline   = c("3000 Metres", "Mile", "Heptathlon", "Weight Throw",
                   "4x100 Metres Relay", "1500 Metres", "3000 Metres"),
  sex          = c("M", "W", "M", "W", "M", "W", "X"),
  mark         = c(437.55, 247.64, 6500, 24.50, 38.50, 229.11, 500.0),
  orientation  = c(NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, -1, NA_real_),
  is_technical = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
  # Simulate backwards-signed perf on Heptathlon/Weight Throw from legacy mapper
  perf         = c(-log(437.55), -log(247.64), -log(6500), -log(24.50),
                   -log(38.50), -log(229.11), -log(500.0)),
  race_key     = c("7202834|10229608|10", "7154214|10229517|10", "1|2|3",
                   "4|5|6", "7|8|9", "keep|me", "x|y|z")
)

res_ev <- recover_missing_event_ids(copy(ath_test))
er <- attr(res_ev, "event_id_recovery")
stopifnot(
  identical(res_ev$event_id, c("AT-3000Metres-M", "AT-Mile-W", "AT-Heptathlon-M",
                               "AT-WeightThrow-W", NA_character_, "AT-1500Metres-W", NA_character_)),
  er$n_recovered == 4L,
  er$n_perf_sign_flipped == 2L,
  # Time events remain negative log-perf; points/metres events flip to positive!
  abs(res_ev$perf[1] - (-log(437.55))) < 1e-12,
  abs(res_ev$perf[2] - (-log(247.64))) < 1e-12,
  res_ev$perf[3] > 0 && abs(res_ev$perf[3] - log(6500)) < 1e-12,
  res_ev$perf[4] > 0 && abs(res_ev$perf[4] - log(24.50)) < 1e-12,
  res_ev$orientation[3] == 1 && res_ev$orientation[4] == 1,
  res_ev$is_technical[4] == TRUE && res_ev$is_technical[3] == FALSE,
  # Untouched rows preserved verbatim
  res_ev$event_id[6] == "AT-1500Metres-W" && abs(res_ev$perf[6] - (-log(229.11))) < 1e-12,
  # Relays & sex=X stay NA (never guessed)
  is.na(res_ev$event_id[5]) && is.na(res_ev$event_id[7]),
  # Authoritative race_keys untouched
  res_ev$race_key[1] == "7202834|10229608|10",
  res_ev$race_key[2] == "7154214|10229517|10"
)
# Idempotent on rerun
res_ev2 <- recover_missing_event_ids(copy(res_ev))
stopifnot(attr(res_ev2, "event_id_recovery")$n_recovered == 0L,
          identical(res_ev2$event_id, res_ev$event_id),
          identical(res_ev2$perf, res_ev$perf))

# ---------------------------------------------------------------------------
# 2. backfill_missing_race_codes()
# ---------------------------------------------------------------------------
dt_rc <- data.table(
  athlete_id     = c("014413305", "14654918", "14000001", "14000002", "14000003", "14000004"),
  competition_id = c("7155407",   "7155407",  "7155407",  "7155407",  "7155407",  "9999999"),
  date           = as.Date("2023-06-09"),
  event_id       = c("AT-5000Metres-W", "AT-5000Metres-W", "AT-100Metres-M",
                     "AT-100Metres-M", "AT-5000Metres-W", "AT-100Metres-M"),
  discipline     = c("Women's 5000 Metres", "Women's 5000 Metres", "Men's 100 Metres",
                     "Men's 100 Metres", "Women's 5000 Metres", "Men's 100 Metres"),
  mark_string    = c("14:05.20", "14:07.94", "9.99", "10.05", "14:20.00", "10.10"),
  race_code      = c(NA_character_, NA_character_, NA_character_, NA_character_, "OW", NA_character_)
)
wa_rc <- data.table(
  athlete_id     = c("14413305", "14000099", "14000088"),
  competition_id = c("7155407",  "7155407",  "7155407"),
  date           = as.Date("2023-06-09"),
  event_id       = c("AT-5000Metres-W", "AT-100Metres-M", "AT-100Metres-M"),
  discipline     = c("5000 Metres", "100 Metres", "100 Metres"),
  mark_string    = c("14:05.20", "10.12", "10.20"),
  category       = c("GW", "GW", "F")   # ambiguous 100m M (GW & F) must NOT fill!
)
res_rc <- backfill_missing_race_codes(copy(dt_rc), wa_rc)
rb <- attr(res_rc, "race_code_backfill")
stopifnot(
  # Leading-zero athlete_id matches pass 1 exact (Kipyegon -> GW)
  res_rc$race_code[1] == "GW",
  # Non-career athlete in unanimous race gets pass 4 GW
  res_rc$race_code[2] == "GW",
  # Ambiguous race (GW & F in same comp/date/event) stays NA
  is.na(res_rc$race_code[3]) && is.na(res_rc$race_code[4]),
  # Existing non-NA race_code ("OW") is NEVER overwritten
  res_rc$race_code[5] == "OW",
  # Unmatched competition stays NA (never guessed)
  is.na(res_rc$race_code[6]),
  rb$n_pass1_exact == 1L && rb$n_pass4_race_uniq == 1L && rb$n_filled_total == 2L
)

# ---------------------------------------------------------------------------
# 3. clean_swimming_courses()
# ---------------------------------------------------------------------------
sw_co <- data.table(
  event_id = c("SW-100mFreestyle-M", "SW-50mButterfly-W"),
  offset   = c(0.03062477, 0.01110621) # 50mFly-W MUST NOT be clamped to 0.018!
)
# Build a synthetic dataset with:
#   - 6 verified LCM swimmers establishing baseline & ceiling (-log(47.00) = -3.8501)
#   - Swim England explicit LCM meet whose name contains "SC" (must stay LCM!)
#   - World Cup 2023 50m LCM (med_diff ~ 0, no over-WR -> must stay LCM!)
#   - World Cup 2025 25m SCM (med_diff ~ +0.035, over-WR -> must convert!)
#   - Icelandic "IM50 The ISL Championship" (50m LCM -> must stay LCM!)
#   - Explicit (25m) untagged WA meet -> must convert!
#   - NCAA Dual Meet (SCY) -> must be tagged SCY and NOT shifted by 25m offset!
#   - Mixed-course Grand Prix (1 over-WR, 6 swimmers median ~0.000) -> UNCERTAIN, unshifted!
#   - SW-50mButterfly-W explicit SCM -> shifted by EXACT 0.01110621 (not 0.018)!
base_aids <- paste0("A", 1:6)
sw_lcm_ref <- data.table(
  source = "swimengland", athlete_id = base_aids,
  event_id = "SW-100mFreestyle-M", course = "LCM",
  competition_id = "SE_LCM_1",
  comp_name = "Guildford City SC L3 Summer Open Meet", # contains "SC"!
  perf = -log(c(47.0, 48.0, 49.0, 50.0, 51.0, 52.0))
)
sw_wc23 <- data.table(
  source = "worldaquatics", athlete_id = base_aids,
  event_id = "SW-100mFreestyle-M", course = NA_character_,
  competition_id = "WA_WC23",
  comp_name = "World Aquatics Swimming World Cup 2023 - Berlin",
  perf = -log(c(47.2, 48.2, 49.1, 50.3, 51.2, 52.1)) # ~50m LCM
)
sw_wc25 <- data.table(
  source = "worldaquatics", athlete_id = base_aids,
  event_id = "SW-100mFreestyle-M", course = NA_character_,
  competition_id = "WA_WC25",
  comp_name = "World Aquatics Swimming World Cup 2025",
  perf = -log(c(45.5, 46.5, 47.4, 48.4, 49.3, 50.3)) # ~3.3% faster SCM
)
sw_isl <- data.table(
  source = "worldaquatics", athlete_id = base_aids,
  event_id = "SW-100mFreestyle-M", course = NA_character_,
  competition_id = "WA_ISL",
  comp_name = "IM50 The ISL Championship",
  perf = -log(c(47.4, 48.3, 49.2, 50.1, 51.1, 52.0))
)
sw_25m <- data.table(
  source = "worldaquatics", athlete_id = "A1",
  event_id = "SW-100mFreestyle-M", course = NA_character_,
  competition_id = "WA_25M",
  comp_name = "World Aquatics Swimming Championships (25m)",
  perf = -log(46.0)
)
sw_ncaa <- data.table(
  source = "worldaquatics", athlete_id = "A1",
  event_id = "SW-100mFreestyle-M", course = NA_character_,
  competition_id = "WA_NCAA",
  comp_name = "NCAA Dual Meet 2024",
  perf = -log(41.0)
)
sw_mix <- data.table(
  source = "worldaquatics", athlete_id = base_aids,
  event_id = "SW-100mFreestyle-M", course = NA_character_,
  competition_id = "WA_MIX",
  comp_name = "Open Arena Grand Prix",
  perf = -log(c(45.0, 48.5, 49.5, 50.5, 51.5, 52.5)) # 1 fast outlier, med ~ -0.01
)
sw_fly <- data.table(
  source = "swimengland", athlete_id = "A7",
  event_id = "SW-50mButterfly-W", course = "SCM",
  competition_id = "SE_SCM_FLY",
  comp_name = "National Winter Meet",
  perf = -log(26.0)
)
sw_im100 <- data.table(
  source = "worldaquatics", athlete_id = "A7",
  event_id = "SW-100mIndividualMedley-W", course = NA_character_,
  competition_id = "WA_25M",
  comp_name = "World Aquatics Swimming Championships (25m)",
  perf = -log(56.0)
)
sw_all <- rbindlist(list(sw_lcm_ref, sw_wc23, sw_wc25, sw_isl, sw_25m, sw_ncaa, sw_mix, sw_fly, sw_im100))
sw_out <- clean_swimming_courses(copy(sw_all), course_offsets = sw_co)

# Assertions
stopifnot(
  # Explicit SE LCM with "SC" in club name stays LCM & unadjusted
  all(sw_out[competition_id == "SE_LCM_1", course_inferred == "LCM" & !course_adjusted]),
  # 2023 World Cup (50m LCM) stays LCM & unadjusted
  all(sw_out[competition_id == "WA_WC23", course_inferred == "LCM" & !course_adjusted]),
  # 2025 World Cup (25m SCM) is detected & adjusted by exact offset
  all(sw_out[competition_id == "WA_WC25", course_inferred == "SCM" & course_adjusted]),
  all(abs(sw_out[competition_id == "WA_WC25", (perf - perf_lc) - 0.03062477]) < 1e-12),
  # Icelandic ISL 50m stays LCM & unadjusted
  all(sw_out[competition_id == "WA_ISL", course_inferred == "LCM" & !course_adjusted]),
  # Explicit (25m) world champs converted
  sw_out[competition_id == "WA_25M" & event_id == "SW-100mFreestyle-M",
         course_inferred == "SCM" & course_adjusted],
  # NCAA flagged SCY and NOT converted with 25m offset
  sw_out[competition_id == "WA_NCAA", course_inferred == "SCY" & is_scy & !course_adjusted],
  # Mixed meet flagged UNCERTAIN and NOT blindly shifted
  all(sw_out[competition_id == "WA_MIX", course_inferred == "UNCERTAIN" & !course_adjusted]),
  # 50m Fly W uses EXACT unclamped 0.01110621 (NOT 0.018!)
  sw_out[competition_id == "SE_SCM_FLY", course_adjusted & abs((perf - perf_lc) - 0.01110621) < 1e-12],
  # 100m IM (no measured LCM offset) flagged SCM but left unadjusted
  sw_out[event_id == "SW-100mIndividualMedley-W", course_inferred == "SCM" & !course_adjusted],
  # Zero duplicate rows introduced
  nrow(sw_out) == nrow(sw_all)
)

# ---------------------------------------------------------------------------
# 4. build_athletics_corpus.R parse, memory-copy regression & footgun checks
# ---------------------------------------------------------------------------
build_path <- file.path(script_dir, "build_athletics_corpus.R")
stopifnot(file.exists(build_path))
invisible(parse(build_path))

build_lines <- readLines(build_path, warn = FALSE)
code_lines <- build_lines[!grepl("^[[:space:]]*#", build_lines)]

# Memory-copy regression guards (zero retained duplicate full-table copies)
stopifnot(
  !any(grepl("parts\\s*<-\\s*list\\(\\)", code_lines)),
  !any(grepl("parts\\$", code_lines)),
  !any(grepl("add_race_key\\s*\\(\\s*all\\s*\\[\\s*,\\s*!c\\(", code_lines)),
  !any(grepl("ks\\s*<-\\s*copy\\(\\s*pl\\s*\\)", code_lines)),
  !any(grepl("unique\\(\\s*paste\\(\\s*\\.auth_key", code_lines)),
  !any(grepl("uniqueN\\(\\s*comp\\$race_key\\s*\\)", code_lines[-seq_len(min(which(grepl("rm\\(comp, car\\)", code_lines))))])),
  any(grepl("rm\\(comp, car\\)", code_lines)),
  any(grepl("setDTthreads", code_lines)),
  any(grepl("CITIUS_OUT_DIR", code_lines)),
  any(grepl("peak_rss_mb", code_lines)),
  any(grepl("elapsed_s", code_lines))
)

# Narrow add_race_key() input equivalence & collision-index join equivalence
rk_test <- data.table(
  competition_id = c("1", "1", "1", "2", "3", "3"),
  event_id       = c("AT-100Metres-M", "AT-100Metres-M", "AT-100Metres-M",
                     "AT-100Metres-M", "AT-200Metres-M", "AT-200Metres-M"),
  round          = c("H", "H", "H", "F", "F", "F"),
  date           = as.Date(c("2024-08-01", "2024-08-01", "2024-08-01",
                             "2024-08-02", "2024-08-03", "2024-08-03")),
  place          = c(1L, 1L, NA_integer_, 2L, 1L, 2L),
  race_key       = c("1|ev|1|1", NA_character_, NA_character_, "2|ev|1|1",
                     NA_character_, NA_character_),
  extra_col      = letters[seq_len(6L)]
)
rk_test[, .auth_key := race_key]
rk_wide <- citius::add_race_key(rk_test[, !c(".auth_key", "race_key")])$race_key
rk_thin <- citius::add_race_key(rk_test[, .(competition_id, event_id, round, date)])$race_key
stopifnot(identical(rk_wide, rk_thin))

rk_test[, .derived := rk_thin]
rk_grp <- rk_test[!is.na(.auth_key), .(n_sections = uniqueN(.auth_key), sole = .auth_key[1L]), by = .derived]
rk_test[rk_grp, on = ".derived", `:=`(.n_sections = i.n_sections, .sole = i.sole)]
.taken_t <- rk_test[!is.na(.auth_key) & !is.na(place), unique(paste(.auth_key, place))]
rk_test[, .cand := fifelse(is.na(.auth_key) & !is.na(.n_sections) & .n_sections == 1L & !is.na(place),
                           paste(.sole, place), NA_character_)]
old_col <- !is.na(rk_test$.cand) & rk_test$.cand %chin% .taken_t
.cidx <- which(is.na(rk_test$.auth_key) & !is.na(rk_test$.n_sections) &
                 rk_test$.n_sections == 1L & !is.na(rk_test$place))
.cand_dt <- rk_test[.cidx, .(.sole, place)]
.taken_dt <- unique(rk_test[!is.na(.auth_key) & !is.na(place) & (.auth_key %chin% unique(.cand_dt$.sole)),
                            .(.sole = .auth_key, place = place)])
.hit <- .taken_dt[.cand_dt, on = c(".sole", "place"), which = TRUE, nomatch = NA_integer_]
.col_idx <- .cidx[!is.na(.hit)]
new_col <- rep(FALSE, nrow(rk_test))
if (length(.col_idx)) new_col[.col_idx] <- TRUE
stopifnot(identical(old_col, new_col), identical(new_col, c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE)))

# CI footgun regex scan (mirrors .github/workflows/check-scripts.yml)
footgun_res <- c(
  "[[]1:[A-Za-z0-9]",
  "na[.]rm[[:space:]]*=[[:space:]]*TRUE[^)]*[)][[:space:]]*==[[:space:]]*0",
  "max[(][^)]*[)][[:space:]]*<=?",
  "uniqueN[(][^)]*[)][[:space:]]*==[[:space:]]*0"
)
for (fchk in c(build_path, file.path(script_dir, "_corpus_repairs.R"),
               file.path(script_dir, "test_corpus_repairs.R"))) {
  invisible(parse(fchk))
  cl <- readLines(fchk, warn = FALSE)
  cl <- cl[!grepl("^[[:space:]]*#", cl)]
  # Skip the regex literals themselves when self-scanning test_corpus_repairs.R
  if (basename(fchk) == "test_corpus_repairs.R") {
    cl <- cl[!grepl("footgun_res|\"\\[\\[\\]1:|\"na\\[\\.\\]rm|\"max\\[\\(|\"uniqueN\\[\\(", cl)]
  }
  for (re in footgun_res) {
    hits <- grep(re, cl, value = TRUE)
    if (length(hits)) {
      stop(sprintf("CI footgun pattern '%s' hit in %s: %s",
                   re, basename(fchk), paste(hits, collapse = " | ")), call. = FALSE)
    }
  }
}

cat("_corpus_repairs.R: all unit & regression checks passed\n")
