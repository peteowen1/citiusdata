# eval_v7_swimming_panel.R
# Clean, deterministic OOS fixed-panel evaluation for Swimming (swimming_corpus_store)
# bringing Swimming onto parity with Athletics:
#   - Evaluates Gold/Medal Brier & LogLoss, pairwise H2H LogLoss/Brier via prob_h2h(),
#     Marks MAE, and PIT 50%/90% coverage across 16 Olympic swimming events.
#   - Tests our new citius::apply_peaking_velocity() + form_sd on Swimming!

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

pkg_root <- "C:/dev/citiusverse/citius"
data_dir <- "C:/dev/citiusverse/citiusdata/data"
devtools::load_all(pkg_root, quiet = TRUE)

say <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), sprintf(...), "\n", sep = "")

# Load latest swimming calibration bundle if present
sw_cals <- sort(list.files(data_dir, pattern = "calibration.*swim.*\\.rds$", full.names = TRUE, ignore.case = TRUE))
cal_sw <- if (length(sw_cals) > 0L) {
  say("Swimming calibration: %s", basename(tail(sw_cals, 1)))
  readRDS(tail(sw_cals, 1))
} else {
  say("No swimming-specific calibration RDS found; using uncalibrated estimate_ability / simulate_event defaults.")
  NULL
}

store <- file.path(data_dir, "swimming_corpus_store")
ds_names <- names(arrow::open_dataset(store))
want_cols <- intersect(c("athlete_id", "event_id", "date", "perf", "mark", "age", "round",
                         "meet_tier", "competition_id", "race_key", "race_code", "course"), ds_names)

sw_events <- c(
  "SW-100mFreestyle-M", "SW-100mFreestyle-W",
  "SW-200mFreestyle-M", "SW-200mFreestyle-W",
  "SW-400mFreestyle-M", "SW-400mFreestyle-W",
  "SW-100mBackstroke-M", "SW-100mBackstroke-W",
  "SW-100mBreaststroke-M", "SW-100mBreaststroke-W",
  "SW-100mButterfly-M", "SW-100mButterfly-W",
  "SW-200mIndividualMedley-M", "SW-200mIndividualMedley-W",
  "SW-1500mFreestyle-M", "SW-1500mFreestyle-W"
)
ev_dirs <- basename(list.dirs(store, recursive = FALSE))
all_ev <- sub("^event_id=", "", grep("^event_id=", ev_dirs, value = TRUE))
sw_events <- intersect(sw_events, all_ev)

say("Loading %d Olympic swimming events from swimming_corpus_store...", length(sw_events))
x <- as.data.table(read_results_store(store, events = sw_events,
                                      from = as.Date("2015-01-01"), to = as.Date("2026-12-31"),
                                      columns = want_cols))
x <- flag_implausible(x)
x <- x[!is.na(perf) & !is.na(date)]
if ("course" %in% names(x)) {
  # Restrict to long-course (50m LCM) Olympic pool events if course column exists
  lcm <- x[toupper(as.character(course)) %in% c("LCM", "50M", "LONG", "L")]
  if (nrow(lcm) > 5000L) x <- lcm
}
x[, `:=`(athlete_id = as.character(athlete_id), date = as.Date(date))]

# Fixed 2024-2026 finals panel (up to 4 major finals per event -> ~64 finals)
test_pool <- x[date >= as.Date("2024-01-01") & !is.na(race_key)]
if ("meet_tier" %in% names(test_pool)) {
  top_t <- test_pool[meet_tier %in% c("M1", "T1", "T2")]
  if (nrow(top_t) > 500L) test_pool <- top_t
}
if ("round" %in% names(test_pool)) {
  is_fin <- grepl("final", tolower(as.character(test_pool$round))) & !grepl("semi|quarter", tolower(as.character(test_pool$round)))
  if (sum(is_fin) > 400L) test_pool <- test_pool[is_fin]
}
test_pool[, n_field := .N, by = race_key]
test_pool <- test_pool[n_field >= 6L & n_field <= 12L]
race_meta <- unique(test_pool[, .(race_key, event_id, date, n_field)])
setorder(race_meta, event_id, date, race_key)
race_meta <- race_meta[, head(.SD, 4L), by = event_id]
say("Fixed deterministic Swimming panel: %d finals across %d events (%s to %s)",
    nrow(race_meta), uniqueN(race_meta$event_id), min(race_meta$date), max(race_meta$date))

x_by_ev <- split(x, x$event_id)

# Precompute base as-of abilities ONCE per race
t0 <- proc.time()[[3]]
base_ab <- vector("list", nrow(race_meta))
for (i in seq_len(nrow(race_meta))) {
  rm <- race_meta[i]
  ev_dt <- x_by_ev[[rm$event_id]]
  hist_ev <- ev_dt[date < rm$date & date >= (rm$date - 365L * 8L)]
  if (nrow(hist_ev) < 100L) next
  ab <- tryCatch(estimate_ability(hist_ev, as_of = rm$date, calibration = cal_sw, min_results = 1L),
                 error = function(e) NULL)
  if (!is.null(ab) && nrow(ab) > 0L) base_ab[[i]] <- ab
}
say("Fitted %d swimming as-of abilities in %.1fs", sum(!vapply(base_ab, is.null, logical(1L))), proc.time()[[3]] - t0)

eval_sw_arm <- function(arm_name, form_sd = 0.0, peak_beta = 0.0, peak_win = 45L, sigma_mult = 1.0) {
  cal_use <- cal_sw
  if (!is.null(cal_use)) cal_use$form_sd <- form_sd
  rows <- vector("list", nrow(race_meta))
  h2h_rows <- vector("list", nrow(race_meta))

  for (i in seq_len(nrow(race_meta))) {
    ab <- base_ab[[i]]
    if (is.null(ab)) next
    rm <- race_meta[i]
    rk <- rm$race_key; ev_id <- rm$event_id; r_date <- rm$date
    entrants <- unique(test_pool[race_key == rk], by = "athlete_id")

    ab_e <- copy(ab[athlete_id %in% entrants$athlete_id])
    if (nrow(ab_e) < 5L) next
    ent_m <- entrants[athlete_id %in% ab_e$athlete_id]
    ent_m[, actual_rank := frank(-perf, ties.method = "min")]
    ab_e <- merge(ab_e, ent_m[, .(athlete_id, actual_perf = perf, actual_rank)], by = "athlete_id")
    if (nrow(ab_e) < 5L) next

    ab_e <- tryCatch(condition_prior(ab_e, weight = 0.5), error = function(e) ab_e)

    if (peak_beta != 0.0) {
      ab_e <- apply_peaking_velocity(ab_e, x_by_ev[[ev_id]], as_of = r_date,
                                     window_days = peak_win, lookback_days = 365L,
                                     pseudo_n = 3.0, beta = peak_beta)
    }
    if (sigma_mult != 1.0) {
      ab_e[, sigma := sigma * sigma_mult]
      if ("sigma_marks" %in% names(ab_e)) ab_e[, sigma_marks := sigma_marks * sigma_mult]
    }

    sim <- tryCatch(
      simulate_event(ab_e, n_sims = 4000L, calibration = cal_use,
                     form_sd = if (is.null(cal_use)) form_sd else NULL, seed = 2000L + i),
      error = function(e) NULL
    )
    if (is.null(sim)) next

    mp <- medal_probs(sim)
    m <- merge(mp, ab_e[, .(athlete_id, ability, actual_perf, actual_rank)], by = "athlete_id")
    m[, `:=`(
      race_key = rk, event_id = ev_id, n_field = nrow(m),
      won_gold = as.integer(actual_rank == 1L), won_medal = as.integer(actual_rank <= 3L),
      pit = vapply(seq_len(nrow(m)), function(k) mean(sim$perf[, m$athlete_id[k]] <= m$actual_perf[k]), numeric(1L))
    )]
    rows[[i]] <- m

    h2h <- prob_h2h(sim, format = "long")
    rk_map <- stats::setNames(m$actual_rank, m$athlete_id)
    h2h[, `:=`(ra = rk_map[athlete_a], rb = rk_map[athlete_b])]
    h2h <- h2h[!is.na(ra) & !is.na(rb) & ra != rb]
    h2h[, y_ab := as.integer(ra < rb)]
    h2h_rows[[i]] <- h2h
  }

  dt <- rbindlist(rows, fill = TRUE)
  h2 <- rbindlist(h2h_rows, fill = TRUE)
  clip <- function(p) pmin(1 - 1e-6, pmax(1e-6, p))
  cat(sprintf(
    "%-26s (n_fin=%2d, h2h=%4d) | GoldBr=%.5f GoldLL=%.5f MedBr=%.5f | H2H_LL=%.5f H2H_Br=%.5f | MAE=%.5f | PIT=%.1f%%/%.1f%%\n",
    arm_name, uniqueN(dt$race_key), nrow(h2),
    mean((dt$won_gold - dt$p_gold)^2),
    -mean(dt$won_gold * log(clip(dt$p_gold)) + (1 - dt$won_gold) * log(clip(1 - dt$p_gold))),
    mean((dt$won_medal - dt$p_medal)^2),
    -mean(h2$y_ab * log(clip(h2$p_a_beats_b)) + (1 - h2$y_ab) * log(clip(1 - h2$p_a_beats_b))),
    mean((h2$y_ab - h2$p_a_beats_b)^2),
    mean(abs(dt$actual_perf - dt$ability)),
    100 * mean(dt$pit >= 0.25 & dt$pit <= 0.75),
    100 * mean(dt$pit >= 0.05 & dt$pit <= 0.95)
  ))
}

cat("\n================ SWIMMING FIXED OOS PANEL (2024-2026) ================\n")
eval_sw_arm("SW0_Baseline_Base",       form_sd = 0.000, peak_beta = 0.00, sigma_mult = 1.00)
eval_sw_arm("SW1_FormSD_004",          form_sd = 0.004, peak_beta = 0.00, sigma_mult = 1.00)
eval_sw_arm("SW4_PeakVel_60d_b050",    form_sd = 0.004, peak_beta = 0.50, peak_win = 60L, sigma_mult = 1.00)
eval_sw_arm("SW5_Calib_s065_f004",     form_sd = 0.004, peak_beta = 0.00, sigma_mult = 0.65)
eval_sw_arm("SW6_Calib_s055_f004",     form_sd = 0.004, peak_beta = 0.00, sigma_mult = 0.55)
eval_sw_arm("SW7_v7_s060_Peak60d",     form_sd = 0.004, peak_beta = 0.50, peak_win = 60L, sigma_mult = 0.60)
