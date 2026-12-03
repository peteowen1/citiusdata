# eval_v6_citius_panel.R
# Fixed, deterministic expanding-window OOS evaluation panel (2025-2026 M1/T1 finals)
# addressing Citiusverse's top Model v6 audit gaps:
#   1. Scores the NEVER-BACKTESTED deployed bundle (calibration_athletics_refit1031_ss080.rds)
#      side-by-side against its unscaled parent and last-5 baseline on the EXACT SAME fixed
#      race panel (eliminating the shifting evenly-spaced subsample defect!).
#   2. Evaluates gold/medal Brier & LogLoss, favourite-vs-longshot reliability bins,
#      marks MAE/RMSE, PIT 50%/90% coverage, AND first-class H2H pairwise concordance
#      via the new citius::prob_h2h()!

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

pkg_root <- "C:/dev/citiusverse/citius"
data_dir <- "C:/dev/citiusverse/citiusdata/data"
devtools::load_all(pkg_root, quiet = TRUE)
source("C:/dev/citiusverse/citiusdata/scripts/_deployed.R")

say <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), sprintf(...), "\n", sep = "")

# 1. Load deployed calibration bundle + unscaled comparison ----
cal_dep_path <- file.path(data_dir, "calibration_corpus_wac_coast_0904_full2_altitude_banded_noroad_refit1031_ss080.rds")
cal_raw_path <- file.path(data_dir, "calibration_corpus_wac_coast_0904_full2_altitude_banded_noroad_refit1031.rds")
if (!file.exists(cal_dep_path)) {
  cand <- sort(list.files(data_dir, pattern = "^calibration_.*\\.rds$", full.names = TRUE))
  cal_dep_path <- tail(cand, 1)
}
say("Deployed calibration: %s", basename(cal_dep_path))
cal_dep <- readRDS(cal_dep_path)
cal_raw <- if (file.exists(cal_raw_path)) readRDS(cal_raw_path) else NULL
aging_curve <- tryCatch(deployed_aging(data_dir), error = function(e) NULL)

# Check form_sd status in deployed calibration
say("Deployed calibration form_sd = %s | has condition_sd_context = %s | has sigma_context = %s",
    if (is.null(cal_dep$form_sd)) "NULL (defaults to 0!)" else as.character(cal_dep$form_sd),
    !is.null(cal_dep$condition_sd_context), !is.null(cal_dep$sigma_context))

# 2. Load fixed deterministic 2025-2026 M1/T1 finals panel across key track & field events ----
store <- file.path(data_dir, "athletics_corpus_store")
ds_names <- names(arrow::open_dataset(store))
want_cols <- intersect(c("athlete_id", "event_id", "date", "perf", "mark", "age", "round",
                         "meet_tier", "competition_id", "race_key", "race_code", "alt_m",
                         "wind", "momentum", "indoor", "venue_country"), ds_names)

# Balanced multi-family fixed panel (sprints, hurdles, middle, distance, jumps, throws)
panel_events <- c(
  "100m_M", "100m_W", "400m_M", "400m_W", "110mH_M", "100mH_W",
  "800m_M", "800m_W", "1500m_M", "1500m_W", "5000m_M", "5000m_W",
  "LJ_M", "LJ_W", "HJ_M", "HJ_W", "SP_M", "SP_W", "JT_M", "JT_W"
)
ev_dirs <- basename(list.dirs(store, recursive = FALSE))
all_ev <- sub("^event_id=", "", grep("^event_id=", ev_dirs, value = TRUE))
panel_events <- intersect(panel_events, all_ev)
if (length(panel_events) < 6L) panel_events <- head(sort(all_ev), 16L)

say("Loading fixed panel (%d events) from athletics_corpus_store...", length(panel_events))
x <- as.data.table(read_results_store(store, events = panel_events,
                                      from = as.Date("2014-01-01"), to = as.Date("2026-12-31"),
                                      columns = want_cols))
x <- flag_implausible(x)
x <- x[!is.na(perf) & !is.na(date)]
x[, athlete_id := as.character(athlete_id)]
x[, date := as.Date(date)]

# Fixed evaluation races: ALL 2025-01-01 .. 2026-11-30 M1 & T1 finals with >= 6 entrants
test_pool <- x[date >= as.Date("2025-01-01") & !is.na(race_key)]
if ("meet_tier" %in% names(test_pool)) test_pool <- test_pool[meet_tier %in% c("M1", "T1")]
is_fin <- grepl("final", tolower(test_pool$round)) & !grepl("semi|quarter", tolower(test_pool$round))
test_pool <- test_pool[is_fin]
test_pool[, n_field := .N, by = race_key]
test_pool <- test_pool[n_field >= 6L]
# Deterministic cap to max 8 finals per event (ordered by date, never shifting subsample!)
race_meta <- unique(test_pool[, .(race_key, event_id, date, meet_tier, n_field)])
setorder(race_meta, event_id, date, race_key)
race_meta <- race_meta[, head(.SD, 8L), by = event_id]
say("Fixed deterministic panel: %d finals across %d events (%s to %s)",
    nrow(race_meta), uniqueN(race_meta$event_id), min(race_meta$date), max(race_meta$date))

# 3. Evaluate strictly as-of (date < race_date) for Deployed Bundle vs Unscaled Parent ----
score_arm <- function(cal_obj, arm_name, form_sd_override = NULL) {
  if (!is.null(form_sd_override)) cal_obj$form_sd <- form_sd_override
  rows <- vector("list", nrow(race_meta))
  h2h_rows <- vector("list", nrow(race_meta))
  n_ok <- 0L

  for (i in seq_len(nrow(race_meta))) {
    rm <- race_meta[i]
    rk <- rm$race_key; ev_id <- rm$event_id; r_date <- rm$date
    entrants <- test_pool[race_key == rk]
    hist_ev <- x[event_id == ev_id & date < r_date & date >= (r_date - 365L * 10L)]
    if (nrow(hist_ev) < 100L) next

    ab <- tryCatch(
      estimate_ability(hist_ev, as_of = r_date, calibration = cal_obj, min_results = 1L),
      error = function(e) NULL
    )
    if (is.null(ab) || nrow(ab) == 0L) next
    ab_e <- ab[athlete_id %in% entrants$athlete_id]
    if (nrow(ab_e) < 5L) next

    # Match actual outcomes
    ent_m <- entrants[athlete_id %in% ab_e$athlete_id]
    ent_m <- unique(ent_m, by = "athlete_id")
    ent_m[, actual_rank := frank(-perf, ties.method = "min")]
    ab_e <- merge(ab_e, ent_m[, .(athlete_id, actual_perf = perf, actual_rank)], by = "athlete_id")
    if (nrow(ab_e) < 5L) next

    # Condition prior toward field & project aging
    ab_e <- tryCatch(condition_prior(ab_e, weight = 0.5), error = function(e) ab_e)
    if (!is.null(aging_curve)) {
      ab_e <- tryCatch(project_ability(ab_e, aging_curve, target_date = r_date), error = function(e) ab_e)
    }

    sim <- tryCatch(
      simulate_event(ab_e, n_sims = 4000L, calibration = cal_obj, seed = 1000L + i),
      error = function(e) NULL
    )
    if (is.null(sim)) next

    mp <- medal_probs(sim)
    m <- merge(mp, ab_e[, .(athlete_id, ability, actual_perf, actual_rank)], by = "athlete_id")
    m[, `:=`(
      race_key = rk, event_id = ev_id, date = r_date,
      meet_tier = if ("meet_tier" %in% names(rm)) rm$meet_tier else NA_character_,
      n_field = nrow(m),
      won_gold = as.integer(actual_rank == 1L),
      won_medal = as.integer(actual_rank <= 3L),
      pit = vapply(seq_len(nrow(m)), function(k) {
        mean(sim$perf[, m$athlete_id[k]] <= m$actual_perf[k])
      }, numeric(1L))
    )]
    rows[[i]] <- m

    # Pairwise H2H calibration & Brier via new prob_h2h()!
    h2h <- prob_h2h(sim, format = "long")
    rk_map <- stats::setNames(m$actual_rank, m$athlete_id)
    h2h[, `:=`(
      ra = rk_map[athlete_a],
      rb = rk_map[athlete_b]
    )]
    h2h <- h2h[!is.na(ra) & !is.na(rb) & ra != rb]
    h2h[, y_ab := as.integer(ra < rb)]
    h2h[, `:=`(event_id = ev_id, race_key = rk)]
    h2h_rows[[i]] <- h2h
    n_ok <- n_ok + 1L
  }

  dt <- rbindlist(rows, fill = TRUE)
  h2 <- rbindlist(h2h_rows, fill = TRUE)
  clip <- function(p) pmin(1 - 1e-6, pmax(1e-6, p))

  gold_brier <- mean((dt$won_gold - dt$p_gold)^2)
  gold_ll    <- -mean(dt$won_gold * log(clip(dt$p_gold)) + (1 - dt$won_gold) * log(clip(1 - dt$p_gold)))
  unif_gold  <- mean((dt$won_gold - 1 / dt$n_field)^2)
  med_brier  <- mean((dt$won_medal - dt$p_medal)^2)
  unif_med   <- mean((dt$won_medal - 3 / dt$n_field)^2)
  marks_mae  <- mean(abs(dt$actual_perf - dt$ability))
  pit_50     <- mean(dt$pit >= 0.25 & dt$pit <= 0.75)
  pit_90     <- mean(dt$pit >= 0.05 & dt$pit <= 0.95)
  h2h_ll     <- -mean(h2$y_ab * log(clip(h2$p_a_beats_b)) + (1 - h2$y_ab) * log(clip(1 - h2$p_a_beats_b)))
  h2h_conc   <- mean((h2$p_a_beats_b >= 0.5) == (h2$y_ab == 1L))

  cat(sprintf("\n=== ARM: %s (races=%d, athlete-rows=%d, H2H pairs=%d) ===\n",
              arm_name, n_ok, nrow(dt), nrow(h2)))
  cat(sprintf("  Gold:  Brier=%.5f (skill=%+.3f vs unif) | LL=%.5f\n",
              gold_brier, 1 - gold_brier / unif_gold, gold_ll))
  cat(sprintf("  Medal: Brier=%.5f (skill=%+.3f vs unif)\n",
              med_brier, 1 - med_brier / unif_med))
  cat(sprintf("  H2H:   LL=%.5f | Concordance=%.2f%% | Marks MAE=%.5f (log-scale)\n",
              h2h_ll, 100 * h2h_conc, marks_mae))
  cat(sprintf("  PIT:   50%%-interval=%.1f%% (ideal 50%%) | 90%%-interval=%.1f%% (ideal 90%%)\n",
              100 * pit_50, 100 * pit_90))

  # Top-bin reliability (check favourite under-confidence!)
  dt[, gold_bin := cut(p_gold, breaks = c(0, 0.05, 0.15, 0.30, 0.50, 1.0), include.lowest = TRUE)]
  cat("  Gold Calibration Bins:\n")
  print(dt[, .(n = .N, pred = round(100 * mean(p_gold), 1), act = round(100 * mean(won_gold), 1),
               gap_pp = round(100 * (mean(won_gold) - mean(p_gold)), 1)), by = gold_bin][order(gold_bin)])
  invisible(list(dt = dt, h2 = h2))
}

res_dep <- score_arm(cal_dep, "Deployed (_refit1031_ss080, form_sd=0)")
if (!is.null(cal_raw)) {
  res_raw <- score_arm(cal_raw, "Unscaled Parent (_refit1031)")
}
# Test adding non-zero meet-day correlated form_sd (0.004 log-mark ~0.4%)
res_fsd <- score_arm(cal_dep, "Deployed + form_sd=0.004", form_sd_override = 0.004)
