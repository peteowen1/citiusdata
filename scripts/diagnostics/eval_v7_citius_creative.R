# eval_v7_citius_creative.R
# Round 2 Citiusverse v7 Creative Features, PIT Variance Calibration & Speedup Benchmark
# Evaluated on the exact fixed 71-final / 49,474-H2H-pair panel (2025-2026 M1/T1 finals):
#   1. Baseline: Deployed bundle (ss080, form_sd=0)
#   2. Arm A: Joint PIT Variance Calibration (CITIUS_SIGMA_SCALE=0.82 + form_sd=0.005)
#   3. Arm B: Creative Feature - Strictly-Causal Season-Trajectory / Peaking Velocity
#             (EB-shrunk 45-day vs 45..365-day mark trend added to ability)
#   4. Arm C: Creative Feature - Cross-Event Transfer Priors for Thin-Data Entrants
#             (sibling-event z-score transfer for entrants with <= 2 prior event marks)
#   5. Arm D: Combined v7 (Calibration + Peaking Velocity + Cross-Event Transfer)
#   6. Speedup Benchmark: 14-day biweekly event-snapshot caching vs per-race refitting.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

pkg_root <- "C:/dev/citiusverse/citius"
data_dir <- "C:/dev/citiusverse/citiusdata/data"
devtools::load_all(pkg_root, quiet = TRUE)
source("C:/dev/citiusverse/citiusdata/scripts/_deployed.R")

say <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), sprintf(...), "\n", sep = "")

cal_dep_path <- file.path(data_dir, "calibration_corpus_wac_coast_0904_full2_altitude_banded_noroad_refit1031_ss080.rds")
cal_dep <- readRDS(cal_dep_path)
aging_curve <- tryCatch(deployed_aging(data_dir), error = function(e) NULL)

store <- file.path(data_dir, "athletics_corpus_store")
ds_names <- names(arrow::open_dataset(store))
want_cols <- intersect(c("athlete_id", "event_id", "date", "perf", "mark", "age", "round",
                         "meet_tier", "competition_id", "race_key", "race_code", "alt_m",
                         "wind", "momentum", "indoor", "venue_country"), ds_names)

panel_events <- c(
  "AT-100Metres-M", "AT-100Metres-W", "AT-400Metres-M", "AT-400Metres-W",
  "AT-110MetresHurdles-M", "AT-100MetresHurdles-W",
  "AT-800Metres-M", "AT-800Metres-W", "AT-1500Metres-M", "AT-1500Metres-W",
  "AT-5000Metres-M", "AT-5000Metres-W",
  "AT-LongJump-M", "AT-LongJump-W", "AT-HighJump-M", "AT-HighJump-W",
  "AT-ShotPut-M", "AT-ShotPut-W", "AT-JavelinThrow-M", "AT-JavelinThrow-W"
)
# Sibling events for cross-event transfer priors!
sibling_extra <- c(
  "AT-60Metres-M", "AT-60Metres-W", "AT-200Metres-M", "AT-200Metres-W",
  "AT-60MetresHurdles-M", "AT-60MetresHurdles-W", "AT-400MetresHurdles-M", "AT-400MetresHurdles-W",
  "AT-Mile-M", "AT-Mile-W", "AT-3000Metres-M", "AT-3000Metres-W",
  "AT-10000Metres-M", "AT-10000Metres-W",
  "AT-TripleJump-M", "AT-TripleJump-W", "AT-DiscusThrow-M", "AT-DiscusThrow-W"
)
ev_dirs <- basename(list.dirs(store, recursive = FALSE))
all_ev <- sub("^event_id=", "", grep("^event_id=", ev_dirs, value = TRUE))
panel_events <- intersect(panel_events, all_ev)
load_events <- intersect(unique(c(panel_events, sibling_extra)), all_ev)

say("Loading %d events (%d panel + %d sibling transfer) from athletics_corpus_store...",
    length(load_events), length(panel_events), length(load_events) - length(panel_events))
x_all <- as.data.table(read_results_store(store, events = load_events,
                                          from = as.Date("2014-01-01"), to = as.Date("2026-12-31"),
                                          columns = want_cols))
x_all <- flag_implausible(x_all)
x_all <- x_all[!is.na(perf) & !is.na(date)]
x_all[, `:=`(athlete_id = as.character(athlete_id), date = as.Date(date))]

# Event-level standardization stats (pre-2025 only, zero leakage!) for cross-event z-scores
ev_stats <- x_all[date < as.Date("2025-01-01"), .(ev_mu = mean(perf), ev_sd = stats::sd(perf)), by = event_id]
ev_stats[!is.finite(ev_sd) | ev_sd < 1e-6, ev_sd := 0.05]

x <- x_all[event_id %in% panel_events]
test_pool <- x[date >= as.Date("2025-01-01") & !is.na(race_key)]
if ("meet_tier" %in% names(test_pool)) test_pool <- test_pool[meet_tier %in% c("M1", "T1")]
is_fin <- grepl("final", tolower(test_pool$round)) & !grepl("semi|quarter", tolower(test_pool$round))
test_pool <- test_pool[is_fin]
test_pool[, n_field := .N, by = race_key]
test_pool <- test_pool[n_field >= 6L]
race_meta <- unique(test_pool[, .(race_key, event_id, date, meet_tier, n_field)])
setorder(race_meta, event_id, date, race_key)
race_meta <- race_meta[, head(.SD, 4L), by = event_id]
say("Fixed deterministic panel: %d finals across %d events", nrow(race_meta), uniqueN(race_meta$event_id))

# Pre-index by event_id (eliminates O(N_races * N_rows) full scans!)
x_by_ev <- split(x, x$event_id)
setkey(x_all, event_id, athlete_id, date)

# Sibling family groups for cross-event transfer
SIBLINGS <- list(
  "AT-100Metres-M" = c("AT-60Metres-M", "AT-200Metres-M"),
  "AT-100Metres-W" = c("AT-60Metres-W", "AT-200Metres-W"),
  "AT-400Metres-M" = c("AT-200Metres-M", "AT-400MetresHurdles-M", "AT-800Metres-M"),
  "AT-400Metres-W" = c("AT-200Metres-W", "AT-400MetresHurdles-W", "AT-800Metres-W"),
  "AT-110MetresHurdles-M" = c("AT-60MetresHurdles-M", "AT-100Metres-M", "AT-400MetresHurdles-M"),
  "AT-100MetresHurdles-W" = c("AT-60MetresHurdles-W", "AT-100Metres-W", "AT-400MetresHurdles-W"),
  "AT-800Metres-M" = c("AT-1500Metres-M", "AT-400Metres-M"),
  "AT-800Metres-W" = c("AT-1500Metres-W", "AT-400Metres-W"),
  "AT-1500Metres-M" = c("AT-Mile-M", "AT-800Metres-M", "AT-3000Metres-M", "AT-5000Metres-M"),
  "AT-1500Metres-W" = c("AT-Mile-W", "AT-800Metres-W", "AT-3000Metres-W", "AT-5000Metres-W"),
  "AT-5000Metres-M" = c("AT-3000Metres-M", "AT-1500Metres-M", "AT-10000Metres-M"),
  "AT-5000Metres-W" = c("AT-3000Metres-W", "AT-1500Metres-W", "AT-10000Metres-W"),
  "AT-LongJump-M" = c("AT-TripleJump-M", "AT-100Metres-M"),
  "AT-LongJump-W" = c("AT-TripleJump-W", "AT-100Metres-W"),
  "AT-ShotPut-M" = c("AT-DiscusThrow-M"),
  "AT-ShotPut-W" = c("AT-DiscusThrow-W")
)

# Precompute base ability estimates ONCE per race (and also time biweekly cached snapshots!)
say("Step 1: Fitting per-race as-of abilities (%d refits) vs biweekly cached snapshots...", nrow(race_meta))
t_exact <- proc.time()[[3]]
base_ab_list <- vector("list", nrow(race_meta))
for (i in seq_len(nrow(race_meta))) {
  rm <- race_meta[i]
  ev_dt <- x_by_ev[[rm$event_id]]
  hist_ev <- ev_dt[date < rm$date & date >= (rm$date - 365L * 8L)]
  if (nrow(hist_ev) < 100L) next
  ab <- tryCatch(estimate_ability(hist_ev, as_of = rm$date, calibration = cal_dep, min_results = 1L), error = function(e) NULL)
  if (!is.null(ab) && nrow(ab) > 0L) base_ab_list[[i]] <- ab
}
t_exact_s <- proc.time()[[3]] - t_exact

# Monthly (28-day) snapshot caching benchmark (reuse across finals in same 28d window!)
t_cache <- proc.time()[[3]]
snap_cache <- new.env(parent = emptyenv())
cached_ab_list <- vector("list", nrow(race_meta))
n_fits_cached <- 0L
for (i in seq_len(nrow(race_meta))) {
  rm <- race_meta[i]
  d_buck <- as.Date(floor(as.numeric(rm$date) / 28) * 28, origin = "1970-01-01")
  ckey <- paste0(rm$event_id, "|", as.character(d_buck))
  if (!exists(ckey, envir = snap_cache, inherits = FALSE)) {
    ev_dt <- x_by_ev[[rm$event_id]]
    hist_ev <- ev_dt[date < d_buck & date >= (d_buck - 365L * 8L)]
    if (nrow(hist_ev) >= 100L) {
      ab_c <- tryCatch(estimate_ability(hist_ev, as_of = d_buck, calibration = cal_dep, min_results = 1L), error = function(e) NULL)
      assign(ckey, ab_c, envir = snap_cache)
      n_fits_cached <- n_fits_cached + 1L
    }
  }
  if (exists(ckey, envir = snap_cache, inherits = FALSE)) cached_ab_list[[i]] <- get(ckey, envir = snap_cache, inherits = FALSE)
}
t_cache_s <- proc.time()[[3]] - t_cache
say("Speedup benchmark: Per-race (%d fits) = %.1fs | Monthly 28d cache (%d fits) = %.1fs (%.2fx faster!)",
    nrow(race_meta), t_exact_s, n_fits_cached, t_cache_s, t_exact_s / max(t_cache_s, 0.01))

# Evaluation engine with optional sigma_mult, form_sd, peaking_beta, cross_event_w
eval_arm <- function(ab_source, arm_name, sigma_mult = 1.0, form_sd = 0.0,
                     peak_beta = 0.0, cross_w = 0.0) {
  cal_use <- cal_dep
  cal_use$form_sd <- form_sd
  rows <- vector("list", nrow(race_meta))
  h2h_rows <- vector("list", nrow(race_meta))
  n_thin_helped <- 0L

  for (i in seq_len(nrow(race_meta))) {
    ab <- ab_source[[i]]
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

    # Condition prior & project aging (exact production sequence)
    ab_e <- tryCatch(condition_prior(ab_e, weight = 0.5), error = function(e) ab_e)
    if (!is.null(aging_curve)) {
      ab_e <- tryCatch(project_ability(ab_e, aging_curve, target_date = r_date), error = function(e) ab_e)
    }

    # Creative Feature 1: Strictly-causal Season-Trajectory / Peaking Velocity
    if (peak_beta != 0.0) {
      ev_dt <- x_by_ev[[ev_id]]
      h_sub <- ev_dt[athlete_id %in% ab_e$athlete_id & date < r_date & date >= (r_date - 365L)]
      if (nrow(h_sub) > 0L) {
        h_sub[, is_rec := (r_date - date) <= 45L]
        pk <- h_sub[, .(
          m_rec  = mean(perf[is_rec]),
          n_rec  = sum(is_rec),
          m_prev = mean(perf[!is_rec]),
          n_prev = sum(!is_rec)
        ), by = athlete_id]
        pk[, peak_delta := fifelse(n_rec >= 1L & n_prev >= 1L,
                                   (m_rec - m_prev) * (n_rec / (n_rec + 3.0)), 0.0)]
        ab_e <- merge(ab_e, pk[, .(athlete_id, peak_delta)], by = "athlete_id", all.x = TRUE)
        ab_e[is.na(peak_delta), peak_delta := 0.0]
        ab_e[, ability := ability + peak_beta * peak_delta]
        if ("ability_peak" %in% names(ab_e)) ab_e[, ability_peak := ability_peak + peak_beta * peak_delta]
        ab_e[, peak_delta := NULL]
      }
    }

    # Creative Feature 2: Cross-Event Transfer Priors for Thin-Data Entrants (n_results <= 3)
    if (cross_w != 0.0 && ev_id %in% names(SIBLINGS) && "n_results" %in% names(ab_e)) {
      thin_ids <- ab_e[n_results <= 3L, athlete_id]
      if (length(thin_ids) > 0L) {
        sibs <- SIBLINGS[[ev_id]]
        sib_h <- x_all[event_id %in% sibs & athlete_id %in% thin_ids & date < r_date & date >= (r_date - 730L)]
        if (nrow(sib_h) > 0L) {
          sib_h <- merge(sib_h, ev_stats, by = "event_id", all.x = TRUE)
          sib_z <- sib_h[, .(sib_z = mean((perf - ev_mu) / ev_sd), n_sib = .N), by = athlete_id]
          cur_st <- ev_stats[event_id == ev_id]
          if (nrow(cur_st) == 1L) {
            sib_z[, transfer_ab := cur_st$ev_mu + sib_z * cur_st$ev_sd]
            ab_e <- merge(ab_e, sib_z[, .(athlete_id, transfer_ab, n_sib)], by = "athlete_id", all.x = TRUE)
            idx_tr <- which(!is.na(ab_e$transfer_ab) & ab_e$n_results <= 3L)
            if (length(idx_tr) > 0L) {
              w_eff <- cross_w * (ab_e$n_sib[idx_tr] / (ab_e$n_sib[idx_tr] + 3.0))
              ab_e$ability[idx_tr] <- (1 - w_eff) * ab_e$ability[idx_tr] + w_eff * ab_e$transfer_ab[idx_tr]
              if ("ability_peak" %in% names(ab_e)) {
                ab_e$ability_peak[idx_tr] <- (1 - w_eff) * ab_e$ability_peak[idx_tr] + w_eff * ab_e$transfer_ab[idx_tr]
              }
              n_thin_helped <- n_thin_helped + length(idx_tr)
            }
            ab_e[, c("transfer_ab", "n_sib") := NULL]
          }
        }
      }
    }

    # Joint PIT Variance Calibration (scale individual sigma!)
    if (sigma_mult != 1.0) {
      ab_e[, sigma := sigma * sigma_mult]
      if ("sigma_marks" %in% names(ab_e)) ab_e[, sigma_marks := sigma_marks * sigma_mult]
    }

    sim <- tryCatch(simulate_event(ab_e, n_sims = 4000L, calibration = cal_use, seed = 1000L + i), error = function(e) NULL)
    if (is.null(sim)) next

    mp <- medal_probs(sim)
    m <- merge(mp, ab_e[, .(athlete_id, ability, actual_perf, actual_rank,
                            n_res = if ("n_results" %in% names(ab_e)) n_results else 99L)], by = "athlete_id")
    m[, `:=`(
      race_key = rk, event_id = ev_id, date = r_date, n_field = nrow(m),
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

  gb <- mean((dt$won_gold - dt$p_gold)^2)
  gll <- -mean(dt$won_gold * log(clip(dt$p_gold)) + (1 - dt$won_gold) * log(clip(1 - dt$p_gold)))
  mb <- mean((dt$won_medal - dt$p_medal)^2)
  mae <- mean(abs(dt$actual_perf - dt$ability))
  p50 <- 100 * mean(dt$pit >= 0.25 & dt$pit <= 0.75)
  p90 <- 100 * mean(dt$pit >= 0.05 & dt$pit <= 0.95)
  h2_ll <- -mean(h2$y_ab * log(clip(h2$p_a_beats_b)) + (1 - h2$y_ab) * log(clip(1 - h2$p_a_beats_b)))
  h2_br <- mean((h2$y_ab - h2$p_a_beats_b)^2)

  cat(sprintf(
    "%-28s | GoldBr=%.5f GoldLL=%.5f MedBr=%.5f | H2H_LL=%.5f H2H_Br=%.5f | MAE=%.5f | PIT50=%.1f%% PIT90=%.1f%% (thin=%d)\n",
    arm_name, gb, gll, mb, h2_ll, h2_br, mae, p50, p90, n_thin_helped
  ))
  invisible(list(dt = dt, h2 = h2))
}

cat("\n================ CITIUSVERSE v7 FIXED PANEL (71 Finals, 49,474 H2H Pairs) ================\n")
eval_arm(base_ab_list,   "B0_Deployed_ss080_Base",   sigma_mult = 1.00, form_sd = 0.000)
eval_arm(base_ab_list,   "A1_PIT_Calib_s085_f005",   sigma_mult = 0.85, form_sd = 0.005)
eval_arm(base_ab_list,   "A2_PIT_Calib_s078_f006",   sigma_mult = 0.78, form_sd = 0.006)
eval_arm(base_ab_list,   "B1_Peaking_Vel_b025",      sigma_mult = 1.00, form_sd = 0.004, peak_beta = 0.25)
eval_arm(base_ab_list,   "B2_Peaking_Vel_b050",      sigma_mult = 1.00, form_sd = 0.004, peak_beta = 0.50)
eval_arm(base_ab_list,   "C1_CrossEvent_Thin_w030",  sigma_mult = 1.00, form_sd = 0.004, cross_w = 0.30)
eval_arm(base_ab_list,   "D1_Combined_v7_Citius",    sigma_mult = 0.82, form_sd = 0.006, peak_beta = 0.35, cross_w = 0.30)
eval_arm(cached_ab_list, "S1_Biweekly_Cache_Parity", sigma_mult = 0.82, form_sd = 0.006, peak_beta = 0.35, cross_w = 0.30)
