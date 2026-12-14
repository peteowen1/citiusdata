# Fit smooth two-term physics altitude calibration and cross-event EB transfer
# table offline from athletics_corpus.rds using citius#50.
#
# Produces two versioned RDS artefacts in citiusdata/data/ without touching or
# overwriting any legacy calibration RDS:
#   1. calibration_corpus_wac_coast_0904_full2_altitude_physics_noroad_refit1031_ss080.rds
#   2. cross_event_transfer_20261214.rds
#
# Usage: Rscript citiusdata/scripts/fit_altitude_physics_and_transfer.R

VERSE <- here::here()
suppressMessages(devtools::load_all(file.path(VERSE, "citius"), quiet = TRUE))
suppressMessages({
  library(data.table)
  library(arrow)
  library(cli)
})

D <- file.path(VERSE, "citiusdata", "data")
source(file.path(VERSE, "citiusdata", "scripts", "_deployed.R"))
source(file.path(VERSE, "citiusdata", "scripts", "_venue_elevation.R"))

BASE_CAL <- Sys.getenv(
  "CITIUS_ALT_PHYS_BASE",
  "calibration_corpus_wac_coast_0904_full2_altitude_banded_noroad_refit1031_ss080.rds"
)
OUT_CAL <- Sys.getenv(
  "CITIUS_ALT_PHYS_OUT",
  "calibration_corpus_wac_coast_0904_full2_altitude_physics_noroad_refit1031_ss080.rds"
)
OUT_TRANSFER <- Sys.getenv(
  "CITIUS_TRANSFER_OUT",
  "cross_event_transfer_20261214.rds"
)

if (identical(BASE_CAL, OUT_CAL)) {
  cli::cli_abort("OUT_CAL must differ from BASE_CAL so the legacy calibration is never overwritten.")
}

t0 <- proc.time()[["elapsed"]]
cli::cli_h1("Fitting citius#50 smooth altitude physics + cross-event transfer")

# --- 1. Load corpus and attach venue elevation ------------------------------
corpus_path <- file.path(D, DEPLOYED$history_rds)
if (!file.exists(corpus_path)) {
  cli::cli_abort("Missing corpus file: {.path {corpus_path}}")
}
cli::cli_alert_info("Loading {.file {DEPLOYED$history_rds}} ...")
corpus <- flag_implausible(setDT(readRDS(corpus_path)))
corpus <- corpus[!is.na(event_id) & !is.na(perf)]
AS_OF <- max(corpus$date, na.rm = TRUE)
cli::cli_alert_info(
  "Corpus cleaned: {format(nrow(corpus), big.mark = ',')} rows, dates up to {as.character(AS_OF)}."
)

alt_lk <- unique(venue_elevation(D, quiet = FALSE)[, .(venue_city, alt_m)], by = "venue_city")
corpus[alt_lk, alt_m := i.alt_m, on = "venue_city"]
has_city <- !is.na(corpus$venue_city) & nzchar(as.character(corpus$venue_city))
cov_all <- 100 * mean(is.finite(corpus$alt_m))
cov_city <- if (any(has_city)) 100 * mean(is.finite(corpus$alt_m[has_city])) else NA_real_
cli::cli_alert_info(
  "Venue elevation attached: {round(cov_all, 1)}% of all rows ({round(cov_city, 1)}% of rows with venue_city)."
)
if (is.na(cov_city) || cov_city < 70) {
  cli::cli_abort("Venue elevation coverage ({round(cov_city, 1)}%) is below 70%; refusing to fit.")
}

# --- 2. Fit smooth two-term air-density + hypoxia altitude physics ----------
outdoor <- corpus[is.na(indoor) | !indoor]
cli::cli_alert_info(
  "Fitting smooth two-term altitude physics on {format(nrow(outdoor), big.mark = ',')} outdoor rows ..."
)
alt_phys <- fit_altitude_effect(
  outdoor,
  method = "physics",
  h0 = 200,
  min_n = 500L,
  min_high = 100L,
  shrink_k = 500,
  exclude_families = "road"
)
if (!inherits(alt_phys, "citius_altitude") || !nrow(alt_phys)) {
  cli::cli_abort("fit_altitude_effect() returned empty or invalid model.")
}
n_ev_alt <- sum(!is.na(alt_phys$event_id))
n_fam_alt <- sum(is.na(alt_phys$event_id))
cli::cli_alert_success(
  "Altitude physics fitted: {n_ev_alt} event curves + {n_fam_alt} family x sex priors."
)

# Sanity diagnostic at 1000m, 1800m, 2240m
probe_ev <- c(
  "AT-100Metres-M", "AT-200Metres-M", "AT-400Metres-M",
  "AT-800Metres-M", "AT-1500Metres-M", "AT-5000Metres-M",
  "AT-LongJump-M", "AT-Marathon-M"
)
probe_dt <- data.table(
  event_id = probe_ev,
  eff_200m_pct  = round(100 * altitude_effect(200,  probe_ev, alt_phys), 3),
  eff_1000m_pct = round(100 * altitude_effect(1000, probe_ev, alt_phys), 3),
  eff_1800m_pct = round(100 * altitude_effect(1800, probe_ev, alt_phys), 3),
  eff_2240m_pct = round(100 * altitude_effect(2240, probe_ev, alt_phys), 3)
)
print(probe_dt)

# Compose onto a copy of the base calibration without touching the legacy file
cal <- readRDS(file.path(D, BASE_CAL))
stopifnot("base is not a citius_calibration" = inherits(cal, "citius_calibration"))
cal$altitude <- alt_phys
cal$provenance$altitude <- list(
  method = "physics",
  h0 = 200,
  min_n = 500L,
  min_high = 100L,
  shrink_k = 500,
  exclude_families = "road",
  base = BASE_CAL,
  as_of = as.character(AS_OF),
  n_events = n_ev_alt,
  n_family_priors = n_fam_alt,
  built = Sys.time()
)
out_cal_path <- file.path(D, OUT_CAL)
saveRDS(cal, out_cal_path)
cli::cli_alert_success("Saved smooth-altitude calibration -> {.file {OUT_CAL}}")

# --- 3. Fit cross-event EB transfer regressions -----------------------------
pairs <- default_cross_event_pairs(extended = TRUE)
pair_events <- unique(c(pairs$src_event_id, pairs$event_id))
cli::cli_alert_info(
  "Estimating base abilities for {length(pair_events)} transfer-pair events as of {as.character(AS_OF)} ..."
)
ep <- deployed_event_params(D)
ab_pair <- .deployed_ability_raw(
  corpus[event_id %in% pair_events],
  as_of = AS_OF,
  calibration = cal,
  event_params = ep
)
cli::cli_alert_info(
  "Base abilities estimated: {format(nrow(ab_pair), big.mark = ',')} athlete-event rows."
)

transfer_tbl <- fit_cross_event_transfer(
  ab_pair,
  pairs = pairs,
  min_athletes = 50L,
  min_r = 0.25,
  min_tau2_frac = 0.05
)
if (!nrow(transfer_tbl)) {
  cli::cli_abort("fit_cross_event_transfer() returned 0 pairs.")
}
setattr(transfer_tbl, "as_of", as.character(AS_OF))
setattr(transfer_tbl, "calibration", OUT_CAL)
setattr(transfer_tbl, "gamma_recommended", 0.75)
setattr(transfer_tbl, "source_damp_recommended", 0.50)
setattr(transfer_tbl, "built_at", Sys.time())

out_tf_path <- file.path(D, OUT_TRANSFER)
saveRDS(transfer_tbl, out_tf_path)
cli::cli_alert_success(
  "Saved cross-event transfer table ({nrow(transfer_tbl)} directed pairs) -> {.file {OUT_TRANSFER}}"
)

print(transfer_tbl[order(group, -r), .(
  group, src_event_id, event_id, n_athletes,
  alpha = round(alpha, 4), beta = round(beta, 3),
  r = round(r, 3), r2 = round(r2, 3),
  tau_pct = round(100 * sqrt(tau2), 2)
)])

elapsed <- round(proc.time()[["elapsed"]] - t0, 1)
cli::cli_alert_success("Done in {elapsed}s.")
