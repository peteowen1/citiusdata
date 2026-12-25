# Synthetic check for citius_debias_foul_tie_top8() and
# citius_assert_placing_sums() (citiusdata#67). Run:
#   Rscript scripts/test_p_top8_guard.R     (stops on the first failure)
script_dir <- if (requireNamespace("here", quietly = TRUE) &&
                  file.exists(here::here("citiusdata", "scripts", "_p_top8_guard.R"))) {
  here::here("citiusdata", "scripts")
} else if (file.exists("scripts/_p_top8_guard.R")) {
  "scripts"
} else {
  file.path("citiusdata", "scripts")
}
source(file.path(script_dir, "_p_top8_guard.R"))

expect_err <- function(expr, pattern) {
  msg <- tryCatch({ force(expr); NULL }, error = function(e) conditionMessage(e))
  stopifnot(!is.null(msg), grepl(pattern, msg, fixed = FALSE))
}

# 1. Exact Men's Decathlon table from issue #67 (n = 10, sum = 8.4112).
dec <- data.frame(
  event_id = rep("AT-Decathlon-M", 10L),
  athlete  = c("Damian Warner", "Lindon Victor", "Kendrick Thompson", "Sammy Ball",
               "Jami Schlueter", "Tejaswin Shankar", "Joel McFARLANE", "Lewis Church",
               "Max Attwell", "Max Teuruaa"),
  p_gold   = c(0.2996, 0.32815, 0.1448, 0.0767, 0.05595, 0.0196, 0.0097, 0.02385, 0.04165, 0),
  p_medal  = c(0.601, 0.6914, 0.5171, 0.36815, 0.28645, 0.1619, 0.1086, 0.11275, 0.15265, 0),
  p_top8   = c(0.90775, 0.9062, 0.9082, 0.90395, 0.8941, 0.8943, 0.88285, 0.83345, 0.82895, 0.45145),
  stringsAsFactors = FALSE
)
dec_fix <- citius_debias_foul_tie_top8(dec)
rep_dec <- attr(dec_fix, "repaired")
stopifnot(
  nrow(rep_dec) == 1L,
  abs(rep_dec$sum_before - 8.4112) < 1e-9,
  abs(sum(dec_fix$p_top8) - 8) < 1e-12,
  abs(rep_dec$delta - 0.04112) < 1e-12,
  all(dec_fix$p_top8 >= 0 & dec_fix$p_top8 <= 1),
  all(dec_fix$p_top8 >= dec_fix$p_medal),
  identical(order(dec_fix$p_top8), order(dec$p_top8))
)
citius_assert_placing_sums(dec_fix)

# Idempotency: running a second time changes nothing and reports 0 repairs.
dec_fix2 <- citius_debias_foul_tie_top8(dec_fix)
stopifnot(
  nrow(attr(dec_fix2, "repaired")) == 0L,
  identical(dec_fix2$p_top8, dec_fix$p_top8)
)

# 2. Monte Carlo equivalence against pre-73ef6a4e vs post-73ef6a4e .rank_desc()
# across field sizes 1..20 and foul rates 0%, 5%, 16%.
rank_pre_73ef6a4e <- function(perf) {
  ns <- nrow(perf); na <- ncol(perf)
  jitter <- matrix(stats::runif(ns * na, 0, 1e-9), nrow = ns)
  key <- perf + jitter
  key[!is.finite(perf)] <- -1e300 + jitter[!is.finite(perf)]
  r <- matrix(1L, nrow = ns, ncol = na)
  for (i in seq_len(na)) {
    beaten <- integer(ns)
    for (j in seq_len(na)) if (i != j) beaten <- beaten + (key[, j] > key[, i])
    r[, i] <- 1L + beaten
  }
  r
}

rank_post_73ef6a4e <- function(perf) {
  ns <- nrow(perf); na <- ncol(perf)
  tie <- matrix(stats::runif(ns * na), nrow = ns)
  key <- perf + tie * 1e-9
  key[!is.finite(perf)] <- -1e6 - tie[!is.finite(perf)]
  sim <- rep.int(seq_len(ns), na)
  ord <- order(sim, -as.vector(key))
  flat <- integer(length(ord))
  flat[ord] <- seq_along(ord)
  matrix(as.integer(flat - (sim - 1L) * na), nrow = ns, ncol = na)
}

set.seed(20260727L)
n_sims <- 10000L
for (n in seq_len(20L)) {
  for (fp in c(0.0, 0.05, 0.16)) {
    ab <- seq(10, 0, length.out = n)
    perf <- matrix(stats::rnorm(n_sims * n, mean = rep(ab, each = n_sims), sd = 1),
                   nrow = n_sims, ncol = n)
    if (fp > 0) {
      perf[matrix(stats::runif(n_sims * n) < fp, nrow = n_sims, ncol = n)] <- -Inf
    }
    rb <- rank_pre_73ef6a4e(perf)
    rf <- rank_post_73ef6a4e(perf)

    df_bug <- data.frame(
      event_id = rep(sprintf("EV-%02d", n), n),
      p_gold   = colMeans(rb == 1L),
      p_medal  = colMeans(rb <= 3L),
      p_top8   = colMeans(rb <= 8L),
      stringsAsFactors = FALSE
    )
    df_deb <- citius_debias_foul_tie_top8(df_bug)
    p8_true <- colMeans(rf <= 8L)
    target <- min(8L, n)

    stopifnot(
      abs(sum(df_deb$p_top8) - target) < 1e-12,
      abs(sum(p8_true) - target) < 1e-12,
      all(df_deb$p_top8 >= 0 & df_deb$p_top8 <= 1),
      all(abs(df_deb$p_top8 - p8_true) < 0.015)
    )
    citius_assert_placing_sums(df_deb, cols = "p_top8")
    # Post-73ef6a4e simulation must pass all three placing sums without debiasing.
    df_clean <- data.frame(
      event_id = rep(sprintf("EV-%02d", n), n),
      p_gold   = colMeans(rf == 1L),
      p_medal  = colMeans(rf <= 3L),
      p_top8   = p8_true,
      stringsAsFactors = FALSE
    )
    citius_assert_placing_sums(df_clean)
  }
}

# 3. Failure guards: must abort loudly rather than masking non-foul-tie bugs.
expect_err(citius_debias_foul_tie_top8(dec[0, ]), "empty")
bad_deficit <- dec
bad_deficit$p_top8 <- bad_deficit$p_top8 - 0.1
expect_err(citius_debias_foul_tie_top8(bad_deficit), "below min")

bad_small <- data.frame(event_id = rep("SMALL", 6L), p_top8 = c(1, 1, 1, 1, 1, 0.5))
expect_err(citius_debias_foul_tie_top8(bad_small), "below min")

bad_small_hi <- data.frame(event_id = rep("SMALL", 6L), p_top8 = c(1, 1, 1, 1, 1, 1.1))
expect_err(citius_debias_foul_tie_top8(bad_small_hi), "outside")

bad_monotone <- data.frame(
  event_id = rep("MONO", 9L),
  p_medal  = c(0.95, rep(2.05 / 8, 8L)),
  p_top8   = c(0.96, rep(0.95, 8L))
)
# excess = 8.56 - 8 = 0.56, delta = 0.0622 -> 0.96 - 0.0622 = 0.8978 < p_medal 0.95
expect_err(citius_debias_foul_tie_top8(bad_monotone), "below p_medal")

bad_na <- dec
bad_na$p_top8[1L] <- NA_real_
expect_err(citius_debias_foul_tie_top8(bad_na), "non-finite")

expect_err(citius_assert_placing_sums(dec), "invariant failed")

cat("citius_debias_foul_tie_top8 + citius_assert_placing_sums: all checks passed\n")
