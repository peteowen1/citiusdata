# Sanity checks on the published Glasgow card, run before anyone reads it.
#
# The failure this exists for: an athlete reached the card as second favourite in
# the 100m on a predicted 10.97s, because his own inconsistency (a 17.33 in his
# history) gave him a huge sigma and a race is decided by the minimum. Fixed in
# ce4881e; these assertions are what would have caught it without a human
# noticing, and what will catch the next one.
#
# Anchors are written down BEFORE the numbers are looked at:
#   1. p_gold must rank with predicted performance within every event.
#   2. Nobody may be a top-3 favourite while typically finishing outside the
#      top 10 -- that combination IS the paid-for-uncertainty signature.
#   3. No predicted mark may be implausible for its event.
#   4. Every event must have a field and probabilities that sum to about 1.
suppressMessages(devtools::load_all(here::here("citius"), quiet = TRUE))
suppressMessages(library(data.table))
D <- here::here("citiusdata", "data")
pre <- setDT(readRDS(file.path(D, "glasgow2026_pretournament.rds")))
reg <- as.data.table(citius_events())[, .(event_id, orientation, family)]
pre <- merge(pre, reg, by = "event_id", all.x = TRUE)
pre[, perf_pred := orientation * log(median_mark)]
fails <- 0L
say <- function(ok, msg) {
  # An NA verdict is a FAILED check, not a crash and not a pass. `if (!NA)`
  # errors, which used to kill the script at check 1 and take checks 2-5 with
  # it, reporting nothing about the four it never ran.
  ok <- isTRUE(ok)
  if (!ok) fails <<- fails + 1L
  cat(sprintf("  [%s] %s\n", if (ok) "PASS" else "FAIL", msg))
}

# Every check below filters, and a filter over an empty or all-NA column matches
# nothing and reports zero violations -- which prints as PASS. That is the exact
# shape of the vacuous guards this repo has shipped before, so the inputs the
# checks depend on are verified to EXIST before any of them runs. These are
# stopifnot, not say(): if the card is empty or a column never populated, the
# checks below are meaningless rather than failing, and should not print at all.
stopifnot(
  "prediction file is empty" = nrow(pre) > 0L,
  "no events in the prediction file" = uniqueN(pre$event_id) > 0L,
  "columns the checks read are missing" =
    all(c("p_gold", "median_rank", "median_mark") %in% names(pre))
)
for (col in c("p_gold", "median_rank", "median_mark")) {
  cov <- mean(is.finite(pre[[col]]))
  if (cov < 0.5) stop(sprintf(
    "`%s` is finite for only %.1f%% of rows -- the checks that read it would pass vacuously",
    col, 100 * cov))
}

cat("card generated:", as.character(unique(pre$generated_at))[1],
    "| cutoff:", as.character(unique(pre$cutoff))[1], "\n")
cat(sprintf("events: %d | athletes: %s\n\n", uniqueN(pre$event_id),
            format(nrow(pre), big.mark = ",")))

cat("1. p_gold ranks with predicted performance\n")
ag <- pre[is.finite(perf_pred), .(n = .N,
      rho = if (.N > 2) suppressWarnings(cor(p_gold, perf_pred, method = "spearman")) else NA_real_),
      by = event_id][!is.na(rho)]
say(all(ag$rho > 0.4), sprintf("min rho %.3f over %d events (worst: %s)",
    min(ag$rho), nrow(ag), ag[which.min(rho)]$event_id))
say(median(ag$rho) > 0.8, sprintf("median rho %.3f", median(ag$rho)))

cat("\n2. nobody is paid for their own uncertainty\n")
pre[, favrank := frank(-p_gold, ties.method = "first"), by = event_id]
# A data.table filter drops NA rather than matching it, so `median_rank > 10` is
# silently FALSE for a row whose median_rank never got populated -- and this
# check, the one the file exists for, would report zero violations. Any top-3
# favourite without a median_rank is therefore counted as unverifiable, which
# fails, rather than quietly passing.
unrank <- pre[favrank <= 3 & !is.finite(median_rank)]
say(nrow(unrank) == 0, sprintf("%d top-3 favourites have no median_rank to check", nrow(unrank)))
bad <- pre[favrank <= 3 & median_rank > 10 & p_gold > 0.08]
say(nrow(bad) == 0, sprintf("%d top-3 favourites with median finish outside the top 10 and p_gold > 8%%", nrow(bad)))
if (nrow(bad)) print(bad[order(-p_gold), .(event_id, athlete_name, p_gold = round(p_gold,3),
                                           median_rank, median_mark = round(median_mark,2))])

cat("\n3. predicted marks are physically plausible\n")
lim <- data.table(
  event_id = c("AT-100Metres-M","AT-100Metres-W","AT-Mile-M","AT-LongJump-M","AT-ShotPut-W",
               "SW-100mFreestyle-M","SW-50mFreestyle-M"),
  lo = c(9.4, 10.2, 210, 7.0, 14.0, 46.0, 20.5),
  hi = c(10.8, 11.8, 260, 9.0, 21.0, 53.0, 24.0))
# Applied to the TOP 5 only -- those are what appears on the card. A Commonwealth
# entry list legitimately includes a 12.5s women's 100m from a small federation,
# so banding the whole field flags real athletes and says nothing about the model.
chk <- merge(pre[favrank <= 5, .(event_id, athlete_name, median_mark)], lim, by = "event_id")
oob <- chk[is.finite(median_mark) & (median_mark < lo | median_mark > hi)]
say(nrow(oob) == 0, sprintf("%d predicted marks outside a plausible band for their event", nrow(oob)))
if (nrow(oob)) print(head(oob[order(event_id)], 12))

cat("\n4. every event has a coherent field\n")
ev <- pre[, .(n = .N, psum = sum(p_gold), top = max(p_gold)), by = event_id]
say(all(ev$n >= 3), sprintf("smallest field %d (%s)", min(ev$n), ev[which.min(n)]$event_id))
say(all(abs(ev$psum - 1) < 0.02), sprintf("gold probabilities sum to 1 (worst deviation %.4f)",
                                          max(abs(ev$psum - 1))))
if ("p_medal" %in% names(pre)) {
  ev_m <- pre[, .(dev = abs(sum(p_medal) - min(3, .N))), by = event_id]
  say(all(ev_m$dev < 0.02), sprintf("medal probabilities sum to min(3, n) (worst deviation %.4f)",
                                    max(ev_m$dev)))
}
if ("p_top8" %in% names(pre)) {
  ev_8 <- pre[, .(dev = abs(sum(p_top8) - min(8, .N))), by = event_id]
  say(all(ev_8$dev < 0.02), sprintf("top-8 probabilities sum to min(8, n) (worst deviation %.4f)",
                                    max(ev_8$dev)))
}
say(all(ev$top < 0.99), sprintf("no event is a certainty (max favourite %.3f in %s)",
                                max(ev$top), ev[which.max(top)]$event_id))

cat("\n5. the specific case this file exists for\n")
v <- pre[grepl("VENCATASAMY", athlete_name, ignore.case = TRUE)]
if (nrow(v)) {
  say(all(v$favrank > 5), sprintf("Vencatasamy is our #%s on a %.2f (was #2 at 19.2%% on a 10.97)",
                                  paste(v$favrank, collapse=","), v$median_mark[1]))
} else cat("  (not in the field)\n")

cat(sprintf("\n%s: %d check%s failed\n", if (fails == 0L) "ALL CLEAR" else "PROBLEMS",
            fails, if (fails == 1L) "" else "s"))
if (fails > 0L) quit(status = 1)
