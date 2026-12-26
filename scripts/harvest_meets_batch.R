# Harvest many meets in ONE R session.
#
# WHY. A fresh Rscript per meet pays the package load and the lookup of the
# results page's request id every time. In one session both happen once: citius
# is loaded by the first meet and athletics_calendar_results() keeps the id,
# looking it up again by itself if the site is redeployed mid-run.
#
# WHAT IT DOES NOT CHANGE. It sources harvest_wa_results.R per meet rather than
# reimplementing it, so the output file and every guard in that script are the
# same as a standalone run.
#
# Usage:
#   Rscript citiusdata/scripts/harvest_meets_batch.R <ids_file>
#     <ids_file>  one competition_id per line, relative to citiusdata/data
#   CITIUS_BATCH_LIMIT=50   stop after N meets (smoke test)
#   CITIUS_BATCH_WORKERS=6  parallel workers; 1 (default) is serial. The job
#                           waits on the network, not the CPU. Not timed since
#                           the source changed on 2026-12-22.
#   CITIUS_BATCH_ROUND=100  meets per worker per round (parallel only). Results
#                           are already safe per meet on disk; the round only
#                           controls how often progress prints.

VERSE <- here::here()
suppressMessages({library(data.table); library(cli)})
D       <- file.path(VERSE, "citiusdata", "data")
SCRIPTS <- file.path(VERSE, "citiusdata", "scripts")
HARVEST <- file.path(SCRIPTS, "harvest_wa_results.R")

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) cli_abort("Give a file of competition_ids, one per line.")
ids <- trimws(readLines(file.path(D, args[[1]])))
ids <- ids[nzchar(ids)]
LIMIT <- suppressWarnings(as.integer(Sys.getenv("CITIUS_BATCH_LIMIT", "")))
if (!is.na(LIMIT) && LIMIT > 0) ids <- head(ids, LIMIT)

# Already on disk = already done. Same resumability the PowerShell runner had,
# kept because a 4,949-meet job will be interrupted at least once.
done <- file.exists(file.path(D, paste0(ids, "_raw_results.rds")))
if (any(done)) cli_alert_info("{sum(done)} of {length(ids)} already harvested; skipping those.")
todo <- ids[!done]
if (!length(todo)) { cli_alert_success("Nothing to do."); quit(status = 0) }

N_WORKERS <- as.integer(Sys.getenv("CITIUS_BATCH_WORKERS", "1"))
if (is.na(N_WORKERS) || N_WORKERS < 1L) N_WORKERS <- 1L

t_start <- Sys.time()
cli_h1("Batch harvest: {length(todo)} meet{?s}{if (N_WORKERS > 1) paste0(', ', N_WORKERS, ' workers') else ''}")

# ---- PARALLEL PATH -----------------------------------------------------------
# This job is LATENCY bound, not CPU bound: nearly all of a meet's time is spent
# waiting on World Athletics.
#
# Memory is NOT the constraint here, unlike the backtest: a worker holds one
# meet's JSON, not a corpus. That is why this can run when an arm cannot.
#
# RUN IN ROUNDS rather than one parLapply over everything. Same lesson the
# backtest learned today: parLapply returns nothing until the whole call
# finishes, so a single call over 4,949 meets would print no progress for hours
# and read exactly like a hang. Per-meet results are already safe -- the
# harvester writes <cid>_raw_results.rds itself and the `done` filter above
# skips them on a re-run -- so a kill costs only the meets in flight.
if (N_WORKERS > 1L) {
  PER_WORKER <- as.integer(Sys.getenv("CITIUS_BATCH_ROUND", "100"))
  if (is.na(PER_WORKER) || PER_WORKER < 1L) PER_WORKER <- 100L
  round_size <- N_WORKERS * PER_WORKER
  rounds <- split(todo, ceiling(seq_along(todo) / round_size))

  .worker <- function(chunk, HARVEST) {
    suppressMessages({library(data.table); library(cli)})
    good <- character(0); bad <- character(0); why <- character(0)
    for (cid in chunk) {
      Sys.setenv(CITIUS_COMP = cid, CITIUS_MEET = cid)
      r <- tryCatch({ local(source(HARVEST, local = TRUE)); "" },
                    error = function(e) conditionMessage(e))
      if (identical(r, "")) good <- c(good, cid) else {
        bad <- c(bad, cid); why <- c(why, sprintf("%s: %s", cid, r))
      }
    }
    list(ok = good, bad = bad, why = why)
  }

  cl <- parallel::makeCluster(N_WORKERS)
  ok <- 0L; fail <- 0L; failed_ids <- character(0); seen <- 0L
  tryCatch({
    for (rd in rounds) {
      parts <- split(rd, seq_along(rd) %% N_WORKERS)
      res <- parallel::parLapply(cl, parts, .worker, HARVEST = HARVEST)
      for (p in res) {
        ok <- ok + length(p$ok); fail <- fail + length(p$bad)
        failed_ids <- c(failed_ids, p$bad)
        for (w in p$why) cli_alert_danger("{w}")
      }
      seen <- seen + length(rd)
      el <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
      cli_alert_info(paste0("{seen}/{length(todo)}  ok={ok} fail={fail}  ",
                            "{round(el,1)}m elapsed, {round(el*60/seen,2)}s/meet, ",
                            "~{round(el/seen*(length(todo)-seen),1)}m left"))
    }
  }, finally = parallel::stopCluster(cl))

  el <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
  cli_h2("Done")
  cli_alert_success("{ok} ok, {fail} failed, of {length(todo)} in {round(el,1)} min ({round(el*60/max(1,length(todo)),2)}s/meet)")
  if (length(failed_ids)) {
    f <- file.path(D, "harvest_batch_failed_ids.txt")
    writeLines(failed_ids, f)
    cli_alert_warning("Failed ids written to {.file {basename(f)}} -- re-run the batch against that file.")
  }
  quit(status = 0)
}
# ---- SERIAL PATH (default, unchanged) ---------------------------------------

ok <- 0L; fail <- 0L; failed_ids <- character(0)
for (i in seq_along(todo)) {
  cid <- todo[i]

  Sys.setenv(CITIUS_COMP = cid, CITIUS_MEET = cid)
  t0 <- Sys.time()
  # local() so one meet's top-level objects cannot leak into the next.
  res <- tryCatch({
    local(source(HARVEST, local = TRUE)); TRUE
  }, error = function(e) { cli_alert_danger("{cid}: {conditionMessage(e)}"); FALSE })
  secs <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)

  if (isTRUE(res)) ok <- ok + 1L else { fail <- fail + 1L; failed_ids <- c(failed_ids, cid) }
  if (i %% 25L == 0L || i == length(todo)) {
    el <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
    rate <- el / i
    cli_alert_info(paste0("{i}/{length(todo)}  ok={ok} fail={fail}  ",
                          "{round(el,1)}m elapsed, {round(rate*60,1)}s/meet, ",
                          "~{round(rate*(length(todo)-i),1)}m left"))
  }
}

el <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
cli_h2("Done")
cli_alert_success("{ok} ok, {fail} failed, of {length(todo)} in {round(el,1)} min ({round(el*60/max(1,length(todo)),2)}s/meet)")
if (length(failed_ids)) {
  f <- file.path(D, "harvest_batch_failed_ids.txt")
  writeLines(failed_ids, f)
  cli_alert_warning("Failed ids written to {.file {basename(f)}} -- re-run the batch against that file.")
}
