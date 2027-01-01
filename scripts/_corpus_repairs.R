# Reusable, pure corpus repair helpers for athletics_corpus.
#
# Surfaced by the Dec 2026 citius#55 audit:
#   1. recover_missing_event_ids(): rows harvested before an event was added to
#      citius_events() (3000 Metres, Mile, 60m, 60mH, Half Marathon, 10km Road,
#      Heptathlon, Pentathlon, Weight Throw, etc.) still carry event_id = NA.
#      Worse, Heptathlon (480), Pentathlon (524) and Weight Throw (924) carried
#      backwards-signed perf (< 0) from when orientation was missing. Re-running
#      citius::match_event() on NA rows recovers event_id, refreshes orientation
#      and is_technical, and unconditionally recomputes perf on recovered rows
#      so running it before dedupe & add_race_key() also preserves authoritative
#      race_keys.
#   2. backfill_missing_race_codes(): fills race_code = NA strictly from exact,
#      unambiguous World Athletics per-result `category` rows in wa_careers (e.g.
#      Meeting de Paris 7155407 where Kipyegon's 2023-06-09 5000m WR 14:05.20
#      was GW while 66 support/national rows in the same meet were F/A). NEVER
#      copies meet_code or meet_tier into race_code (docs/reference/tier-terminology.md).

.VALID_WA_RACE_CODES <- c("OW", "GL", "GW", "DF", "A", "B", "C", "D", "E", "F")

.strip_leading_zeros <- function(x) {
  x <- as.character(x)
  ok <- !is.na(x) & grepl("^0+[0-9]", x)
  if (any(ok)) x[ok] <- sub("^0+(?=[0-9])", "", x[ok], perl = TRUE)
  x
}

.norm_wa_disc <- function(x) {
  x <- trimws(as.character(x))
  sub("^(Men's|Women's|Mixed)\\s+", "", x, ignore.case = TRUE)
}

recover_missing_event_ids <- function(dt, events_tbl = citius::citius_events()) {
  stopifnot(data.table::is.data.table(dt))
  req <- c("event_id", "discipline", "sex")
  miss <- setdiff(req, names(dt))
  if (length(miss)) {
    stop(sprintf("recover_missing_event_ids: missing column(s): %s",
                 paste(miss, collapse = ", ")), call. = FALSE)
  }

  na_idx <- which(is.na(dt$event_id) & !is.na(dt$discipline) & !is.na(dt$sex) &
                    nzchar(trimws(as.character(dt$discipline))) &
                    nzchar(trimws(as.character(dt$sex))))
  if (!length(na_idx)) {
    data.table::setattr(dt, "event_id_recovery", list(
      n_recovered = 0L, n_perf_recomputed = 0L, n_perf_sign_flipped = 0L,
      by_discipline = data.table::data.table(discipline = character(), N = integer())
    ))
    return(dt)
  }

  # Match on unique (discipline, sex) pairs to stay fast and low-RAM on 8M rows.
  uniq_pairs <- unique(dt[na_idx, .(discipline, sex)])
  uniq_pairs[, .new_eid := citius::match_event(discipline, sex)]
  uniq_pairs <- uniq_pairs[!is.na(.new_eid)]

  if (!nrow(uniq_pairs)) {
    data.table::setattr(dt, "event_id_recovery", list(
      n_recovered = 0L, n_perf_recomputed = 0L, n_perf_sign_flipped = 0L,
      by_discipline = data.table::data.table(discipline = character(), N = integer())
    ))
    return(dt)
  }

  matched <- uniq_pairs[dt[na_idx, .(discipline, sex)], on = .(discipline, sex), .new_eid]
  hit_rel <- which(!is.na(matched))
  hit_idx <- na_idx[hit_rel]
  new_eids <- matched[hit_rel]

  # Double-check invariant: never overwrite an existing non-NA event_id.
  stopifnot(all(is.na(dt$event_id[hit_idx])))
  data.table::set(dt, i = hit_idx, j = "event_id", value = new_eids)

  ev <- data.table::as.data.table(events_tbl)
  ev_pos <- match(new_eids, ev$event_id)
  if ("orientation" %in% names(dt)) {
    new_ori <- as.numeric(ev$orientation[ev_pos])
    data.table::set(dt, i = hit_idx, j = "orientation", value = new_ori)
  }
  if ("is_technical" %in% names(dt) && "technical" %in% names(ev)) {
    new_tech <- as.logical(ev$technical[ev_pos])
    data.table::set(dt, i = hit_idx, j = "is_technical", value = new_tech)
  }

  n_perf_recomputed <- 0L
  n_perf_sign_flipped <- 0L
  if (all(c("mark", "perf", "orientation") %in% names(dt))) {
    mk <- as.numeric(dt$mark[hit_idx])
    ori <- as.numeric(ev$orientation[ev_pos])
    valid_mk <- !is.na(mk) & is.finite(mk) & mk > 0 & !is.na(ori)
    if (any(valid_mk)) {
      old_p <- as.numeric(dt$perf[hit_idx[valid_mk]])
      new_p <- citius::to_perf(mk[valid_mk], ori[valid_mk])
      n_perf_sign_flipped <- sum(!is.na(old_p) & is.finite(old_p) & (old_p * new_p < 0))
      data.table::set(dt, i = hit_idx[valid_mk], j = "perf", value = new_p)
      n_perf_recomputed <- sum(valid_mk)
    }
  }

  by_disc <- dt[hit_idx, .N, by = discipline][order(-N)]
  data.table::setattr(dt, "event_id_recovery", list(
    n_recovered = length(hit_idx),
    n_perf_recomputed = n_perf_recomputed,
    n_perf_sign_flipped = n_perf_sign_flipped,
    by_discipline = by_disc
  ))
  dt
}


backfill_missing_race_codes <- function(dt, wa_careers,
                                        valid_codes = .VALID_WA_RACE_CODES) {
  stopifnot(data.table::is.data.table(dt))
  req_dt <- c("athlete_id", "competition_id", "date", "event_id",
              "discipline", "mark_string", "race_code")
  miss_dt <- setdiff(req_dt, names(dt))
  if (length(miss_dt)) {
    stop(sprintf("backfill_missing_race_codes: dt missing column(s): %s",
                 paste(miss_dt, collapse = ", ")), call. = FALSE)
  }

  na_idx <- which(is.na(dt$race_code) & !is.na(dt$competition_id) & !is.na(dt$date))
  if (!length(na_idx) || is.null(wa_careers) || !nrow(wa_careers)) {
    data.table::setattr(dt, "race_code_backfill", list(
      n_input_na = sum(is.na(dt$race_code)),
      n_pass1_exact = 0L, n_pass2_ath_event = 0L,
      n_pass3_ath_disc = 0L, n_pass4_race_uniq = 0L,
      n_filled_total = 0L, n_still_na = sum(is.na(dt$race_code))
    ))
    return(dt)
  }

  wc <- data.table::as.data.table(wa_careers)
  req_wc <- c("athlete_id", "competition_id", "date", "discipline", "category")
  miss_wc <- setdiff(req_wc, names(wc))
  if (length(miss_wc)) {
    stop(sprintf("backfill_missing_race_codes: wa_careers missing column(s): %s",
                 paste(miss_wc, collapse = ", ")), call. = FALSE)
  }

  target_cids <- unique(as.character(dt$competition_id[na_idx]))
  wc_sub <- wc[!is.na(competition_id) & !is.na(category) & !is.na(date)]
  wc_sub <- wc_sub[as.character(competition_id) %chin% target_cids]
  wc_sub[, .cat := trimws(as.character(category))]
  wc_sub <- wc_sub[.cat %chin% valid_codes]
  if (!nrow(wc_sub)) {
    data.table::setattr(dt, "race_code_backfill", list(
      n_input_na = sum(is.na(dt$race_code)),
      n_pass1_exact = 0L, n_pass2_ath_event = 0L,
      n_pass3_ath_disc = 0L, n_pass4_race_uniq = 0L,
      n_filled_total = 0L, n_still_na = sum(is.na(dt$race_code))
    ))
    return(dt)
  }

  wc_sub[, `:=`(
    .aid = .strip_leading_zeros(athlete_id),
    .cid = as.character(competition_id),
    .dt  = as.Date(date),
    .eid = if ("event_id" %in% names(wc_sub)) as.character(event_id) else NA_character_,
    .dn  = .norm_wa_disc(discipline),
    .ms  = if ("mark_string" %in% names(wc_sub)) trimws(as.character(mark_string)) else NA_character_
  )]

  sub <- data.table::data.table(
    .row = na_idx,
    .aid = .strip_leading_zeros(dt$athlete_id[na_idx]),
    .cid = as.character(dt$competition_id[na_idx]),
    .dt  = as.Date(dt$date[na_idx]),
    .eid = as.character(dt$event_id[na_idx]),
    .dn  = .norm_wa_disc(dt$discipline[na_idx]),
    .ms  = trimws(as.character(dt$mark_string[na_idx])),
    .rc  = NA_character_
  )

  uniq_cat <- function(x, keys) {
    g <- x[, .(n_cat = data.table::uniqueN(.cat), .val = .cat[1L]), by = keys]
    g[n_cat == 1L, c(keys, ".val"), with = FALSE]
  }

  # Pass 1: exact (athlete_id, competition_id, date, event_id, mark_string)
  k1 <- c(".aid", ".cid", ".dt", ".eid", ".ms")
  m1 <- uniq_cat(wc_sub[!is.na(.eid) & !is.na(.ms)], k1)
  if (nrow(m1)) {
    v1 <- m1[sub, on = k1, .val]
    hit1 <- is.na(sub$.rc) & !is.na(v1)
    sub[hit1, .rc := v1[hit1]]
  }
  n1 <- sum(!is.na(sub$.rc))

  # Pass 2: (athlete_id, competition_id, date, event_id)
  k2 <- c(".aid", ".cid", ".dt", ".eid")
  m2 <- uniq_cat(wc_sub[!is.na(.eid)], k2)
  if (nrow(m2)) {
    v2 <- m2[sub, on = k2, .val]
    hit2 <- is.na(sub$.rc) & !is.na(v2)
    sub[hit2, .rc := v2[hit2]]
  }
  n2 <- sum(!is.na(sub$.rc)) - n1

  # Pass 3: (athlete_id, competition_id, date, normalized discipline)
  k3 <- c(".aid", ".cid", ".dt", ".dn")
  m3 <- uniq_cat(wc_sub[!is.na(.dn)], k3)
  if (nrow(m3)) {
    v3 <- m3[sub, on = k3, .val]
    hit3 <- is.na(sub$.rc) & !is.na(v3)
    sub[hit3, .rc := v3[hit3]]
  }
  n3 <- sum(!is.na(sub$.rc)) - n1 - n2

  # Pass 4: unanimous same-(competition_id, date, event_id / discipline) across
  # all wa_careers athletes in that exact race (covers non-career athletes).
  k4a <- c(".cid", ".dt", ".eid")
  m4a <- uniq_cat(wc_sub[!is.na(.eid)], k4a)
  if (nrow(m4a)) {
    v4a <- m4a[sub, on = k4a, .val]
    hit4a <- is.na(sub$.rc) & !is.na(v4a)
    sub[hit4a, .rc := v4a[hit4a]]
  }
  k4b <- c(".cid", ".dt", ".dn")
  m4b <- uniq_cat(wc_sub[!is.na(.dn)], k4b)
  if (nrow(m4b)) {
    v4b <- m4b[sub, on = k4b, .val]
    hit4b <- is.na(sub$.rc) & !is.na(v4b)
    sub[hit4b, .rc := v4b[hit4b]]
  }
  n4 <- sum(!is.na(sub$.rc)) - n1 - n2 - n3

  filled <- sub[!is.na(.rc)]
  if (nrow(filled)) {
    stopifnot(all(is.na(dt$race_code[filled$.row])))
    data.table::set(dt, i = filled$.row, j = "race_code", value = filled$.rc)
  }

  data.table::setattr(dt, "race_code_backfill", list(
    n_input_na = length(na_idx),
    n_pass1_exact = n1,
    n_pass2_ath_event = n2,
    n_pass3_ath_disc = n3,
    n_pass4_race_uniq = n4,
    n_filled_total = nrow(filled),
    n_still_na = sum(is.na(dt$race_code))
  ))
  dt
}


# Guarded swimming course detection & SCM->LCM conversion.
#
# Why this wraps/guards rather than blindly calling citius::convert_swimming_to_lcm()
# directly on swimming_corpus.parquet (audited 2026-12-31, citius#55 follow-up):
#   1. citius::detect_swimming_scm() lets comp_name regexes override explicit
#      course == "LCM", which falsely flagged 12,353 Swim England LCM rows whose
#      club names contain "SC" (e.g. "Guildford City SC L3 Summer Open Meet").
#   2. Bare `world cup` matched 22,209 genuine 50m LCM World Cup rows (2015, 2019,
#      2023 Berlin/Athens/Budapest, plus two 2018 LCM legs; med_diff -0.002 to
#      -0.016, 0 swims over verified-LCM ceiling).
#   3. Bare `\bisl\b` matched Icelandic 50m championships ("IM50 The ISL
#      Championship", "ISL Championship 2024"; med_diff -0.007 / +0.004).
#   4. `ncaa` / `scy` / `25 yard` are SCY (~10-12% faster, med_diff +0.043..+0.057),
#      not SCM (~3.2%). Applying the 25m offset silently leaves them biased.
#   5. citius::convert_swimming_to_lcm() clamps course_offset to [0.018, 0.050],
#      distorting SW-50mButterfly-W (measured 0.0111 over 5,367 pairs -> 0.018),
#      SW-50mButterfly-M (0.0172 -> 0.018) and SW-100mButterfly-W (0.0175 -> 0.018).
#   6. Mixed-course meets sharing one competition_id (e.g. "Open Arena Grand Prix":
#      9 over-WR swims, n_cmp = 731, med_diff = -0.0015) would have hundreds of
#      50m swims shifted if flagged on WR-ceiling alone.
clean_swimming_courses <- function(dt,
                                   course_offsets = NULL,
                                   wr_margin = 0.006,
                                   emp_threshold = 0.017,
                                   mixed_floor = 0.010,
                                   min_cmp = 5L) {
  stopifnot(data.table::is.data.table(dt))
  req <- c("event_id", "perf")
  miss <- setdiff(req, names(dt))
  if (length(miss)) {
    stop(sprintf("clean_swimming_courses: missing column(s): %s",
                 paste(miss, collapse = ", ")), call. = FALSE)
  }

  n <- nrow(dt)
  if (!n) {
    dt[, `:=`(course_inferred = character(), is_scm = logical(),
              is_scy = logical(), perf_lc = numeric(),
              course_adjusted = logical())]
    return(dt)
  }

  if (!is.null(course_offsets)) {
    co <- data.table::as.data.table(course_offsets)
    if (!all(c("event_id", "offset") %in% names(co))) {
      stop("clean_swimming_courses: course_offsets needs event_id and offset", call. = FALSE)
    }
    if ("course_offset" %in% names(dt)) dt[, course_offset := NULL]
    dt[co[, .(event_id, offset)], on = "event_id", course_offset := i.offset]
  } else if (!"course_offset" %in% names(dt)) {
    dt[, course_offset := NA_real_]
  }

  course_u <- if ("course" %in% names(dt)) toupper(trimws(as.character(dt$course))) else rep("", n)
  course_u[is.na(course_u)] <- ""
  cname <- if ("comp_name" %in% names(dt)) as.character(dt$comp_name) else rep("", n)
  cname[is.na(cname)] <- ""

  # Explicit feed tags are authoritative and never overridden by meet-name regexes.
  exp_lcm <- course_u == "LCM"
  exp_scm <- course_u == "SCM"
  exp_scy <- course_u == "SCY"
  untag   <- !(exp_lcm | exp_scm | exp_scy)

  # Unambiguous name patterns applied ONLY to untagged rows.
  scm_pat <- "\\(25m\\)|\\b25\\s*m\\b|short\\s*course|\\(sc\\)|international\\s*swimming\\s*league"
  lcm_pat <- "\\(50m\\)|\\b50\\s*m\\b|long\\s*course|olympic\\s*games|world\\s*aquatics\\s*championships|fina\\s*world\\s*championships|commonwealth\\s*games|pan\\s*pacific"
  scy_pat <- "\\bncaa\\b|25\\s*yard|\\bscy\\b"
  mix_pat <- "25\\s*m\\s*heats.*50\\s*m\\s*finals|50\\s*m\\s*heats.*25\\s*m\\s*finals"

  name_mix <- untag & grepl(mix_pat, cname, ignore.case = TRUE, perl = TRUE)
  name_scy <- untag & !name_mix & grepl(scy_pat, cname, ignore.case = TRUE, perl = TRUE)
  name_lcm <- untag & !name_mix & !name_scy & grepl(lcm_pat, cname, ignore.case = TRUE, perl = TRUE)
  name_scm <- untag & !name_mix & !name_scy & !name_lcm & grepl(scm_pat, cname, ignore.case = TRUE, perl = TRUE)

  # Reference LCM pool for empirical checks: explicit LCM + unambiguous LCM meets.
  ref_lcm <- (exp_lcm | name_lcm) & is.finite(dt$perf)

  emp_scm_cids <- character(0)
  mixed_cids   <- character(0)
  emp_lcm_cids <- character(0)

  if ("competition_id" %in% names(dt) && any(ref_lcm)) {
    cid_chr <- as.character(dt$competition_id)
    id_col <- if ("person_id" %in% names(dt)) {
      "person_id"
    } else if ("athlete_id" %in% names(dt)) {
      "athlete_id"
    } else {
      NULL
    }

    wr_tbl <- dt[ref_lcm, .(wr_ceil = max(perf, na.rm = TRUE)), by = event_id]
    wr_vec <- wr_tbl$wr_ceil[match(dt$event_id, wr_tbl$event_id)]

    # Candidate untagged competitions for empirical resolution (includes World Cup,
    # bare "SC", bare "ISL", and completely unlabelled meets).
    cand_idx <- which(untag & !name_mix & !name_scy & !name_lcm & !name_scm &
                        !is.na(cid_chr) & nzchar(cid_chr) & is.finite(dt$perf))
    if (length(cand_idx)) {
      cand <- data.table::data.table(
        .cid = cid_chr[cand_idx],
        event_id = dt$event_id[cand_idx],
        perf = dt$perf[cand_idx],
        over_wr = is.finite(wr_vec[cand_idx]) & (dt$perf[cand_idx] > wr_vec[cand_idx] + wr_margin)
      )
      if (!is.null(id_col)) {
        cand[, .aid := dt[[id_col]][cand_idx]]
        sw_lcm <- dt[ref_lcm, .(ath_lcm_med = stats::median(perf, na.rm = TRUE)),
                     by = c(id_col, "event_id")]
        data.table::setnames(sw_lcm, id_col, ".aid")
        cand[sw_lcm, on = c(".aid", "event_id"), diff_lcm := perf - i.ath_lcm_med]
      } else {
        cand[, diff_lcm := NA_real_]
      }

      cd <- cand[, .(
        n_rows = .N,
        n_over_wr = sum(over_wr, na.rm = TRUE),
        n_cmp = sum(is.finite(diff_lcm)),
        med_diff = if (any(is.finite(diff_lcm))) stats::median(diff_lcm[is.finite(diff_lcm)]) else NA_real_
      ), by = .cid]

      is_emp_resid <- cd$n_cmp >= as.integer(min_cmp) & is.finite(cd$med_diff) &
        cd$med_diff >= emp_threshold
      is_emp_wr_clean <- cd$n_over_wr > 0L &
        (cd$n_cmp < as.integer(min_cmp) | (is.finite(cd$med_diff) & cd$med_diff >= mixed_floor))
      is_mixed <- cd$n_over_wr > 0L & cd$n_cmp >= as.integer(min_cmp) &
        is.finite(cd$med_diff) & cd$med_diff < mixed_floor
      is_emp_lcm <- !is_emp_resid & !is_emp_wr_clean & !is_mixed &
        cd$n_cmp >= as.integer(min_cmp) & is.finite(cd$med_diff) & cd$med_diff < emp_threshold

      emp_scm_cids <- cd[is_emp_resid | is_emp_wr_clean, .cid]
      mixed_cids   <- cd[is_mixed, .cid]
      emp_lcm_cids <- cd[is_emp_lcm, .cid]
    }
  }

  cid_all <- if ("competition_id" %in% names(dt)) as.character(dt$competition_id) else rep(NA_character_, n)
  emp_scm <- untag & !name_mix & !name_scy & !name_lcm & !name_scm & !is.na(cid_all) & (cid_all %chin% emp_scm_cids)
  emp_mix <- untag & !name_mix & !name_scy & !name_lcm & !name_scm & !is.na(cid_all) & (cid_all %chin% mixed_cids)
  emp_lcm <- untag & !name_mix & !name_scy & !name_lcm & !name_scm & !is.na(cid_all) & (cid_all %chin% emp_lcm_cids)

  is_scm_vec <- exp_scm | name_scm | emp_scm
  is_scy_vec <- exp_scy | name_scy
  ci <- rep(NA_character_, n)
  ci[exp_lcm | name_lcm | emp_lcm] <- "LCM"
  ci[is_scm_vec] <- "SCM"
  ci[is_scy_vec] <- "SCY"
  ci[name_mix | emp_mix] <- "UNCERTAIN"

  # Apply exact UNCLAMPED measured course_offset (never distort 50m/100m Fly).
  # Events with no measured offset (e.g. SCM-only SW-100mIndividualMedley) remain
  # unadjusted and flagged (course_adjusted = FALSE).
  adj <- is_scm_vec & is.finite(dt$perf) & is.finite(dt$course_offset)
  dt[, `:=`(
    course_inferred = ci,
    is_scm = is_scm_vec,
    is_scy = is_scy_vec,
    perf_lc = perf,
    course_adjusted = adj
  )]
  if (any(adj)) dt[adj, perf_lc := perf - course_offset]

  data.table::setattr(dt, "swimming_course_audit", list(
    n_total = n,
    n_exp_scm = sum(exp_scm),
    n_exp_lcm = sum(exp_lcm),
    n_exp_scy = sum(exp_scy),
    n_name_scm = sum(name_scm),
    n_name_lcm = sum(name_lcm),
    n_name_scy = sum(name_scy),
    n_emp_scm = sum(emp_scm),
    n_emp_lcm = sum(emp_lcm),
    n_uncertain = sum(name_mix | emp_mix),
    n_unresolved_na = sum(is.na(ci)),
    n_adjusted = sum(adj),
    n_scm_no_offset = sum(is_scm_vec & !is.finite(dt$course_offset)),
    n_emp_scm_comps = length(emp_scm_cids),
    n_mixed_comps = length(mixed_cids)
  ))
  dt
}
