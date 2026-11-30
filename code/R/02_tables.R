## ==========================================================================
## NCD-J-01  The tables of the report that the engine bundle does not hold
##
## Why this file exists: the published edition (3 July 2026) reads 19 objects that the aggregate bundle on disk
## (cancer_jkn_aggregates.rds, engine run of 18 July 2026) does not contain, and no script kept in the folder computes
## them: the July expansion was run by a script that was never saved. Without them the render stops at
## "Error in data.frame(): arguments imply differing number of rows: 3, 0" (the Riskesdas chunk). Each object is rebuilt
## below from what the folder holds, in one of three ways, and the way is stated on the object:
##   computed   from the bundle itself (service deserts, SES gradient, concentration indices, consistency checks) or from
##              the Riskesdas 2018 survey (R/00_riskesdas.R); each reproduces the value printed in the 3 July edition;
##   carried    the value printed in the 3 July edition, kept as data in data/frozen/published_2026-07-03/ because the
##              code that made it was lost and the claim rows are needed to recompute it (age-standardised ratio,
##              30-day readmission, referral gate, late-presentation proxies);
##   raw        recomputed from raw claim rows as soon as data/raw/ exists (R/03_raw.R), which replaces the carried values.
##
## Input : list A (aggregate tables of the engine, canonical Indonesian category labels), A$pt (one row per patient).
## Output: A with the objects added. Nothing is written.
## ==========================================================================

## ---- E3 service deserts: patients served per 1,000 provincial JKN members; ratio = best province / this one ---------
## The printed table ranks by the per-100k rate rounded to a whole number, so the rate is rounded the same way here.
A$service_deserts <- A$served_rate_prov |>
  dplyr::filter(!grepl("diketahui", prov_name, ignore.case = TRUE)) |>
  dplyr::transmute(prov, prov_name, island, served_wt = ca_wt, member_wt = genpop_wt,
                   per_1000 = round(ca_wt / genpop_wt * 1e5) / 100) |>
  dplyr::mutate(ratio_vs_best = max(per_1000) / per_1000) |>
  dplyr::arrange(per_1000, prov)

## ---- I5 socio-economic gradient: ever inpatient by JKN segment (chi-square on patients, weights in the %) ----------
## I6 concentration indices: the socio-economic rank is the JKN segment (claims carry no household wealth), ordered
## PBI APBN < PBI APBD < PBPU < PPU < Bukan Pekerja. Fractional rank = cumulative weighted share of the segment's mid-point;
## CI = 2 cov_w(h, rank) / mean_w(h). The method needs the canonical Indonesian segment labels, so it is run here, before
## any English relabelling (an unrecognised segment label would silently drop out and change the index).
SEG_ORDER <- c("PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU", "Bukan Pekerja")
conc_index <- function(h, seg, w) {
  r  <- match(seg, SEG_ORDER); ok <- !is.na(r) & !is.na(h) & !is.na(w)
  h <- h[ok]; w <- w[ok]; r <- r[ok]
  g  <- tapply(w, r, sum); fr <- (cumsum(g) - g / 2) / sum(g)         # mid-point rank of each segment
  fr <- unname(fr[as.character(r)]); mu <- sum(w * h) / sum(w)
  unname(2 * sum(w * (h - mu) * (fr - sum(w * fr) / sum(w))) / sum(w) / mu)
}
local({
  d  <- A$pt[A$pt$seg_lab %in% SEG_ORDER, ]
  tb <- table(d$seg_lab, d$any_inp)
  ct <- suppressWarnings(stats::chisq.test(tb))
  tab <- d |> dplyr::group_by(seg = seg_lab) |>
    dplyr::summarise(n = dplyr::n(), pct_pos = round(100 * stats::weighted.mean(any_inp, w), 1), .groups = "drop")
  A$ses_gradient_inp <<- list(
    chisq = unname(ct$statistic), df = unname(ct$parameter), p_value = ct$p.value,
    cramers_v = unname(sqrt(ct$statistic / (sum(tb) * (min(dim(tb)) - 1)))), table = as.data.frame(tab))
  A$ci_visits <<- list(CI = round(conc_index(d$visits_total, d$seg_lab, d$w), 3), basis = "visit count, weighted")
  A$ci_inp    <<- list(CI = round(conc_index(as.numeric(d$any_inp), d$seg_lab, d$w), 3), basis = "ever inpatient, weighted")
})

## ---- Pillar J Riskesdas 2018 community prevalence (computed from the survey, R/00_riskesdas.R) ---------------------
source("R/00_riskesdas.R")
local({
  rk <- riskesdas_counts()
  nat <- list(prev_permil = round(sum(rk$w_yes) / sum(rk$w_total) * 1000, 3), raw_yes = sum(rk$n_yes), raw_denom = sum(rk$n_resp))
  served_cum <- sum(A$pt$w) / A$member_year$wt[A$member_year$yr == max(A$member_year$yr)] * 1000
  A$riskesdas_national <<- nat
  A$riskesdas_summary  <<- list(community_permil = nat$prev_permil,
                                served_2024_per100k = A$prev_year_total$rate_per100k[A$prev_year_total$yr == 2024],
                                served_cumulative_permil = round(served_cum, 3))
  A$riskesdas_prov <<- A$served_rate_prov |>
    dplyr::left_join(dplyr::transmute(rk, prov, comm_permil = round(w_yes / w_total * 1000, 3)), by = "prov") |>
    dplyr::transmute(prov, prov_name, island, comm_permil, served_permil = rate_per100k / 100,
                     gap_ratio = round(served_permil / comm_permil, 2))
})

## ---- Q1 consistency checks over the tables ------------------------------------------------------------------------
## A function, so that it can be run again after the raw rows have replaced carried tables (R/01_clean.R calls it last).
## The expected value is stated in each row.
make_validator <- function(A) {
  t1 <- A$table1 |> dplyr::filter(!is.na(Overall)) |> dplyr::group_by(char) |> dplyr::summarise(s = sum(Overall), .groups = "drop")
  pr <- A$pareto$spend_share
  pc <- c(A$readmit_site$pct_readmit30, A$late_severe_site$pct_severe, A$ref_gate_lvl$pct_gate, A$comorbid$pct)
  pc <- pc[!is.na(pc)]
  v <- data.frame(
    check    = c("Sum(strata raw) == cohort N", "Weighted >= raw (strata)", "Table 1 Overall % sums ~100 (per characteristic)",
                 "Cohort patients >= patients with FKRTL claims", "Pareto shares in [0,100] and monotone",
                 "Readmission, severe-casemix, referral-gate and comorbidity % in [0,100]"),
    observed = c(sum(A$strata_patient$raw), as.integer(all(A$strata_patient$weighted >= A$strata_patient$raw)),
                 round(min(t1$s), 1), nrow(A$pt), as.integer(all(pr >= 0 & pr <= 100) && !is.unsorted(pr)),
                 as.integer(all(pc >= 0 & pc <= 100))),
    expected = c(nrow(A$pt), 1, 100, A$modality_pt$n_pts, 1, 1), stringsAsFactors = FALSE)
  ok <- c(v$observed[1] == v$expected[1], v$observed[2] == 1, abs(v$observed[3] - 100) <= 1.5,
          v$observed[4] >= v$expected[4], v$observed[5] == 1, v$observed[6] == 1)
  v$status <- ifelse(ok, "OK", "FLAG")
  v
}

## ---- carried values of the 3 July edition (replaced by R/03_raw.R when data/raw/ exists) -----------------------------
PUB <- "data/frozen/published_2026-07-03"
rd  <- function(f) utils::read.csv(file.path(PUB, f), stringsAsFactors = FALSE, check.names = FALSE)
A$age_std_seg <- rd("age_std_seg.csv") |> dplyr::mutate(group = dplyr::recode(group,
  "Non-worker (BP)" = "Bukan Pekerja", "PBPU (self-paying)" = "PBPU (Mandiri)"), status = "carried: SP2020 method not kept")
A$readmit      <- as.list(rd("readmit_overall.csv"))
A$readmit_site <- rd("readmit_site.csv") |> dplyr::mutate(grp = as.character(grp))
A$ref_gate_lvl <- rd("ref_gate_lvl.csv")
A$late_first_inp    <- as.list(rd("late_first_inp.csv"))
A$late_severe_site  <- rd("late_severe_site.csv")
A$late_severe_year  <- NULL
A$carried <- c("age_std_seg", "readmit", "readmit_site", "ref_gate_lvl", "late_first_inp", "late_severe_site",
               "cancer_share_fkrtl (2024 share)")
