## ==========================================================================
## NCD-J-01  Raw mode: tables recomputed from raw claim rows (data/raw/, written by R/00_extract.R)
##
## Used by R/01_clean.R when the three raw files exist. It replaces, object by object, the cells the frozen bundle cannot give:
##   cost       every rupiah figure on the verified amount FKL48 (PI decision of 7 Nov 2026): cost_year, cost_setting, cbg_top,
##              cost_site, pareto, cancer_share_fkrtl (2024 and cumulative), modality spending, claim-cost split, childhood
##              cost, equity medians, patient cost;
##   comorbidity  comorbid and comorbid_count, scanned in the hospital claims of the case patients: a missing (NULL)
##              diagnosis field is not a diagnosis, so the "3 or more" bin no longer takes patients with empty fields, and
##              the shares go on the patients whose claims were scanned;
##   new pillars  30-day readmission, late-presentation proxies and the FKP02 referral gate, whose code was not kept; the
##              definitions below are reconstructed from the 3 July edition, and outputs/tables/raw_vs_published.csv
##              compares the result with the values printed there.
## Case definition, site ranking and modality follow the engine (R/sql_engine/01_engine_cancer.R) fragment by fragment.
##
## Reads : data/raw/cancer_fkrtl_claims.csv.gz, cancer_fktp_contacts.csv.gz, fkrtl_total_by_year.csv; A (list from 01_clean.R)
## Writes: outputs/tables/raw_vs_published.csv and outputs/tables/revision_raw_vs_frozen.csv
## ==========================================================================
RANK_LAB <- c("Payudara (C50)","Serviks (C53)","Paru/Bronkus (C33-34)","Kolorektal (C18-21)","Nasofaring (C11)",
              "Leukemia (C90-96)","Limfoma (C81-88)","Hati (C22)","Lambung (C16)","Prostat (C61)","Tiroid (C73)",
              "Ovarium (C56)","Lainnya (C lain)")
c3     <- function(x) toupper(trimws(substr(x, 1, 3)))
cc     <- function(x) { z <- c3(x); ifelse(grepl("^C[0-9][0-9]", z), z, NA_character_) }
sdx_c  <- function(sdx) grepl("(^|[^A-Z])C[0-9][0-9]", toupper(sdx))                    # NA -> FALSE: an empty field is no diagnosis
sdx_code <- function(sdx) { u <- toupper(sdx); ifelse(grepl("C[0-9][0-9]", u), sub("^.*?(C[0-9][0-9]).*$", "\\1", u, perl = TRUE), NA_character_) }
grank  <- function(code) {                                                              # primary-site priority of the engine
  r <- rep(13L, length(code)); code <- ifelse(is.na(code), "", code)
  pat <- c("^C50", "^C53", "^C3[34]", "^C1[89]|^C20|^C21", "^C11", "^C9[0-6]", "^C8[1-8]", "^C22", "^C16", "^C61", "^C73", "^C56")
  for (i in rev(seq_along(pat))) r[grepl(pat[i], code)] <- i
  r
}
modality <- function(cbg) {                                                             # treatment modality from the INA-CBG text
  u <- toupper(cbg); u[is.na(u)] <- ""
  ifelse(grepl("KEMOT|KEMO|CHEMO", u), "Kemoterapi",
  ifelse(grepl("RADIO|RADIA|RADTH|SINAR", u), "Radioterapi",
  ifelse(grepl("PROSE|BEDAH|OPERASI|MASTEK|RESEKS|EKSISI|HISTEREK|EKSTIRP", u), "Bedah/Prosedur",
  ifelse(grepl("CT SC|CT-SC|IMAGI|DIAGN|RADIOL|PATOLOG|^PA |LABOR|SKRIN", u), "Diagnostik/Penunjang",
  ifelse(grepl("PERAW|RAWAT", u), "Perawatan/Ranap",
  ifelse(grepl("KONSU", u), "Konsultasi", "Lainnya")))))) }

cancer_apply_raw <- function(A) {
  A_before <- A
  ## ---- read the raw rows --------------------------------------------------------------------------------------------
  cl  <- utils::read.csv("data/raw/cancer_fkrtl_claims.csv.gz", na.strings = "", stringsAsFactors = FALSE,
                         colClasses = c(pid = "character", fkl15a = "character", fkl16 = "character", fkl17a = "character",
                                        fkl18 = "character", fkl19a = "character", sdx = "character", fkp02 = "character",
                                        fkl03 = "character", fkl04 = "character"))
  fk  <- utils::read.csv("data/raw/cancer_fktp_contacts.csv.gz", na.strings = "", stringsAsFactors = FALSE,
                         colClasses = c(pid = "character", date_kap = "character"))
  tot <- utils::read.csv("data/raw/fkrtl_total_by_year.csv")
  cl$d <- as.Date(cl$fkl03); cl$dis <- as.Date(cl$fkl04); fk$d <- as.Date(fk$date_kap)

  ## ---- cancer claim flags, exactly as the engine ----------------------------------------------------------------------
  masuk  <- !is.na(cc(cl$fkl15a)) | !is.na(cc(cl$fkl16))
  primer <- !is.na(cc(cl$fkl17a)) | !is.na(cc(cl$fkl18))
  cl$ca  <- masuk | primer | sdx_c(cl$sdx)
  cl$code <- dplyr::coalesce(cc(cl$fkl15a), cc(cl$fkl17a), cc(cl$fkl16), cc(cl$fkl18), sdx_code(cl$sdx))
  cl$grank <- grank(cl$code)
  cl$lvl <- ifelse(cl$fkl10 == 2, "inp", "out")
  cl$cost48 <- ifelse(!is.na(cl$fkl48) & cl$fkl48 > 0, cl$fkl48, NA_real_)
  cl$cbg <- toupper(trimws(cl$fkl19a))
  ca <- cl[cl$ca, ]

  ## ---- the extract must be the engine's cohort ---------------------------------------------------------------------------
  pids <- union(ca$pid, fk$pid)
  stopifnot("patients in the raw rows differ from the frozen bundle (re-run R/00_extract.R or report to the PI)" =
              length(pids) == nrow(A$pt) && all(A$pt$pid %in% pids))

  ## ---- 1. cost on FKL48, patient level (broad case definition, as the engine's ca table) ------------------------------
  pc <- tapply(ca$cost48, ca$pid, function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE))
  A$pt$total_cost <- unname(pc[A$pt$pid])
  pt <- A$pt
  A$equity_segment <- pt |> dplyr::group_by(pbi) |>
    dplyr::summarise(n_pts = dplyr::n(), wt_pts = round(sum(w)), mean_visits = round(mean(visits_total), 1),
                     pct_inp = round(100 * mean(any_inp), 1), median_cost = round(stats::median(total_cost, na.rm = TRUE)), .groups = "drop")
  A$equity_island <- pt |> dplyr::group_by(island) |>
    dplyr::summarise(n_pts = dplyr::n(), wt_pts = round(sum(w)), mean_visits = round(mean(visits_total), 1),
                     pct_inp = round(100 * mean(any_inp), 1), median_cost = round(stats::median(total_cost, na.rm = TRUE)), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(wt_pts))
  A$paed_cost <- pt |> dplyr::filter(is_paed) |>
    dplyr::summarise(n = dplyr::n(), total_bil = round(sum(total_cost * w, na.rm = TRUE) / 1e9, 2), mean_cost = round(mean(total_cost, na.rm = TRUE)))
  ca$modality <- modality(ca$cbg)
  mb <- ca[!is.na(ca$cost48), ] |> dplyr::group_by(modality) |> dplyr::summarise(bil_idr = round(sum(cost48 * w) / 1e9, 2), .groups = "drop")
  A$modality_total$bil_idr <- mb$bil_idr[match(A$modality_total$modality, mb$modality)]
  isca <- grepl("^C[0-9][0-9]", toupper(cl$fkl15a)) | sdx_c(cl$sdx)
  A$cost_split <- data.frame(cancer_cost_bil = round(sum(cl$cost48[isca] * cl$w[isca], na.rm = TRUE) / 1e9, 1),
                             other_cost_bil  = round(sum(cl$cost48[!isca] * cl$w[!isca], na.rm = TRUE) / 1e9, 1))

  ## ---- 2. the side-engine cost tables (claim-level scope) on FKL48 ---------------------------------------------------
  ## Scope = claims whose admission diagnosis or SDX carries C00-C97. The admission diagnosis is FKL15A, and FKL16 in 2015
  ## and 2016 when FKL15A is empty (it is empty in 100 per cent of those two years); the side engine read FKL15A only,
  ## which dropped 17 per cent of the 2015 and 16 per cent of the 2016 claims.
  adm <- ifelse(!is.na(cl$fkl15a) & nzchar(trimws(cl$fkl15a)), cl$fkl15a, cl$fkl16)
  cl$scope <- !is.na(cc(adm)) | sdx_c(cl$sdx)
  cl$scode <- dplyr::coalesce(cc(adm), sdx_code(cl$sdx))
  s <- cl[cl$scope & !is.na(cl$cost48), ]
  A$cost_year <- s |> dplyr::group_by(yr = year) |>
    dplyr::summarise(n_claims_raw = dplyr::n(), cost_bil_insample = round(sum(cost48) / 1e9, 1), cost_bil_proj = round(sum(cost48 * w) / 1e9, 1),
                     mean_cost = round(mean(cost48)), median_cost = stats::median(cost48), .groups = "drop") |> as.data.frame()
  ly <- max(A$cost_year$yr); A$cost_latest_year <- ly
  A$cost_latest_bil_proj <- A$cost_year$cost_bil_proj[A$cost_year$yr == ly]
  A$cost_latest_bil_insample <- A$cost_year$cost_bil_insample[A$cost_year$yr == ly]
  cost_tables <- function(s) {                                  # the four spending tables of one slice of claims
    setting <- s |> dplyr::mutate(setting = ifelse(lvl == "inp", "Rawat Inap", "Rawat Jalan")) |> dplyr::group_by(setting) |>
      dplyr::summarise(n_claims = dplyr::n(), total_bil_idr = round(sum(cost48 * w) / 1e9, 1), mean_cost = round(mean(cost48)),
                       median_cost = stats::median(cost48), .groups = "drop") |> dplyr::arrange(dplyr::desc(total_bil_idr)) |> as.data.frame()
    cbg_top <- s[!is.na(s$cbg) & nzchar(s$cbg), ] |> dplyr::group_by(cbg) |>
      dplyr::summarise(n_claims = dplyr::n(), total_bil_idr = round(sum(cost48 * w) / 1e9, 2), mean_cost = round(mean(cost48)), .groups = "drop") |>
      dplyr::arrange(dplyr::desc(total_bil_idr)) |> utils::head(15) |> as.data.frame()
    sp <- s |> dplyr::group_by(pid) |>
      dplyr::summarise(wcost = sum(cost48 * w), rawcost = sum(cost48), w = max(w), prank = min(grank(scode)), .groups = "drop")
    sp$grp <- factor(RANK_LAB[sp$prank], levels = RANK_LAB)
    cost_site <- sp |> dplyr::group_by(grp) |>
      dplyr::summarise(n_pts = dplyr::n(), total_bil = round(sum(wcost) / 1e9, 2), mean_cost = round(mean(rawcost)),
                       median_cost = round(stats::median(rawcost)), .groups = "drop") |> dplyr::arrange(dplyr::desc(total_bil)) |> as.data.frame()
    po <- sp[order(-sp$rawcost), ]; po$wc <- po$rawcost * po$w; po$cum <- cumsum(po$wc) / sum(po$wc); po$cump <- cumsum(po$w) / sum(po$w)
    pareto <- data.frame(top_pct = c(1, 5, 10, 20),
                         spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * po$cum[which(po$cump >= p)[1]], 1)))
    list(cost_setting = setting, cbg_top = cbg_top, cost_site = cost_site, pareto = pareto, total_bil = round(sum(sp$wcost) / 1e9, 1))
  }
  tl <- cost_tables(s[s$year == ly, ]); tc <- cost_tables(s)      # latest year (shown) and 2015-2024 cumulative (kept)
  A$cost_setting <- tl$cost_setting; A$cbg_top <- tl$cbg_top; A$cost_site <- tl$cost_site; A$pareto <- tl$pareto
  A$cost_total_bil <- tc$total_bil
  tot_all <- sum(tot$fkl48_w) / 1e9; tot_ly <- tot$fkl48_w[tot$year == ly] / 1e9
  A$cost_cumulative <- list(cost_site = tc$cost_site, cbg_top = tc$cbg_top, pareto = tc$pareto, cost_setting = tc$cost_setting,
    cancer_share_fkrtl = list(cancer_bil = tc$total_bil, total_fkrtl_bil = round(tot_all, 1), pct = round(100 * tc$total_bil / tot_all, 2)))
  A$cancer_share_fkrtl <- list(year = ly, cancer_bil = A$cost_latest_bil_proj, total_fkrtl_bil = round(tot_ly, 1),
                               pct = round(100 * A$cost_latest_bil_proj / tot_ly, 2), basis = "computed")

  ## ---- 3. comorbidity, scanned in the hospital claims of the case patients -------------------------------------------
  dx <- toupper(cl$fkl15a); sdx <- toupper(cl$sdx)
  has <- function(rx) { h <- grepl(paste0("^", rx), dx) | grepl(paste0("(^|[^A-Z])", rx), sdx)    # NULL-safe: NA -> FALSE
                        tapply(h, cl$pid, any) }
  n_scan <- length(unique(cl$pid)); A$n_scanned_pts <- n_scan
  terms <- list(dm = "E1[0-4]", ht = "I1[0-5]", ihd = "I2[0-5]", stroke = "I6", resp = "J", ckd = "N1[7-9]", anemia = "D5|D6", liver = "K7")
  H <- lapply(terms, has)
  lab <- c(dm = "Diabetes (E10-14)", ht = "Hipertensi (I10-15)", ihd = "Penyakit Jantung Iskemik (I20-25)", stroke = "Stroke (I60-69)",
           resp = "Penyakit Pernapasan (J)", ckd = "Gangguan Ginjal (N17-19)", anemia = "Anemia (D50-69)", liver = "Penyakit Hati (K70-77)")
  A$comorbid <- data.frame(komorbid = unname(lab), n_pts = sapply(H, sum), stringsAsFactors = FALSE, row.names = NULL)
  A$comorbid$pct <- round(100 * A$comorbid$n_pts / n_scan, 1)
  A$comorbid <- A$comorbid[order(-A$comorbid$n_pts), ]
  ncc <- Reduce(`+`, lapply(H[c("dm", "ht", "ihd", "stroke", "resp", "ckd")], as.integer))
  bin <- ifelse(ncc >= 3, "3+", as.character(ncc))
  A$comorbid_count <- data.frame(n_komorbid = c("0", "1", "2", "3+"), n_pts = sapply(c("0", "1", "2", "3+"), function(b) sum(bin == b)),
                                 bound = "exact", row.names = NULL)
  A$comorbid_count$pct <- round(100 * A$comorbid_count$n_pts / n_scan, 1)

  ## ---- 4. 30-day readmission (inpatient cancer stays; next admission within 30 days of discharge) -----------------------
  inp <- ca[ca$lvl == "inp" & !is.na(ca$d), ]
  inp <- inp[order(inp$pid, inp$d), ]
  inp$next_d <- stats::ave(as.numeric(inp$d), inp$pid, FUN = function(x) c(x[-1], NA))
  dis_ <- ifelse(is.na(inp$dis), as.numeric(inp$d), as.numeric(inp$dis))
  inp$re <- !is.na(inp$next_d) & inp$next_d > as.numeric(inp$d) & (inp$next_d - dis_) <= 30
  inp$grp <- RANK_LAB[grank(inp$code)]
  A$readmit <- list(pct_readmit30 = round(100 * mean(inp$re), 1), pct_readmit30_wt = round(100 * stats::weighted.mean(inp$re, inp$w), 1))
  A$readmit_site <- inp |> dplyr::group_by(grp) |>
    dplyr::summarise(n_stays = dplyr::n(), raw_readmit = sum(re), pct_readmit30 = round(100 * mean(re), 1), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(pct_readmit30)) |> as.data.frame()

  ## ---- 5. late-presentation proxies --------------------------------------------------------------------------------------
  ## first contact = the earliest cancer claim of the patient in the hospital system (FKRTL), inpatient only if no
  ## outpatient cancer claim on that day; primary-care contacts are not part of it ("enters the FKRTL system directly
  ## via inpatient", 3 July edition; this reading reproduces its 32.9 per cent, the FKTP-inclusive one gives 26.3)
  ev <- data.frame(pid = ca$pid, d = ca$d, inp = ca$lvl == "inp")
  ev <- ev[!is.na(ev$d), ]
  fi <- do.call(rbind, lapply(split(ev, ev$pid), function(g) { d0 <- min(g$d); data.frame(pid = g$pid[1], first_inp = all(g$inp[g$d == d0])) }))
  fi$w <- A$pt$w[match(fi$pid, A$pt$pid)]
  A$late_first_inp <- list(pct_first_inp = round(100 * mean(fi$first_inp), 1), pct_first_inp_wt = round(100 * stats::weighted.mean(fi$first_inp, fi$w), 1))
  cf <- ca[ca$lvl %in% c("inp", "out") & !is.na(ca$cbg) & nzchar(ca$cbg), ]
  cf$severe <- substr(cf$cbg, nchar(cf$cbg), nchar(cf$cbg)) == "3"      # INA-CBG severity digit III (last character of FKL19A)
  cf$grp <- RANK_LAB[grank(cf$code)]
  A$late_severe_site <- cf |> dplyr::group_by(grp) |>
    dplyr::summarise(n_claims = dplyr::n(), n_severe = sum(severe), pct_severe = round(100 * mean(severe), 1), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(pct_severe)) |> as.data.frame()
  A$late_severe_year <- cf |> dplyr::group_by(yr = year) |>
    dplyr::summarise(n_claims = dplyr::n(), n_severe = sum(severe), pct_severe = round(100 * mean(severe), 1), .groups = "drop") |> as.data.frame()

  ## ---- 6. FKP02 referral gate (cancer claims by year and setting) --------------------------------------------------------
  A$ref_gate_lvl <- ca |> dplyr::group_by(yr = year, lvl) |>
    dplyr::summarise(n = dplyr::n(), n_gate = sum(!is.na(fkp02) & nzchar(trimws(fkp02))), .groups = "drop") |>
    dplyr::mutate(pct_gate = ifelse(n_gate > 0, round(100 * n_gate / n, 1), NA_real_)) |> as.data.frame()

  A$cost_on_fkl47 <- character(0)
  A$carried <- "age_std_seg"

  ## ---- comparison files -------------------------------------------------------------------------------------------------
  dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
  pub <- function(f) utils::read.csv(file.path("data/frozen/published_2026-07-03", f), check.names = FALSE, stringsAsFactors = FALSE)
  cmp <- function(obj, new, old, key, vars) {
    m <- merge(old, new, by = key, suffixes = c("_published", "_recomputed"), all = TRUE)
    do.call(rbind, lapply(vars, function(v) data.frame(object = obj, key = apply(m[key], 1, paste, collapse = "/"), variable = v,
      published = m[[paste0(v, "_published")]], recomputed = m[[paste0(v, "_recomputed")]])))
  }
  cs_old <- pub("cost_site_2024.csv"); cs_new <- A$cost_site; cs_new$grp <- recode_fac(as.character(cs_new$grp), SITE_EN)
  rs_old <- pub("readmit_site.csv"); rs_new <- A$readmit_site; rs_new$grp <- recode_fac(rs_new$grp, SITE_EN)
  rg_old <- pub("ref_gate_lvl.csv")
  ls_old <- pub("late_severe_site.csv"); ls_new <- A$late_severe_site; ls_new$grp <- recode_fac(ls_new$grp, SITE_EN)
  out <- rbind(cmp("readmit_site", rs_new, rs_old, "grp", c("n_stays", "raw_readmit", "pct_readmit30")),
               cmp("ref_gate_lvl", A$ref_gate_lvl, rg_old, c("yr", "lvl"), c("n", "n_gate", "pct_gate")),
               cmp("late_severe_site", ls_new, ls_old, "grp", "pct_severe"),
               cmp("cost_site_2024", cs_new, cs_old, "grp", c("n_pts", "total_bil", "mean_cost", "median_cost")),
               data.frame(object = "late_first_inp", key = "all", variable = "pct_first_inp_wt",
                          published = pub("late_first_inp.csv")$pct_first_inp_wt, recomputed = A$late_first_inp$pct_first_inp_wt),
               data.frame(object = "cancer_share_fkrtl", key = "2024", variable = "pct",
                          published = pub("cancer_share_2024.csv")$pct, recomputed = A$cancer_share_fkrtl$pct))
  utils::write.csv(out, "outputs/tables/raw_vs_published.csv", row.names = FALSE)
  flat <- function(a, objs) do.call(rbind, lapply(objs, function(o) {
    x <- a[[o]]; if (is.list(x) && !is.data.frame(x)) x <- as.data.frame(x[vapply(x, function(z) is.atomic(z) && length(z) == 1, logical(1))])
    if (!is.data.frame(x)) return(NULL)
    k <- x[, !vapply(x, is.numeric, logical(1)), drop = FALSE]; key <- if (ncol(k)) apply(k, 1, paste, collapse = "/") else seq_len(nrow(x))
    nums <- x[, vapply(x, is.numeric, logical(1)), drop = FALSE]
    do.call(rbind, lapply(names(nums), function(v) data.frame(object = o, key = as.character(key), variable = v, value = nums[[v]]))) }))
  objs <- c("cost_year", "cost_setting", "cbg_top", "cost_site", "pareto", "cancer_share_fkrtl", "comorbid", "comorbid_count",
            "equity_segment", "equity_island", "paed_cost", "modality_total")
  f0 <- flat(A_before, objs); f1 <- flat(A, objs)
  rv <- merge(f0, f1, by = c("object", "key", "variable"), suffixes = c("_frozen", "_raw"), all = TRUE)
  utils::write.csv(rv, "outputs/tables/revision_raw_vs_frozen.csv", row.names = FALSE)
  A
}
