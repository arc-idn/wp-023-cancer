## ==========================================================================
## NCD-J-01  Cancer in JKN claims: load, clean and label (sourced by the report's load chunk)
##
## Reads : cancer_jkn_aggregates.rds        the 72 aggregate tables of the engine run of 18 July 2026 (list A)
##         cancer_jkn_cost_fkl48.rds        the cost tables of the side engine, on the verified amount FKL48
##         R/02_tables.R                    the tables the bundle lacks (computed, or carried from the 3 July edition)
##         data/raw/*                       optional: raw claim rows from R/00_extract.R; if present, R/03_raw.R recomputes
##                                          the cost, comorbidity, readmission, late-presentation and referral-gate tables
## Makes : A (English labels), A_code (the same with the engine's Indonesian labels), RAW_MODE, COST_LAB
## Writes: nothing.
## ==========================================================================

## ---- bit64: PostgreSQL bigint counts come back as integer64 and print as 1e-319 unless converted ---------------------
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A  <- fix64(readRDS("cancer_jkn_aggregates.rds"))
CO <- fix64(readRDS("cancer_jkn_cost_fkl48.rds"))
A_engine <- A                                             # kept untouched for the revision tables

## ---- Cost: the verified amount FKL48 (PI decision of 7 November 2026) --------------------------------------------------
## The main engine summed the claimed amount FKL47. The side engine recomputed the cost tables on FKL48 over FKRTL claims whose
## diagnosis carries C00-C97 (admission diagnosis or SDX). Two of its tables are the whole period and are kept as they are:
## cost_year (Table H.1, one row per year) and the cumulative tables (A$cost_cumulative, read by other scripts).
## The report shows the spending tables for the LATEST year (2024: Tables H.2, H.3, H.4 and the share of JKN spending), as the
## 3 July edition did; the 18 July run of the side engine rewrote those four tables for 2015-2024 cumulative, so they do not
## answer the question these exhibits ask. Until the raw rows exist (R/00_extract.R) the printed 2024 tables of the 3 July
## edition are carried (data/frozen/published_2026-07-03/*_2024.csv), and R/03_raw.R recomputes them on FKL48.
for (k in c("cost_year", "cost_latest_year", "cost_latest_bil_proj", "cost_latest_bil_insample")) A[[k]] <- CO[[k]]
A$cost_cumulative <- list(cost_site = CO$cost_site, cbg_top = CO$cbg_top, pareto = CO$pareto, cost_setting = CO$cost_setting,
                          cancer_share_fkrtl = CO$cancer_share_fkrtl)
PUBD <- "data/frozen/published_2026-07-03"
rdp  <- function(f) utils::read.csv(file.path(PUBD, f), stringsAsFactors = FALSE, check.names = FALSE)
.sh  <- rdp("cancer_share_2024.csv")
A$cost_site    <- rdp("cost_site_2024.csv")
A$cbg_top      <- rdp("cbg_top_2024.csv")
A$cost_setting <- rdp("cost_setting_2024.csv")
A$pareto       <- data.frame(top_pct = c(1, 5, 10, 20), spend_share = unlist(.sh[1, c("pareto_1", "pareto_5", "pareto_10", "pareto_20")]), row.names = NULL)
A$cancer_share_fkrtl <- list(year = .sh$year, cancer_bil = CO$cost_2024_bil, pct = .sh$pct,
                             total_fkrtl_bil = round(CO$cost_2024_bil / (.sh$pct / 100), 1), basis = "carried")
## Cost cells still on the claimed amount in the frozen bundle (modality spending, claim-cost split, childhood cost,
## equity medians): they stay as the engine wrote them until the raw step recomputes them on FKL48.
A$cost_on_fkl47 <- c("modality_total$bil_idr", "cost_split", "paed_cost", "equity_segment$median_cost", "equity_island$median_cost")

## ---- English display labels (labels only; grouping and weights unchanged) ---------------------------------------------
## The engine stores category labels in Indonesian. The concentration index needs the canonical segment labels, so the
## copy A_code keeps the engine's labels (the tables were built from them); everything displayed reads A.
recode_fac <- function(x, map) {
  if (is.factor(x)) { lv <- levels(x); levels(x) <- ifelse(lv %in% names(map), map[lv], lv); x }
  else ifelse(x %in% names(map), unname(map[x]), x)
}
SITE_EN <- c(
  "Payudara (C50)"="Breast (C50)", "Serviks (C53)"="Cervix (C53)",
  "Kolorektal (C18-21)"="Colorectal (C18-21)", "Paru/Bronkus (C33-34)"="Lung/Bronchus (C33-34)",
  "Nasofaring (C11)"="Nasopharynx (C11)", "Leukemia (C90-96)"="Leukaemia (C90-96)",
  "Limfoma (C81-88)"="Lymphoma (C81-88)", "Hati (C22)"="Liver (C22)",
  "Lambung (C16)"="Stomach (C16)", "Prostat (C61)"="Prostate (C61)",
  "Tiroid (C73)"="Thyroid (C73)", "Ovarium (C56)"="Ovary (C56)",
  "Lainnya (C lain)"="Other (other C codes)")
ICD3_SITE_EN <- c(
  "Payudara"="Breast", "Serviks (leher rahim)"="Cervix", "Paru/Bronkus"="Lung/Bronchus",
  "Kolon"="Colon", "Jaringan lunak"="Soft tissue", "Hati"="Liver", "Nasofaring"="Nasopharynx",
  "Ovarium"="Ovary", "Limfoma non-Hodgkin"="Non-Hodgkin lymphoma", "Tiroid"="Thyroid",
  "Kulit (non-melanoma)"="Skin (non-melanoma)", "Melanoma kulit"="Skin melanoma",
  "Lokasi tak jelas"="Ill-defined site", "Rektum"="Rectum", "Otak"="Brain",
  "Prostat"="Prostate", "Korpus uteri"="Corpus uteri", "Bibir"="Lip",
  "Lambung"="Stomach", "Lainnya"="Other")
COMORB_EN <- c(
  "Penyakit Pernapasan (J)"="Respiratory disease (J)", "Anemia (D50-69)"="Anaemia (D50-69)",
  "Hipertensi (I10-15)"="Hypertension (I10-15)", "Diabetes (E10-14)"="Diabetes (E10-14)",
  "Penyakit Jantung Iskemik (I20-25)"="Ischaemic heart disease (I20-25)",
  "Gangguan Ginjal (N17-19)"="Kidney disorder (N17-19)", "Stroke (I60-69)"="Stroke (I60-69)",
  "Penyakit Hati (K70-77)"="Liver disease (K70-77)")
SEG_EN <- c("PBPU (Mandiri)"="PBPU (self-paying)", "PPU"="PPU", "PBI APBN"="PBI APBN",
  "PBI APBD"="PBI APBD", "Bukan Pekerja"="Non-worker (BP)")
SEX_EN <- c("Laki-laki"="Male", "Perempuan"="Female")
WARD_EN <- c("Kelas I"="Ward class I", "Kelas II"="Ward class II", "Kelas III"="Ward class III")
TAB1CHAR_EN <- c("Jenis Kelamin"="Sex", "Kelompok Usia"="Age group",
  "Segmentasi (Membership)"="Membership segment", "Kelas Rawat"="Ward class",
  "Pulau"="Island", "Kelompok Diagnostik (Situs)"="Diagnostic group (site)")
TAB1LVL_EN <- c(SEX_EN, SEG_EN, WARD_EN, SITE_EN, "Tidak diketahui"="Unknown")
ISLAND_EN <- c("Tidak diketahui"="Unknown")
CBG_EN <- c(
  "PROSEDUR RADIOTERAPI"="Radiotherapy procedure",
  "PENYAKIT KRONIS KECIL LAIN-LAIN"="Other minor chronic disease",
  "KEMOTERAPI RINGAN"="Chemotherapy, mild",
  "KEMOTERAPI SEDANG"="Chemotherapy, moderate",
  "KEMOTERAPI BERAT"="Chemotherapy, severe",
  "PROSEDUR PADA PAYUDARA RINGAN"="Breast procedure, mild",
  "KEMOTERAPI PADA TUMOR  PAYUDARA ATAU OVARIUM"="Chemotherapy for breast or ovarian tumour",
  "KEMOTERAPI PADA TUMOR PAYUDARA ATAU OVARIUM"="Chemotherapy for breast or ovarian tumour",
  "CT SCAN LAIN-LAIN"="Other CT scan",
  "LEUKEMIA AKUT SEDANG"="Acute leukaemia, moderate",
  "PROSEDUR INTESTINAL KOMPLEKS (SEDANG)"="Complex intestinal procedure (moderate)",
  "PROSEDUR INTESTINAL KOMPLEKS (BERAT)"="Complex intestinal procedure (severe)",
  "PROSEDUR ULTRASOUND LAIN-LAIN"="Other ultrasound procedure",
  "VENTILASI MEKANIKAL LONG TERM TANPA TRAKEOSTOMI BERAT"="Long-term mechanical ventilation without tracheostomy, severe",
  "VENTILASI MEKANIKAL LONG TERM DENGAN TRAKEOSTOMI BERAT"="Long-term mechanical ventilation with tracheostomy, severe",
  "RADIOTERAPI RINGAN"="Radiotherapy, mild",
  "KEMOTERAPI PADA TUMOR LAIN-LAIN"="Chemotherapy for other tumours",
  "TUMOR PARU SEDANG"="Lung tumour, moderate",
  "PROSEDUR SISTEM PERNAFASAN NON KOMPLEKS BERAT"="Non-complex respiratory-system procedure, severe")

## ---- Tables the bundle lacks (needs the canonical Indonesian labels, so before the English relabelling) -----------------
source("R/02_tables.R")

## ---- Raw mode: raw claim rows present -> recompute on FKL48 and from the claims ----------------------------------------
RAWCL    <- "data/raw/cancer_fkrtl_claims.csv.gz"
RAW_MODE <- file.exists(RAWCL) && file.exists("data/raw/cancer_fktp_contacts.csv.gz") && file.exists("data/raw/fkrtl_total_by_year.csv")
A_frozen <- A
if (RAW_MODE) {
  source("R/03_raw.R")
  A <- cancer_apply_raw(A)
} else {
  ## Frozen bundle: comorbidity shares go on the patients whose hospital claims were scanned (35,254), not on all 36,589
  ## patients; the "3 or more" bin is bounded because patients with an empty diagnosis field were put in it.
  cc <- A$comorbid_count; n_scan <- sum(cc$n_pts)
  A$n_scanned_pts <- n_scan
  A$comorbid$pct  <- round(100 * A$comorbid$n_pts / n_scan, 1)
  tracked <- A$comorbid$n_pts[A$comorbid$komorbid %in% c("Diabetes (E10-14)", "Hipertensi (I10-15)", "Penyakit Jantung Iskemik (I20-25)",
                                                          "Stroke (I60-69)", "Penyakit Pernapasan (J)", "Gangguan Ginjal (N17-19)")]
  n_k <- setNames(cc$n_pts, cc$n_komorbid)
  upper3 <- floor((sum(tracked) - n_k[["1"]] - 2 * n_k[["2"]]) / 3)
  A$comorbid_count <- data.frame(n_komorbid = c("0", "1", "2", "3+"),
    n_pts = c(n_k[["0"]], n_k[["1"]], n_k[["2"]], min(n_k[["3+"]], upper3)),
    bound = c("at least", "at least", "at least", "at most"), stringsAsFactors = FALSE)
  A$comorbid_count$pct <- round(100 * A$comorbid_count$n_pts / n_scan, 1)
}
COST_COL <- "FKL48"
COST_LAB <- "verified, FKL48"
COST47_LAB <- if (RAW_MODE) "verified amount, FKL48" else "claimed amount, FKL47"   # label of the cells that need the raw step
N_SCAN   <- as.numeric(A$n_scanned_pts)                   # patients with at least one hospital claim
A$validator <- make_validator(A)

A_code <- A
for (nm in names(A)) { x <- A[[nm]]
  if (is.data.frame(x)) {
    if ("grp" %in% names(x))       x$grp       <- recode_fac(x$grp, SITE_EN)
    if ("island" %in% names(x))    x$island    <- recode_fac(x$island, ISLAND_EN)
    if ("prov_name" %in% names(x)) x$prov_name <- recode_fac(x$prov_name, ISLAND_EN)
    A[[nm]] <- x } }
if (!is.null(A$top_icd3$site_name)) A$top_icd3$site_name <- recode_fac(A$top_icd3$site_name, ICD3_SITE_EN)
if (!is.null(A$comorbid$komorbid))  A$comorbid$komorbid  <- recode_fac(A$comorbid$komorbid, COMORB_EN)
A$meta$rank_lab <- recode_fac(A$meta$rank_lab, SITE_EN)
if (!is.null(A$ses_gradient$segmen)) A$ses_gradient$segmen <- recode_fac(A$ses_gradient$segmen, SEG_EN)
if (!is.null(A$ses_gradient$pbi))    A$ses_gradient$pbi    <- recode_fac(A$ses_gradient$pbi, c("PBI (disubsidi)"="PBI (subsidised)"))
if (!is.null(A$equity_segment$pbi))  A$equity_segment$pbi  <- recode_fac(A$equity_segment$pbi, c("PBI (Disubsidi)"="PBI (subsidised)"))
if (!is.null(A$ses_gradient_inp$table$seg)) A$ses_gradient_inp$table$seg <- recode_fac(A$ses_gradient_inp$table$seg, SEG_EN)
if (!is.null(A$age_std_seg$group))   A$age_std_seg$group   <- recode_fac(A$age_std_seg$group, SEG_EN)
if (!is.null(A$table1$char))  A$table1$char  <- recode_fac(A$table1$char, TAB1CHAR_EN)
if (!is.null(A$table1$level)) A$table1$level <- recode_fac(A$table1$level, TAB1LVL_EN)
if (!is.null(A$cost_setting$setting)) A$cost_setting$setting <- recode_fac(A$cost_setting$setting, c("Rawat Inap"="Inpatient","Rawat Jalan"="Outpatient"))
## INA-CBG package descriptions (Indonesian coded-group names) glossed to English for display
if (!is.null(A$cbg_top$cbg)) A$cbg_top$cbg <- recode_fac(A$cbg_top$cbg, CBG_EN)
