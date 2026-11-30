## NOTE (7 Nov 2026), kept for the record, not run by the report: SCOPE and CCODE read the admission diagnosis as FKL15A, and FKL16
## when FKL15A is empty (2015 and 2016); this engine writes the whole-period tables (cancer_jkn_cost_fkl48.rds, read by other
## scripts). The report shows the spending tables for the latest year and computes them in R/03_raw.R.
## ==========================================================================
## NCD-J-01 Cancer Phase-2 SIDE engine: TRUE-VALUE financing (FKL48 verified-paid)
## with the CONSISTENT disease-cost scope (used identically in demand & supply):
##   Cancer disease-cost = FKRTL claims (FKL48-paid, weighted PSTV15) whose dx
##   carries C00-C97 in FKL15A OR SDX (claim-level).
## Recomputes ONLY the financing aggregates the report shows. Saves SIDE bundle
## cancer_jkn_cost_fkl48.rds. Does NOT touch the main aggregates bundle.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr)
})
## shared ARC contract helpers - latest-year cost scalars (no cumulative headline)
source("R/sql_engine/arc_engine_helpers.R")
OUT <- "."   # run from analysis/ (kept for the record: the report does not run this engine)
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
                 port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"), password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql)
ex <- function(sql) dbExecute(con, sql)
cat("[cost-fkl48] connected\n")

## ---- SCOPE (claim-level): C00-C97 in FKL15A OR SDX, FKL48>0 -----------------
ADM <- "COALESCE(NULLIF(trim(\"FKL15A\"),''), \"FKL16\")"   # FKL15A is empty in 2015 and 2016: the admission diagnosis is in FKL16 then
SCOPE <- sprintf("(upper(left(trim(%s),3)) ~ '^C[0-9][0-9]' OR upper(\"SDX\") ~ '(^|[^A-Z])C[0-9][0-9]')", ADM)
## site code (primary site of the CLAIM): prefer FKL15A C-code else SDX C-code
CCODE <- sprintf("COALESCE(CASE WHEN upper(left(trim(%1$s),3)) ~ '^C[0-9][0-9]' THEN upper(left(trim(%1$s),3)) END, substring(upper(\"SDX\") from 'C[0-9][0-9]'))", ADM)

## grank / site labels (IDENTICAL to main engine) -----------------------------
grank <- function(code) sprintf("CASE
    WHEN %1$s ~ '^C5[0]' THEN 1
    WHEN %1$s ~ '^C53' THEN 2
    WHEN %1$s ~ '^C3[34]' THEN 3
    WHEN %1$s ~ '^C1[89]|^C20|^C21' THEN 4
    WHEN %1$s ~ '^C11' THEN 5
    WHEN %1$s ~ '^C9[0-6]' THEN 6
    WHEN %1$s ~ '^C8[1-8]' THEN 7
    WHEN %1$s ~ '^C22' THEN 8
    WHEN %1$s ~ '^C16' THEN 9
    WHEN %1$s ~ '^C61' THEN 10
    WHEN %1$s ~ '^C73' THEN 11
    WHEN %1$s ~ '^C56' THEN 12
    WHEN %1$s ~ '^C' THEN 13 ELSE 13 END", code)
RANK_LAB <- c("Payudara (C50)","Serviks (C53)","Paru/Bronkus (C33-34)","Kolorektal (C18-21)",
              "Nasofaring (C11)","Leukemia (C90-96)","Limfoma (C81-88)","Hati (C22)",
              "Lambung (C16)","Prostat (C61)","Tiroid (C73)","Ovarium (C56)","Lainnya (C lain)")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=13, RANK_LAB[r], "Lainnya (C lain)")

## ---- build indexed temp table of disease-scoped, FKL48-paid claims ----------
cat("[cost-fkl48] building scoped claim table cc48 ...\n")
ex("DROP TABLE IF EXISTS cc48")
ex(sprintf("
CREATE TEMP TABLE cc48 AS
SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, year::int yr,
       CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
       \"FKL48\"::numeric cost, upper(trim(\"FKL19A\")) cbg, %s code
FROM reguler.fkrtl
WHERE year BETWEEN 2015 AND 2024 AND %s AND \"FKL48\">0", CCODE, SCOPE))
ex("CREATE INDEX ON cc48(pid)"); ex("ANALYZE cc48")
nrows <- q("SELECT count(*) n, count(DISTINCT pid) p, round(sum(cost*w)/1e9,1) bil FROM cc48")
cat(sprintf("[cost-fkl48] cc48 rows=%s pids=%s total_bil=%s\n",
            as.numeric(nrows$n), as.numeric(nrows$p), nrows$bil))

CO <- list()
CO$meta <- list(built=as.character(Sys.time()),
  scope="FKRTL claims, FKL48 verified-paid (>0), weighted PSTV15, dx C00-C97 in FKL15A OR SDX (claim-level)",
  cost_field="FKL48 (biaya verifikasi / verified-paid)",
  rank_lab=RANK_LAB)

## ---- cost_year: per-year in-sample & national-projection spend + mean/median --
## Column contract follows the shared build_cost_year() helper (which the report
## RMD consumes): n_claims_raw = raw in-sample claim count, cost_bil_insample =
## sum(FKL48)/1e9, cost_bil_proj = sum(FKL48*PSTV15)/1e9. cost_bil_proj is the
## same quantity the old `total_bil_idr` column held (pure rename); the in-sample
## column is new. median_cost is kept here because the helper does not emit it
## and Tabel H.1 shows it.
CO$cost_year <- q("SELECT yr, count(*) n_claims_raw,
  round(sum(cost)/1e9,1) cost_bil_insample, round(sum(cost*w)/1e9,1) cost_bil_proj,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM cc48 GROUP BY yr ORDER BY yr") |>
  mutate(n_claims_raw=as.numeric(n_claims_raw))
## latest-year scalars (NO cumulative headline), from the shared helper on the
## same reguler.fkrtl scope used above.
cy_helper <- build_cost_year(con, "reguler.fkrtl",
  sprintf("year BETWEEN 2015 AND 2024 AND %s", SCOPE))
CO$cost_latest_year         <- attr(cy_helper, "latest_year")
CO$cost_latest_bil_proj     <- attr(cy_helper, "cost_latest_bil_proj")
CO$cost_latest_bil_insample <- attr(cy_helper, "cost_latest_bil_insample")
CO$cost_headline            <- cost_headline_str(cy_helper)

## ---- cost_setting: RJ vs RI -------------------------------------------------
CO$cost_setting <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
  count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr, round(avg(cost)) mean_cost,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM cc48 GROUP BY 1 ORDER BY total_bil_idr DESC") |>
  mutate(n_claims=as.numeric(n_claims))

## ---- cbg_top: top 15 INA-CBG by spend ---------------------------------------
CO$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM cc48 WHERE cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15") |>
  mutate(n_claims=as.numeric(n_claims))

## ---- cost_site: per-PATIENT cumulative cost by primary site -----------------
## per-patient: sum scoped FKL48 cost, assign site by min(grank) over their claims
ptc <- q(sprintf("WITH p AS (
   SELECT pid, sum(cost*w) wcost, sum(cost) rawcost, max(w) w, min(%s) prank
   FROM cc48 GROUP BY pid)
   SELECT pid, wcost, rawcost, w, prank FROM p", grank("code")))
ptc <- ptc |> mutate(grp=factor(glab(prank), levels=RANK_LAB),
                     per_pt_raw=rawcost)
CO$cost_site <- ptc |> filter(!is.na(rawcost) & rawcost>0) |> group_by(grp) |>
  summarise(n_pts=n(), total_bil=round(sum(wcost)/1e9,2),
    mean_cost=round(mean(rawcost)), median_cost=round(median(rawcost)), .groups="drop") |>
  arrange(desc(total_bil))

## ---- Pareto: weighted cost concentration (per patient) ---------------------
pc <- ptc |> filter(!is.na(rawcost) & rawcost>0) |> arrange(desc(rawcost)) |>
  mutate(wc=rawcost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
CO$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))

## ---- cost_total_bil (cumulative, weighted FKL48 over scoped claims) ---------
CO$cost_total_bil <- round(sum(ptc$wcost, na.rm=TRUE)/1e9, 1)

## ---- cancer_share_fkrtl: scoped cancer FKL48 / total FKRTL FKL48 ------------
tot_fkrtl_spend <- q("SELECT round((sum(\"FKL48\"::numeric*\"PSTV15\")/1e9)::numeric,1) bil FROM reguler.fkrtl
  WHERE year BETWEEN 2015 AND 2024 AND \"FKL48\">0")$bil
CO$cancer_share_fkrtl <- list(cancer_bil=CO$cost_total_bil, total_fkrtl_bil=as.numeric(tot_fkrtl_spend),
  pct=round(100*CO$cost_total_bil/as.numeric(tot_fkrtl_spend),2))

## ---- 2024 single-year total (for prose) ------------------------------------
CO$cost_2024_bil <- CO$cost_year$cost_bil_proj[CO$cost_year$yr==2024]

saveRDS(CO, file.path(OUT,"cancer_jkn_cost_fkl48.rds"))
cat(sprintf("[cost-fkl48] SAVED side bundle. cumulative=Rp %.1f T  2024=Rp %.1f T  share=%.2f%%\n",
            CO$cost_total_bil/1000, CO$cost_2024_bil/1000, CO$cancer_share_fkrtl$pct))
dbDisconnect(con)
cat("DONE\n")
