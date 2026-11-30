## ==========================================================================
## NCD-J-01  Cancer in JKN claims: DATABASE STEP (raw rows only, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME).
## The report does NOT need it: without it the report renders from the frozen aggregate bundle
## (cancer_jkn_aggregates.rds) and says so. What this step adds is the raw claims of the case patients, from which
## R/03_raw.R recomputes, as soon as the files exist:
##   * every rupiah figure on the verified amount (FKL48, PI decision of 7 Nov 2026) instead of the claimed amount (FKL47);
##   * the comorbidity tables (G.1, G.2): a missing diagnosis field is no diagnosis, so the "3 or more" bin no longer takes
##     patients with empty fields, and the shares go on the patients whose hospital claims were scanned;
##   * the tables whose code was not kept: 30-day readmission (F.6), late-presentation proxies (F.7) and the FKP02
##     referral gate (D.4), and the cancer share of the 2024 FKRTL spending (H.4).
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults the database host,
## $BPJS_DB_PORT, $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass; this script never
## reads, prints or stores it. Every statement is a SELECT: nothing is written to the database.
##
## Which rows: the engine's own case patients. A patient is a case when any hospital (FKRTL) claim 2015-2024 carries
## ICD-10 C00-C97 in FKL15A, FKL16, FKL17A, FKL18 or SDX, or any primary-care (FKTP) row 2015-2024 carries C00-C97 in FKP15
## (the same fragments as R/sql_engine/01_engine_cancer.R, copied below). ALL hospital claims of those patients are
## written, so which claim counts as a cancer claim is decided in R.
##
## Writes (data/raw/, patient-level: stays in this folder, never goes to a Research Hub card):
##   cancer_fkrtl_claims.csv.gz   all FKRTL claims 2015-2024 of the case patients: pid, year, weight, admission and discharge
##                                dates, FKL10, FKL14, diagnosis fields, INA-CBG, SDX, FKL47 (claimed), FKL48 (verified), FKP02
##   cancer_fktp_contacts.csv.gz  the FKTP rows with a cancer code: pid, date_kap, FKP15
##   fkrtl_total_by_year.csv      all FKRTL claims by year (every disease): claims, sum of FKL47 and FKL48 times the weight
##   extract_log.csv              what was written, row counts, md5, the date
## Expected from the engine run of 18 July 2026 (engine.log): 36,589 case patients; 411,688 cancer rows (FKRTL + FKTP);
## 944,646 FKRTL claims of the case patients. The step stops if the patient count or the cancer-row count differs (set
## ARC_ALLOW_DRIFT=1 to continue after a data refresh and report the new counts to the PI).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is -----------------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!file.exists(file.path(d, "R", "03_raw.R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-J-01 (it holds R/).")
    d <- p
  }
  d
})
setwd(ROOT)
RAW <- file.path("data", "raw"); dir.create(RAW, recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass ---------------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)

## ---- the case definition fragments, copied from the engine ------------------------------------------------------------
cc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^C[0-9][0-9]' THEN upper(left(trim(%s),3)) END", col, col)
MASUK_C  <- "(upper(left(trim(\"FKL15A\"),3)) ~ '^C[0-9][0-9]' OR upper(left(trim(\"FKL16\"),3)) ~ '^C[0-9][0-9]')"
PRIMER_C <- "(upper(left(trim(\"FKL17A\"),3)) ~ '^C[0-9][0-9]' OR upper(left(trim(\"FKL18\"),3)) ~ '^C[0-9][0-9]')"
SDX_C    <- "(upper(\"SDX\") ~ '(^|[^A-Z])C[0-9][0-9]')"
CANCER_FKRTL <- sprintf("(%s OR %s OR %s)", MASUK_C, PRIMER_C, SDX_C)
CCODE_FKTP   <- cc('"FKP15"')

fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
fktp_rows <- paste(sprintf("SELECT (\"PSTV01\"::bigint)::text AS pid, date_kap::date AS date_kap, upper(trim(\"FKP15\")) AS fkp15
    FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024 AND %s IS NOT NULL", fktp_tabs, CCODE_FKTP),
  collapse = "\n  UNION ALL\n  ")
CASE_PIDS <- sprintf("SELECT pid FROM (
  SELECT (\"PSTV01\"::bigint)::text pid FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s
  UNION
  SELECT pid FROM (%s) f) u", CANCER_FKRTL, fktp_rows)

LOG <- data.frame(file = character(), rows = numeric(), md5 = character(), written = character())
save_gz <- function(df, name) {
  path <- file.path(RAW, name)
  con_gz <- gzfile(path, "w"); write.csv(df, con_gz, row.names = FALSE, na = ""); close(con_gz)
  LOG[nrow(LOG) + 1, ] <<- list(name, nrow(df), unname(tools::md5sum(path)), format(Sys.time(), "%Y-%m-%d %H:%M"))
  message(sprintf("wrote %s: %s rows", name, format(nrow(df), big.mark = ",")))
}

## ---- counts first: stop before writing anything if the cohort is not the engine's -------------------------------------
n_case  <- as.numeric(q(paste0("SELECT count(*) n FROM (", CASE_PIDS, ") z"))$n)
n_fkrtl_ca <- as.numeric(q(sprintf("SELECT count(*) n FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", CANCER_FKRTL))$n)
n_fktp_ca  <- as.numeric(q(sprintf("SELECT count(*) n FROM (%s) f", fktp_rows))$n)
message(sprintf("case patients %s (engine: 36,589); cancer rows %s = %s FKRTL + %s FKTP (engine: 411,688)",
                format(n_case, big.mark = ","), format(n_fkrtl_ca + n_fktp_ca, big.mark = ","),
                format(n_fkrtl_ca, big.mark = ","), format(n_fktp_ca, big.mark = ",")))
if ((n_case != 36589 || n_fkrtl_ca + n_fktp_ca != 411688) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("The cohort differs from the engine run of 18 July 2026. Report this to the PI; ",
       "set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")

## ---- all hospital claims of the case patients (the engine's capat_fkrtl, with the fields the report needs) -------------
message("hospital claims of the case patients")
claims <- q(paste0("WITH cs AS (", CASE_PIDS, ")
  SELECT (f.\"PSTV01\"::bigint)::text AS pid, f.year::int AS year, f.\"PSTV15\"::numeric AS w,
    f.\"FKL03\"::date AS fkl03, f.\"FKL04\"::date AS fkl04, f.\"FKL10\"::int AS fkl10, f.\"FKL14\"::int AS fkl14,
    f.\"FKL15A\" AS fkl15a, f.\"FKL16\" AS fkl16, f.\"FKL17A\" AS fkl17a, f.\"FKL18\" AS fkl18, f.\"FKL19A\" AS fkl19a,
    f.\"SDX\" AS sdx, f.\"FKL47\"::numeric AS fkl47, f.\"FKL48\"::numeric AS fkl48, f.\"FKP02\" AS fkp02
  FROM reguler.fkrtl f JOIN cs ON (f.\"PSTV01\"::bigint)::text = cs.pid
  WHERE f.year BETWEEN 2015 AND 2024
  ORDER BY pid, fkl03"))
message(sprintf("   %s claims of %s patients (engine: 944,646 claims)", format(nrow(claims), big.mark = ","),
                format(length(unique(claims$pid)), big.mark = ",")))
save_gz(claims, "cancer_fkrtl_claims.csv.gz"); rm(claims)

message("primary-care rows with a cancer code")
fktp <- q(paste0("WITH cs AS (", CASE_PIDS, ") SELECT f.* FROM (", fktp_rows, ") f JOIN cs ON f.pid = cs.pid ORDER BY pid, date_kap"))
save_gz(fktp, "cancer_fktp_contacts.csv.gz")

message("all FKRTL claims by year (the denominator of the cancer share of spending)")
tot <- q("SELECT year::int AS year, count(*)::int AS claims,
    sum(\"FKL47\"::numeric * \"PSTV15\"::numeric) FILTER (WHERE \"FKL47\" > 0) AS fkl47_w,
    sum(\"FKL48\"::numeric * \"PSTV15\"::numeric) FILTER (WHERE \"FKL48\" > 0) AS fkl48_w
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY 1 ORDER BY 1")
write.csv(tot, file.path(RAW, "fkrtl_total_by_year.csv"), row.names = FALSE)
LOG[nrow(LOG) + 1, ] <- list("fkrtl_total_by_year.csv", nrow(tot), unname(tools::md5sum(file.path(RAW, "fkrtl_total_by_year.csv"))),
                             format(Sys.time(), "%Y-%m-%d %H:%M"))

write.csv(LOG, file.path(RAW, "extract_log.csv"), row.names = FALSE)
dbDisconnect(con)
message("Done. Render analysis/cancer_jkn_report_EN.qmd: cost on FKL48, comorbidity, readmission, late presentation and the referral gate are now recomputed from data/raw/.")
