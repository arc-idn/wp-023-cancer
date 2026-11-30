## NOTE (7 Nov 2026), kept for the record, not run by the report: the cost column now sums FKL48 (verified) instead of FKL47
## (PI decision of 7 Nov 2026); the comorbidity count treats an empty diagnosis field as no diagnosis (COALESCE per term:
## the NULL term sent patients to the "3+" bin); the comorbidity shares divide by the patients whose hospital claims were
## scanned. The report recomputes all of this from raw rows in R/03_raw.R.
## ==========================================================================
## NCD-J-01 Cancer (Malignant Neoplasm C00-C97) in Indonesia's JKN
## ENGINE on schema `reguler` (1% household sample). Weighted by PSTV15.
## Case def: C00-C97 in FKL15A/17A/16/18/SDX (FKRTL) or FKP15 (FKTP).
## Build ONE indexed temp table of the cancer visit universe, then aggregate.
## Saves bundle RDS for the house-style RMD. Demand-side thematic report.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
OUT <- "."   # run from analysis/ (kept for the record: the report does not run this engine)
LOG <- file.path(OUT,"engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
                 port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"), password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql)
ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments: cancer C00-C97 -----------------------------------------
## active malignant = C[0-9][0-9] (C00-C97); D00-48 in-situ/benign EXCLUDED from active
cc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^C[0-9][0-9]' THEN upper(left(trim(%s),3)) END", col, col)
CCODE_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'C[0-9][0-9]'))",
                       cc('"FKL15A"'), cc('"FKL17A"'), cc('"FKL16"'), cc('"FKL18"'))
CCODE_FKTP  <- cc('"FKP15"')
## cancer encounter (broad): C in any dx field or SDX
MASUK_C  <- "(upper(left(trim(\"FKL15A\"),3)) ~ '^C[0-9][0-9]' OR upper(left(trim(\"FKL16\"),3)) ~ '^C[0-9][0-9]')"
PRIMER_C <- "(upper(left(trim(\"FKL17A\"),3)) ~ '^C[0-9][0-9]' OR upper(left(trim(\"FKL18\"),3)) ~ '^C[0-9][0-9]')"
SDX_C    <- "(upper(\"SDX\") ~ '(^|[^A-Z])C[0-9][0-9]')"
CANCER_FKRTL <- sprintf("(%s OR %s OR %s)", MASUK_C, PRIMER_C, SDX_C)
ca_strict    <- sprintf("(%s OR %s)", MASUK_C, PRIMER_C)
## visit typology
VTYPE <- sprintf("CASE WHEN %s THEN 'Kanker: dx utama (masuk C)'
   WHEN %s THEN 'Kanker: dx primer (C)'
   WHEN %s THEN 'Kanker: dx sekunder/komorbid (SDX C)' END", MASUK_C, PRIMER_C, SDX_C)

## ---- Diagnostic subgroups by SITE (grank / RANK_LAB) -----------------------
## priority order for primary-site assignment (per-patient min(grank))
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

## ---- Treatment modality from FKL19A (INA-CBG description text) --------------
MODALITY <- "CASE
    WHEN upper(cbg) ~ 'KEMOT|KEMO|CHEMO' THEN 'Kemoterapi'
    WHEN upper(cbg) ~ 'RADIO|RADIA|RADTH|SINAR' THEN 'Radioterapi'
    WHEN upper(cbg) ~ 'PROSE|BEDAH|OPERASI|MASTEK|RESEKS|EKSISI|HISTEREK|EKSTIRP' THEN 'Bedah/Prosedur'
    WHEN upper(cbg) ~ 'CT SC|CT-SC|IMAGI|DIAGN|RADIOL|PATOLOG|^PA |LABOR|SKRIN' THEN 'Diagnostik/Penunjang'
    WHEN upper(cbg) ~ 'PERAW|RAWAT' THEN 'Perawatan/Ranap'
    WHEN upper(cbg) ~ 'KONSU' THEN 'Konsultasi'
    ELSE 'Lainnya' END"

## ===========================================================================
## BUILD indexed temp table of cancer visit universe (ca) =====================
## ===========================================================================
lg("building temp table ca ...")
ex("DROP TABLE IF EXISTS ca")
fktp_branch <- function(tbl, has_pstv18=TRUE){
  dyear <- if(has_pstv18) "\"PSTV18\"::int" else "NULL::int"
  sprintf("
  SELECT (\"PSTV01\"::bigint)::text, \"PSTV15\"::numeric, \"PSTV05\"::int, \"PSTV03\"::date,
         \"PSTV08\"::int, \"PSTV07\"::int, \"PSTV09\"::int, \"PSTV10\"::int, %s,
         EXTRACT(YEAR FROM date_kap)::int, 'FKTP', 'fktp', date_kap::date, date_kap::date,
         NULL::numeric, NULL::int, NULL::int, NULL::int, NULL::int, NULL::text, %s, 'FKTP: layanan primer', true
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024 AND %s IS NOT NULL",
  dyear, CCODE_FKTP, tbl, CCODE_FKTP)
}
fktp_tbls <- c("fktp_2015_2016","fktp_2017_2018","fktp_2019_2020","fktp_2021","fktp_2022","fktp_2023","fktp_2024")
fktp_sql <- paste(sapply(seq_along(fktp_tbls), function(i)
  fktp_branch(fktp_tbls[i], has_pstv18=(fktp_tbls[i]!="fktp_2015_2016"))), collapse="\n  UNION ALL\n")

ex(sprintf("
CREATE TEMP TABLE ca AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex,
         \"PSTV03\"::date birth, \"PSTV08\"::int seg, \"PSTV07\"::int kelas,
         \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear, year::int yr, 'FKRTL' src,
         CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
         \"FKL03\"::date d, \"FKL04\"::date dis,
         CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
         \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
         %s code, %s vtype, (%s) ca_strict
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  CCODE_FKRTL, VTYPE, ca_strict, CANCER_FKRTL, fktp_sql, grank("code")))
ex("CREATE INDEX ON ca(pid)"); ex("CREATE INDEX ON ca(pid,d)"); ex("ANALYZE ca")
nca <- q("SELECT count(*) n, count(DISTINCT pid) p FROM ca")
lg("ca rows:", as.numeric(nca$n), " distinct pid:", as.numeric(nca$p))
ex("DROP TABLE IF EXISTS capid"); ex("CREATE TEMP TABLE capid AS SELECT DISTINCT pid FROM ca")
ex("CREATE INDEX ON capid(pid)"); ex("ANALYZE capid")
## materialize cancer-patient fkrtl rows (restrict 6.7GB reguler.fkrtl to cancer pids) for comorbidity/cost scans
lg("materializing capat_fkrtl ...")
ex("DROP TABLE IF EXISTS capat_fkrtl")
ex("CREATE TEMP TABLE capat_fkrtl AS
   SELECT (f.\"PSTV01\"::bigint)::text pid, f.year::int yr, f.\"PSTV15\"::numeric w,
          upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx, f.\"FKL48\"::numeric cost,
          f.\"FKL10\"::int fkl10, upper(trim(f.\"FKL19A\")) cbg
   FROM reguler.fkrtl f JOIN capid p ON (f.\"PSTV01\"::bigint)::text=p.pid
   WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON capat_fkrtl(pid)"); ex("ANALYZE capat_fkrtl")

A <- list()
A$meta <- list(built=as.character(Sys.time()), source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (household 1% sample)",
  case_def="Kunjungan kanker = C00-C97 di dx masuk/primer/sekunder (FKL15A/17A/16/18/SDX) untuk FKRTL; FKP15 untuk FKTP. Neoplasma jinak/in-situ (D00-48) & riwayat (Z85) DIKECUALIKAN dari denominator aktif.",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  ca_rows=nca$n, ca_pids=nca$p)

## ---- DJSN national JKN denominators (millions) -----------------------------
djsn <- tibble::tibble(yr=2015:2024,
  djsn_mil=c(156.79,171.94,187.98,208.05,224.15,222.46,235.72,248.77,267.31,277.86))
A$djsn <- djsn

## ---- province lookup -------------------------------------------------------
prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua")
A$prov_lu <- prov_lu

## ---- LAYER 0 cohort flow ---------------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_pop,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM ca WHERE src='FKRTL') fkrtl_ca_pts,
  (SELECT count(DISTINCT pid) FROM ca WHERE src='FKTP')  fktp_ca_pts,
  (SELECT count(*) FROM capid) analytic_cohort"))
## excluded adjacent codes (benign/in-situ D00-48, history Z85, screening Z08/Z12)
A$excluded_codes <- q("WITH e AS (SELECT (\"PSTV01\"::bigint)::text pid,
   max((upper(left(trim(\"FKL15A\"),3)) ~ '^D[0-4]')::int) benign,
   max((upper(left(trim(\"FKL15A\"),3)) ~ '^Z85')::int) hist,
   max((upper(left(trim(\"FKL15A\"),3)) ~ '^Z(08|12)')::int) screen
   FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY 1)
   SELECT sum(benign) n_benign_insitu, sum(hist) n_history, sum(screen) n_screening FROM e")

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  sum(cost) total_cost, min(grank) primary_rank
  FROM ca GROUP BY pid")
lg("patients:", nrow(pt))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18-39","40-59","≥60")),
  is_paed=!is.na(age) & age<18,
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0,
  island=coalesce(prov_lu$island[match(prov,prov_lu$prov)],"Tidak diketahui"))

A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: burden / prevalence / incidence / geo -----------------------
lg("A burden")
## served prevalence by year & site (distinct pts per year)
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM ca GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop") |>
  left_join(djsn,by="yr") |> mutate(rate_per100k=round(wt_pts/(djsn_mil*1e6)*1e5,1))
## incidence (new cancer pts by first year)
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr) |>
  left_join(djsn,by="yr") |> mutate(inc_per100k=round(wt_new/(djsn_mil*1e6)*1e5,1))
## site totals (cumulative distinct pts)
A$site_total <- pt |> count(grp,wt=w,name="wt_pts") |>
  left_join(count(pt,grp,name="raw_pts"),by="grp") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
## site x year
A$site_year <- A$prev_year |> group_by(yr,grp) |> summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop")
## latest year 2024 top sites
A$site_2024 <- A$prev_year |> filter(yr==2024) |> group_by(grp) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
## detailed top ICD3 sites
A$top_icd3 <- q("WITH v AS (SELECT pid, max(w) w, min(code) c FROM ca WHERE code IS NOT NULL GROUP BY pid)
  SELECT c icd3, count(*) raw_pts, round(sum(w)) wt_pts FROM v GROUP BY c ORDER BY raw_pts DESC LIMIT 20")
icd3_lab <- c(C50="Payudara",C53="Serviks (leher rahim)",C34="Paru/Bronkus",C56="Ovarium",C18="Kolon",
  C11="Nasofaring",C85="Limfoma non-Hodgkin",C73="Tiroid",C20="Rektum",C49="Jaringan lunak",
  C22="Hati",C95="Leukemia (sel tak spesifik)",C92="Leukemia mieloid",C91="Leukemia limfoid",
  C61="Prostat",C71="Otak",C16="Lambung",C67="Kandung kemih",C81="Hodgkin",C44="Kulit (non-melanoma)",
  C90="Mieloma",C76="Lokasi tak jelas",C43="Melanoma kulit",C54="Korpus uteri",C80="Tanpa lokasi spesifik",
  C00="Bibir")
A$top_icd3 <- A$top_icd3 |> mutate(site_name=coalesce(icd3_lab[icd3],"Lainnya"),
  pct=round(100*wt_pts/sum(pt$w),2))
## age-sex pyramid
A$age_sex <- pt |> filter(!is.na(age_kat) & sex %in% c(1,2)) |>
  count(age_kat, sex_lab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(age_kat) & sex %in% c(1,2)), age_kat, sex_lab, name="raw_pts"),
            by=c("age_kat","sex_lab"))
## geography
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
## stable cohort (continuously observed) prevalence
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM ca GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM ca m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM ca GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM ca WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM ca WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |>
  left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL --------------------------------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM ca GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1,
  percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM ca WHERE lvl='fkrtl_inp' AND ca_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' WHEN htype IN (13,14,15,16,17,18,19,20,21,22,23,24,26) THEN 'RS Khusus' ELSE 'Lainnya/Missing' END kelas_rs,
      (dis-d) los FROM ca WHERE lvl='fkrtl_inp' AND ca_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
## care setting (hospital ownership + type)
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM ca WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$hosp_class_year <- q("SELECT yr, CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
   count(*) raw, round(sum(w)) wt FROM ca WHERE src='FKRTL' GROUP BY 1,2")
## severity (INA-CBG severity digit, last character of FKL19A; not FKL23) NOTE: casemix severity, NOT cancer stage
A$severity <- q("SELECT CASE WHEN sev IN ('1') THEN 'Ringan (I)' WHEN sev='2' THEN 'Sedang (II)' WHEN sev='3' THEN 'Berat (III)' ELSE 'Lainnya' END severitas,
   count(*) raw, round(sum(w)) wt FROM (
   SELECT right(trim(cbg),1) sev, w FROM ca WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'') z
   GROUP BY 1 ORDER BY raw DESC")
## emergency / IGD
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
  round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd
  FROM ca WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- PILLAR D: referral / connectivity -------------------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM reguler.fkrtl f JOIN capid p ON (f.\"PSTV01\"::bigint)::text=p.pid
   WHERE year BETWEEN 2015 AND 2024 AND %s GROUP BY yr ORDER BY yr" |> sprintf(CANCER_FKRTL))
A$referrer_type <- q(sprintf("SELECT \"FKL28\"::int code, count(*) raw FROM reguler.fkrtl f JOIN capid p ON (f.\"PSTV01\"::bigint)::text=p.pid
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 AND %s GROUP BY 1 ORDER BY raw DESC", CANCER_FKRTL)) |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q(sprintf("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM reguler.fkrtl f JOIN capid p ON (f.\"PSTV01\"::bigint)::text=p.pid
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98 AND %s", CANCER_FKRTL))

## ---- PILLAR E: member-facility geography -----------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=100") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui")) |> arrange(pct_same_kab)

## ---- PILLAR F: process, modality, paediatric, palliative, mortality --------
lg("F modality")
A$modality_total <- q(sprintf("SELECT %s modality, count(*) raw, round(sum(w)) wt, round(sum(cost*w)/1e9,2) bil_idr
   FROM ca WHERE src='FKRTL' GROUP BY 1 ORDER BY raw DESC", MODALITY))
A$modality_year <- q(sprintf("SELECT yr, %s modality, count(*) raw, round(sum(w)) wt
   FROM ca WHERE src='FKRTL' GROUP BY 1,2", MODALITY))
A$modality_site <- q(sprintf("SELECT grank, %s modality, count(*) raw, round(sum(w)) wt
   FROM ca WHERE src='FKRTL' GROUP BY 1,2", MODALITY)) |> mutate(grp=factor(glab(grank),levels=RANK_LAB))
## patient-level modality receipt (chemo / radio / surgery ever)
A$modality_pt <- q(sprintf("WITH m AS (SELECT pid,
     max((%s='Kemoterapi')::int) chemo, max((%s='Radioterapi')::int) radio,
     max((%s='Bedah/Prosedur')::int) surgery FROM ca WHERE src='FKRTL' GROUP BY pid)
   SELECT round(100.0*sum(chemo)/count(*),1) pct_chemo, round(100.0*sum(radio)/count(*),1) pct_radio,
     round(100.0*sum(surgery)/count(*),1) pct_surgery, count(*) n_pts FROM m",
   MODALITY, MODALITY, MODALITY))
## palliative footprint
A$palliative <- q("SELECT count(DISTINCT pid) n_pts_palliative FROM ca
   WHERE src='FKRTL' AND (upper(cbg) ~ 'PALIA|PALLIAT' OR code='C')")
A$palliative_z515 <- q(sprintf("SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) n FROM reguler.fkrtl f JOIN capid p ON (f.\"PSTV01\"::bigint)::text=p.pid
   WHERE year BETWEEN 2015 AND 2024 AND (upper(\"FKL15A\") ~ '^Z515' OR upper(\"SDX\") ~ 'Z51\\.?5')"))
## paediatric cancer (age<18)
lg("F paediatric")
A$paed_total <- list(n_paed=sum(pt$is_paed, na.rm=TRUE), n_paed_wt=round(sum(pt$w[pt$is_paed], na.rm=TRUE)),
   pct_paed=round(100*sum(pt$is_paed,na.rm=TRUE)/nrow(pt),1))
A$paed_sites <- pt |> filter(is_paed) |> count(grp, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,is_paed),grp,name="raw_pts"),by="grp") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$paed_year <- pt |> filter(is_paed) |> count(first_yr, wt=w, name="wt_new") |>
  left_join(count(filter(pt,is_paed),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
A$paed_cost <- pt |> filter(is_paed) |> summarise(n=n(),
   total_bil=round(sum(total_cost*w,na.rm=TRUE)/1e9,2), mean_cost=round(mean(total_cost,na.rm=TRUE)))
## mortality (in-hospital FKL14=3 + PSTV18)
lg("F mortality")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM ca
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])), crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2),
  inhosp_deaths=sum(A$mort_inhosp$raw_deaths))
A$mort_site <- pt |> filter(!is.na(dyear)) |> count(grp, wt=w, name="wt_deaths") |>
  left_join(pt |> count(grp,wt=w,name="wt_total"),by="grp") |>
  mutate(grp=as.character(grp), mort_per1k=round(1000*wt_deaths/wt_total,1)) |> arrange(desc(mort_per1k))

## ---- PILLAR G: comorbidity / physical burden -------------------------------
lg("G comorbidity (FKL15A + SDX)")
A$n_ca_pts <- nrow(pt)
N_CA <- q("SELECT count(DISTINCT pid) n FROM capat_fkrtl")$n   # patients whose hospital claims are scanned (35,254), not all 36,589
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s dm, %s ht, %s ihd, %s stroke, %s resp, %s ckd, %s anemia, %s liver
  FROM capat_fkrtl",
   cmd('E1[0-4]'),cmd('I1[0-5]'),cmd('I2[0-5]'),cmd('I6'),cmd('J'),cmd('N1[7-9]'),cmd('D5|D6'),cmd('K7'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, dm="Diabetes (E10-14)", ht="Hipertensi (I10-15)",
    ihd="Penyakit Jantung Iskemik (I20-25)", stroke="Stroke (I60-69)", resp="Penyakit Pernapasan (J)",
    ckd="Gangguan Ginjal (N17-19)", anemia="Anemia (D50-69)", liver="Penyakit Hati (K70-77)"),
    pct=round(100*n_pts/N_CA,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
A$comorbid_count <- q("WITH c AS (
  SELECT pid,
   max(COALESCE((dx ~ '^E1[0-4]' OR sdx ~ '(^|[^A-Z])E1[0-4]'),false)::int)+max(COALESCE((dx ~ '^I1[0-5]' OR sdx ~ '(^|[^A-Z])I1[0-5]'),false)::int)+
   max(COALESCE((dx ~ '^I2[0-5]' OR sdx ~ '(^|[^A-Z])I2[0-5]'),false)::int)+max(COALESCE((dx ~ '^I6' OR sdx ~ '(^|[^A-Z])I6'),false)::int)+
   max(COALESCE((dx ~ '^J' OR sdx ~ '(^|[^A-Z])J'),false)::int)+max(COALESCE((dx ~ '^N1[7-9]' OR sdx ~ '(^|[^A-Z])N1[7-9]'),false)::int) ncc
  FROM capat_fkrtl GROUP BY pid)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(pct=round(100*n_pts/sum(n_pts),1))
## cancer-claim vs other-claim cost split among cancer patients
A$cost_split <- q(sprintf("SELECT
  round((sum(cost*w) FILTER(WHERE (%s) AND cost>0)/1e9)::numeric,1) cancer_cost_bil,
  round((sum(cost*w) FILTER(WHERE NOT (%s) AND cost>0)/1e9)::numeric,1) other_cost_bil
  FROM (SELECT cf.cost, cf.w,
     (upper(cf.dx) ~ '^C[0-9][0-9]' OR upper(cf.sdx) ~ '(^|[^A-Z])C[0-9][0-9]') as iscancer FROM capat_fkrtl cf) z
  WHERE cost IS NOT NULL" , "iscancer","iscancer")) |>
  setNames(c("cancer_cost_bil","other_cost_bil"))

## ---- PILLAR H: economics ----------------------------------------------------
lg("H economics")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM ca WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_site <- pt |> filter(!is.na(total_cost) & total_cost>0) |> group_by(grp) |>
  summarise(n_pts=n(), total_bil=round(sum(total_cost*w)/1e9,2),
    mean_cost=round(mean(total_cost)), median_cost=round(median(total_cost)), .groups="drop") |>
  arrange(desc(total_bil))
A$cost_setting <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
  count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr, round(avg(cost)) mean_cost,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM ca WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM ca WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## Pareto: weighted cost concentration
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
## cancer share of total FKRTL spend (reguler)
tot_fkrtl_spend <- q("SELECT round((sum(\"FKL48\"::numeric*\"PSTV15\")/1e9)::numeric,1) bil FROM reguler.fkrtl
  WHERE year BETWEEN 2015 AND 2024 AND \"FKL48\">0")$bil
A$cancer_share_fkrtl <- list(cancer_bil=A$cost_total_bil, total_fkrtl_bil=as.numeric(tot_fkrtl_spend),
  pct=round(100*A$cost_total_bil/as.numeric(tot_fkrtl_spend),2))

## ---- PILLAR I: equity & representation -------------------------------------
lg("I equity vs general pop")
## General Pop = reguler.member deduped (genm)
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, ca_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name) & prov_name!="Tidak diketahui") |>
  mutate(rate_per100k=round(ca_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
ca_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="ca_wt")
A$ses_gradient <- ca_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(ca_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
A$equity_segment <- pt |> group_by(pbi) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_visits=round(mean(visits_total),1),
    pct_inp=round(100*mean(any_inp),1), median_cost=round(median(total_cost,na.rm=TRUE)), .groups="drop")
A$equity_island <- pt |> group_by(island) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_visits=round(mean(visits_total),1),
    pct_inp=round(100*mean(any_inp),1), median_cost=round(median(total_cost,na.rm=TRUE)), .groups="drop") |> arrange(desc(wt_pts))

## ---- TABLE 1 sample characteristics ----------------------------------------
lg("Table 1")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '≥60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df){
  bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"), wdist(df,"grp","Kelompok Diagnostik (Situs)")) }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik (Situs)")
o  <- col_long(pt) |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp)) |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl)) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)

## ---- Sampling design diagnostics (reguler) ---------------------------------
lg("design diagnostics")
A$design <- q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) reg_indiv,
  (SELECT count(DISTINCT (\"PSTV02\"::bigint)::text) FROM reguler.member) reg_hh")
A$design$reg_per_hh <- round(as.numeric(A$design$reg_indiv)/as.numeric(A$design$reg_hh),2)
## reguler.member.member_year is TEXT and holds SNAPSHOT PERIOD labels, not single
## years ('2015-2016','2017-2018','2019-2020','2021','2022','2023','2024'), so a bare
## ::int cast fails. Key each snapshot on its FIRST year (left 4 chars) - reproduces
## the published per-snapshot coverage series (192/225/254/262/278/291/302 juta).
A$member_year <- q("SELECT left(member_year,4)::int yr, count(DISTINCT (\"PSTV01\"::bigint)::text) raw, round(sum(\"PSTV15\")) wt
   FROM reguler.member WHERE left(member_year,4)::int BETWEEN 2015 AND 2024 GROUP BY 1 ORDER BY 1")

## ---- save A$pt LAST (after all derived cols) -------------------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"cancer_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n"); print(A$cohort_flow); print(A$site_total)
cat("Total cancer pts (raw):", nrow(pt), " weighted:", round(sum(pt$w)), "\n")
print(A$pareto); print(A$modality_pt); print(unlist(A$paed_total))
cat("Total cancer spend bil:", A$cost_total_bil, " share of FKRTL:", A$cancer_share_fkrtl$pct, "%\n")
cat("DONE\n")
