# Step 10. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (through xlput) and returns
# the table that its chunk in the text prints. The title and the source of each table are written in its caption and note in the text. Reads the
# objects of R/05_load.R and the table style of R/06_house.R.

t_cohort_flow <- function() {   # earlier chunk layer-0-foundation-cohort-case-definitio-004
  # Table: Table L0.1, Cohort Construction Flow (STROBE). Writes outputs/tables/L0_CohortFlow.csv.
  flow <- data.frame(
    Stage=c("Regular-sample member population","Has ≥1 FKRTL claim (all causes)",
            "Patients with ≥1 cancer claim (C00-97) in FKRTL","Patients with ≥1 cancer claim in FKTP",
            "ANALYTIC COHORT, ≥1 cancer claim (FKTP/FKRTL)"),
    `Patients (raw sample)`=c(cf$member_pop,cf$any_fkrtl_claim,cf$fkrtl_ca_pts,cf$fktp_ca_pts,cf$analytic_cohort),
    check.names=FALSE)
  xlput("L0_CohortFlow", flow)
  gt::gt(flow) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gt::data_color(columns=2, colors=scales::col_numeric(c("#dbeafe","#1e3a5f"),domain=NULL)) |>
    gfmt()
}

t_excluded <- function() {   # earlier chunk layer-0-foundation-cohort-case-definitio-005
  # Table: Table L0.2, Neoplasm codes excluded from the active denominator. Reads A$excluded_codes. Writes outputs/tables/L0_Excluded.csv.
  ec <- A$excluded_codes
  exd <- data.frame(
    `Code (excluded from active cancer)`=c("Benign/in-situ/uncertain neoplasm (D00-D48)",
       "History of malignancy (Z85)","Neoplasm screening/observation (Z08/Z12)"),
    `Sample patients (with this code)`=c(ec$n_benign_insitu, ec$n_history, ec$n_screening),
    check.names=FALSE)
  xlput("L0_Excluded", exd)
  gt::gt(exd) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_design <- function() {   # earlier chunk sample-design-validation-regular-006
  # Table: Table L0.3, Regular sample design diagnostics. Reads A$design. Writes outputs/tables/L0_Design.csv.
  dz <- A$design
  desg <- data.frame(
    Metric=c("Unique individuals (regular.member)","Unique households (PSTV02)","Individuals per household ratio"),
    Value=c(fmt(dz$reg_indiv), fmt(dz$reg_hh), format(dz$reg_per_hh,nsmall=2)))
  xlput("L0_Design", desg)
  gt::gt(desg) |>
    gfmt()
}

t_table1 <- function() {   # earlier chunk table-1-sample-characteristics-fktp-fkrt-008
  invisible(xlput("Tabel1_Karakteristik", A$table1))   # companion of Table 1 (earlier edition: Tabel1_Karakteristik)
  # Table: Table 1, Cancer Patient Characteristics vs General JKN Population. Reads A$table1, A$table1_n. Writes its numbers to outputs/tables/ as CSV.
  n1 <- A$table1_n
  gt::gt(A$table1, groupname_col="char", rowname_col="level") |>
    gt::cols_label(FKTP="FKTP %", FKRTL="FKRTL %", Overall="Overall %", GeneralPop="General Pop %") |>
    gt::fmt_number(columns=c(FKTP,FKRTL,Overall,GeneralPop), decimals=1) |>
    gt::sub_missing(columns=everything(), missing_text="-") |>
    gt::data_color(columns=Overall, colors=scales::col_numeric(c("#eef2ff","#1e3a5f"),domain=NULL)) |>
    gt::data_color(columns=GeneralPop, colors=scales::col_numeric(c("#f0fdf4","#16a34a"),domain=NULL)) |>
    gfmt()

}

t_sites_total <- function() {   # earlier chunk total-cumulative-011
  # Table: Table A.1, Cancer patients by site (cumulative). Reads A$site_total. Writes outputs/tables/A_SiteTotal.csv.
  xlput("A_SiteTotal", A$site_total)
  gt::gt(A$site_total |> mutate(wt_pts=round(wt_pts)) |> select(Site=grp, `Patients (sample)`=raw_pts, `Patients (weighted)`=wt_pts, `% `=pct)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_sites_year <- function() {   # earlier chunk per-year-013
  # Table: Table A.2, Served patients by site per year. Reads A$site_year. Writes outputs/tables/A_SiteYear.csv.
  syw <- A$site_year |> mutate(wt_pts=round(wt_pts)) |>
    select(yr,grp,wt_pts) |> tidyr::pivot_wider(names_from=yr, values_from=wt_pts, values_fill=0)
  xlput("A_SiteYear", syw)
  gt::gt(syw |> rename(Site=grp)) |>
    gt::fmt_number(columns=where(is.numeric), decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_icd3 <- function() {   # earlier chunk top-icd-10-detail-015
  # Table: Table A.3, Top 20 cancer sites by ICD-10 code. Reads A$top_icd3. Writes outputs/tables/A_TopICD3.csv.
  xlput("A_TopICD3", A$top_icd3)
  gt::gt(A$top_icd3 |> mutate(wt_pts=round(wt_pts)) |> select(`Code`=icd3, Site=site_name, `Patients (sample)`=raw_pts, `Patients (weighted)`=wt_pts, `% cohort`=pct)) |>
    gt::fmt_number(columns=3:4, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_prev <- function() {   # earlier chunk served-prevalence-017
  pv <- A$prev_year_total
  # Table: Table A.4, Served cancer prevalence per 100k per year. Writes outputs/tables/A_PrevYear.csv.
  xlput("A_PrevYear", pv |> mutate(wt_pts=round(wt_pts)))
  gt::gt(pv |> mutate(wt_pts=round(wt_pts)) |> select(Year=yr, `Patients (sample)`=raw_pts, `Patients (weighted)`=wt_pts, `JKN members (millions, DJSN)`=djsn_mil, `per 100k`=rate_per100k)) |>
    gt::fmt_number(columns=c(2,3), decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_incidence <- function() {   # earlier chunk served-incidence-new-cases-019
  ic <- A$incidence
  # Table: Table A.5, Served cancer incidence per 100k. Writes outputs/tables/A_Incidence.csv.
  xlput("A_Incidence", ic |> mutate(wt_new=round(wt_new)))
  gt::gt(ic |> mutate(wt_new=round(wt_new)) |> select(Year=yr, `New cases (sample)`=raw_new, `New cases (weighted)`=wt_new, `per 100k`=inc_per100k)) |>
    gt::fmt_number(columns=c(2,3), decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_site2024 <- function() {   # earlier chunk a-3-latest-year-snapshot-2024-021
  # Table: Table A.6, Served cancer sites 2024. Reads A$site_2024. Writes outputs/tables/A_Site2024.csv.
  xlput("A_Site2024", A$site_2024 |> mutate(wt_pts=round(wt_pts)))
  gt::gt(A$site_2024 |> mutate(wt_pts=round(wt_pts)) |> select(Site=grp, `Patients 2024 (sample)`=raw_pts, `Patients 2024 (weighted)`=wt_pts, `% `=pct)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_agesex <- function() {   # earlier chunk a-4-age-sex-structure-023
  # Table: Table A.7, Cancer patients by age & sex. Reads A$age_sex. Writes outputs/tables/A_AgeSex.csv.
  asw <- A$age_sex |> mutate(wt_pts=round(wt_pts), sex_lab=dplyr::recode(sex_lab,"Laki-laki"="Male","Perempuan"="Female")) |> select(age_kat,sex_lab,wt_pts) |>
    tidyr::pivot_wider(names_from=sex_lab, values_from=wt_pts, values_fill=0)
  xlput("A_AgeSex", asw)
  gt::gt(asw |> rename(`Age group`=age_kat)) |>
    gt::fmt_number(columns=where(is.numeric), decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_island <- function() {   # earlier chunk per-island-025
  # Table: Table A.8, Cancer patients by island. Reads A$geo_island. Writes outputs/tables/A_GeoIsland.csv.
  xlput("A_GeoIsland", A$geo_island |> mutate(wt_pts=round(wt_pts)))
  gt::gt(A$geo_island |> mutate(wt_pts=round(wt_pts)) |> select(Island=island, `Patients (sample)`=raw_pts, `Patients (weighted)`=wt_pts, `%`=pct)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_prov <- function() {   # earlier chunk top-provinces-027
  # Table: Table A.9, Top 20 provinces by cancer patients. Reads A$geo_prov. Writes outputs/tables/A_GeoProv.csv.
  xlput("A_GeoProv", A$geo_prov |> mutate(wt_pts=round(wt_pts)))
  gt::gt(A$geo_prov |> filter(prov_name!="Unknown") |> arrange(desc(wt_pts)) |> head(20) |>
     mutate(wt_pts=round(wt_pts)) |> select(Province=prov_name, Island=island, `Patients (sample)`=raw_pts, `Patients (weighted)`=wt_pts, `%`=pct)) |>
    gt::fmt_number(columns=3:4, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_district <- function() {   # earlier chunk a-6-district-city-level-geographic-conce-028; the districts are now named through the BPS crosswalk (R/08_numbers.R, object DIST)
  # Table: the 20 districts with the most patients. Reads DIST (A$district_prev and data/xwalk_bps_kemendagri.csv). Writes outputs/tables/A_District.csv.
  dp <- DIST |> dplyr::slice_head(n = 20) |> dplyr::mutate(prov = floor(kab / 100)) |>
    dplyr::left_join(A$prov_lu |> dplyr::transmute(prov = as.integer(prov), prov_name, island), by = "prov")
  xlput("A_District", dp)
  gt::gt(dp |> dplyr::select(`District code`=kab, District=name, Province=prov_name, Island=island, `Patients (sample)`=raw_pts, `Patients (weighted)`=wt_pts)) |>
    gt::fmt_number(columns=5:6, decimals=0, use_seps=TRUE) |>
    gt::data_color(columns=6, colors=scales::col_numeric(c("#dbeafe","#1e3a5f"),domain=NULL)) |> gfmt()
}

t_fktp_year <- function() {   # earlier chunk b-1-cancer-related-fktp-contacts-per-yea-030
  fy <- A$fktp_year |> mutate(wt=as.numeric(wt))
  # Table: Table B.1, Cancer-related FKTP contacts per year. Writes outputs/tables/B_FktpYear.csv.
  xlput("B_FktpYear", fy |> mutate(wt=round(wt)))
  gt::gt(fy |> mutate(wt=round(wt)) |> select(Year=yr, `Contacts (sample)`=raw, `Contacts (weighted)`=wt)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_fktp_dx <- function() {   # earlier chunk b-2-cancer-sites-appearing-at-fktp-032
  # Table: Table B.2, Cancer sites at FKTP contacts. Reads A$fktp_dx. Writes outputs/tables/B_FktpDx.csv.
  xlput("B_FktpDx", A$fktp_dx |> mutate(wt=round(as.numeric(wt))))
  gt::gt(A$fktp_dx |> mutate(wt=round(as.numeric(wt))) |> arrange(desc(wt)) |> select(Site=grp, `Contacts (sample)`=raw, `Contacts (weighted)`=wt)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_coverage <- function() {   # earlier chunk b-3-fktp-fkrtl-coverage-pattern-034
  # Table: Table B.3, FKTP↔FKRTL coverage pattern. Reads A$coverage. Writes outputs/tables/B_Coverage.csv.
  xlput("B_Coverage", A$coverage |> mutate(wt=round(as.numeric(wt))))
  gt::gt(A$coverage |> mutate(wt=round(as.numeric(wt)), grpc=dplyr::recode(grpc,"FKTP saja"="FKTP only","FKTP + FKRTL"="FKTP + FKRTL","FKRTL saja"="FKRTL only")) |> arrange(desc(wt)) |> select(`Coverage pattern`=grpc, `Patients (sample)`=raw, `Patients (weighted)`=wt, `%`=pct)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_util <- function() {   # earlier chunk utilisation-table-036
  # Table: Table C.1, Cancer visit volume per year & level of care. Reads A$util_year. Writes outputs/tables/C_UtilYear.csv.
  uyw <- A$util_year |> mutate(wt_visits=round(as.numeric(wt_visits)),
    level=dplyr::recode(level,"FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient")) |> select(yr,level,wt_visits) |>
    tidyr::pivot_wider(names_from=level, values_from=wt_visits, values_fill=0)
  xlput("C_UtilYear", uyw)
  gt::gt(uyw |> rename(Year=yr)) |>
    gt::fmt_number(columns=where(is.numeric), decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_los <- function() {   # earlier chunk c-2-length-of-stay-los-per-cancer-site-038
  # Table: Table C.2, Length of stay (LOS) per site. Reads A$los. Writes outputs/tables/C_LOS.csv.
  xlput("C_LOS", A$los)
  gt::gt(A$los |> arrange(desc(mean_los)) |> select(Site=grp, `Episodes (sample)`=n_inp, `Mean LOS`=mean_los, `Median LOS`=median_los, Q1=q1, Q3=q3)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_class_owner <- function() {   # earlier chunk ownership-public-vs-private-041
  # Table: Table C.3, Cancer claims by hospital class (cumulative). Reads A$hosp_class_year, A$ownership. Writes outputs/tables/C_HospClass.csv, C_Ownership.csv.
  hcw <- A$hosp_class_year |> mutate(wt=round(as.numeric(wt)), kelas_rs=dplyr::recode(kelas_rs,"RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C","RS Kelas D"="Hospital Class D","RS Khusus/Lain"="Specialty/Other")) |> group_by(kelas_rs) |> summarise(wt=sum(wt),.groups="drop") |> arrange(desc(wt)) |> mutate(pct=round(100*wt/sum(wt),1))
  xlput("C_HospClass", hcw); xlput("C_Ownership", A$ownership |> mutate(wt=round(as.numeric(wt))))
  gt::gt(hcw |> select(`Hospital class`=kelas_rs, `Claims (weighted)`=wt, `%`=pct)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_sev_emerg <- function() {   # earlier chunk admission-via-ed-per-year-044
  # Table: Table C.4, INA-CBG casemix severity (cumulative). Reads A$emergency_year, A$severity. Writes outputs/tables/C_Severity.csv, C_Emergency.csv.
  xlput("C_Severity", A$severity |> mutate(wt=round(as.numeric(wt)))); xlput("C_Emergency", A$emergency_year)
  gt::gt(A$severity |> mutate(wt=round(as.numeric(wt)), pct=round(100*wt/sum(wt),2), severitas=dplyr::recode(severitas,"Ringan (I)"="Mild (I)","Sedang (II)"="Moderate (II)","Berat (III)"="Severe (III)","Lainnya"="Other")) |> arrange(desc(wt)) |> select(Severity=severitas, `Claims (weighted)`=wt, `%`=pct)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_referral <- function() {   # earlier chunk d-1-referral-via-fktp-per-year-gatekeepi-046
  rr <- A$referral_rate_year
  # Table: Table D.1, FKRTL referral via FKTP per year. Writes outputs/tables/D_ReferralRate.csv.
  xlput("D_ReferralRate", rr)
  gt::gt(rr |> select(Year=yr, `% via FKTP`=pct_via_fktp)) |>
    gfmt()
}

t_referrer <- function() {   # earlier chunk d-2-referring-facility-type-048
  # Table: Table D.2, Referring facility type. Reads A$referrer_type. Writes outputs/tables/D_Referrer.csv.
  xlput("D_Referrer", A$referrer_type)
  gt::gt(A$referrer_type |> filter(pct>=0.1) |> select(`Referrer type`=perujuk, `Claims (sample)`=raw, `%`=pct)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_ref_gate <- function() {   # earlier chunk gate-table-by-year-setting-051
  # Table: Table D.6, FKP02 referral-gate proxy by year & setting. Reads A$ref_gate_lvl. Writes its numbers to outputs/tables/ as CSV.
  gt::gt(A$ref_gate_lvl |> filter(!is.na(pct_gate)) |>
     mutate(setting=recode(lvl, out="Outpatient", inp="Inpatient")) |>
     select(Year=yr, Setting=setting, `Episodes (sample)`=n, `FKP02 link present`=n_gate, `% with referral (proxy)`=pct_gate)) |>
    gt::fmt_number(columns=3:4, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_mf_prov <- function() {   # earlier chunk e-2-cross-province-variation-care-within-054
  # Table: Table E.1, Care within own district/city by province. Reads A$mf_geo_prov. Writes outputs/tables/E_MFgeoProv.csv.
  xlput("E_MFgeoProv", A$mf_geo_prov |> filter(!is.na(prov_name), prov_name!="Unknown"))
  gt::gt(A$mf_geo_prov |> filter(!is.na(prov_name), prov_name!="Unknown") |> arrange(pct_same_kab) |>
     select(Province=prov_name, Island=island, `Members (sample)`=members, `% within district/city`=pct_same_kab)) |>
    gt::fmt_number(columns=3, decimals=0, use_seps=TRUE) |>
    gt::data_color(columns=4, colors=scales::col_numeric(c("#fee2e2","#16a34a"),domain=NULL)) |>
    gfmt()
}

t_deserts <- function() {   # earlier chunk e-3-oncology-service-deserts-056
  # Table: Table E.2, Cancer service deserts (12 lowest provinces). Reads A$service_deserts. Writes its numbers to outputs/tables/ as CSV.
  gt::gt(A$service_deserts |> filter(!is.na(prov_name), prov_name!="Unknown", !is.na(per_1000), per_1000>0) |>
     arrange(per_1000) |> head(12) |>
     mutate(served_wt=round(served_wt), member_wt=round(member_wt)) |>
     select(Province=prov_name, Island=island, `Served (weighted)`=served_wt, `JKN members (weighted)`=member_wt, `per 1,000`=per_1000, `Ratio vs best`=ratio_vs_best)) |>
    gt::fmt_number(columns=3:4, decimals=0, use_seps=TRUE) |>
    gt::fmt_number(columns=5:6, decimals=1) |>
    gt::data_color(columns=5, colors=scales::col_numeric(c("#fee2e2","#16a34a"),domain=NULL)) |>
    gfmt()
}

t_modality_vol <- function() {   # earlier chunk patients-ever-receiving-coverage-059
  # Table: Table F.1, Treatment modality: claim volume. Reads A$modality_total. Writes outputs/tables/F_ModalityTotal.csv.
  xlput("F_ModalityTotal", A$modality_total |> mutate(wt=round(as.numeric(wt))))
  gt::gt(A$modality_total |> mutate(wt=round(as.numeric(wt)), modality=dplyr::recode(modality,"Kemoterapi"="Chemotherapy","Radioterapi"="Radiotherapy","Bedah/Prosedur"="Surgery/Procedure","Diagnostik/Penunjang"="Diagnostic/Support","Perawatan/Ranap"="Care/Inpatient","Konsultasi"="Consultation","Lainnya"="Other")) |> arrange(desc(wt)) |>
     select(Modality=modality, `Claims (sample)`=raw, `Claims (weighted)`=wt)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_modality_site <- function() {   # earlier chunk f-2-modality-mix-per-cancer-site-061
  # Table: Table F.2, Core-modality claims per site. Reads A$modality_site. Writes outputs/tables/F_ModalitySite.csv.
  msw <- A$modality_site |> mutate(wt=round(as.numeric(wt))) |>
    filter(modality %in% c("Kemoterapi","Radioterapi","Bedah/Prosedur","Diagnostik/Penunjang")) |>
    mutate(modality=dplyr::recode(modality,"Kemoterapi"="Chemotherapy","Radioterapi"="Radiotherapy","Bedah/Prosedur"="Surgery/Procedure","Diagnostik/Penunjang"="Diagnostic/Support")) |>
    select(grp,modality,wt) |> tidyr::pivot_wider(names_from=modality, values_from=wt, values_fill=0)
  xlput("F_ModalitySite", msw)
  gt::gt(msw |> rename(Site=grp)) |>
    gt::fmt_number(columns=where(is.numeric), decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_paed <- function() {   # earlier chunk new-paediatric-cases-per-year-064
  # Table: Table F.3, Childhood cancer site (<18 y). Reads A$paed_cost, A$paed_sites. Writes outputs/tables/F_PaedSites.csv, F_PaedCost.csv.
  xlput("F_PaedSites", A$paed_sites |> mutate(wt_pts=round(wt_pts)))
  xlput("F_PaedCost", A$paed_cost)
  gt::gt(A$paed_sites |> mutate(wt_pts=round(wt_pts)) |> arrange(desc(wt_pts)) |>
     select(Site=grp, `Paediatric patients (sample)`=raw_pts, `Paediatric patients (weighted)`=wt_pts, `%`=pct)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_palliative <- function() {   # earlier chunk f-4-palliative-care-footprint-in-jkn-065
  # Table: Table F.4, Palliative-care footprint in JKN claims. Reads A$palliative, A$palliative_z515. Writes outputs/tables/F_Palliative.csv.
  pal <- data.frame(Marker=c("Patients with a palliative diagnosis code (Z51.5) on any hospital claim","Patients with a palliative INA-CBG description"),
    `Count (sample)`=c(A$palliative_z515$n, A$palliative$n_pts_palliative), check.names=FALSE)
  xlput("F_Palliative", pal)
  gt::gt(pal) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_mort <- function() {   # earlier chunk mortality-per-site-per-1-000-patients-068
  # Table: Table F.5, Mortality by cancer site. Reads A$mort_overall, A$mort_pstv18, A$mort_site. Writes outputs/tables/F_MortYear.csv, F_MortSite.csv.
  xlput("F_MortYear", A$mort_pstv18); xlput("F_MortSite", A$mort_site)
  mo <- A$mort_overall
  gt::gt(A$mort_site |> arrange(desc(mort_per1k)) |> mutate(wt_deaths=round(wt_deaths)) |>
     select(Site=grp, `Deaths (weighted)`=wt_deaths, `per 1,000 patients`=mort_per1k)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gt::data_color(columns=3, colors=scales::col_numeric(c("#fee2e2","#7f1d1d"),domain=NULL)) |>
    gfmt()
}

t_readmit <- function() {   # earlier chunk f-6-30-day-readmission-scheduled-cycle-v-070
  # Table: Table F.6, 30-day readmission by site (treatment-cycle proxy). Reads A$readmit, A$readmit_site. Writes its numbers to outputs/tables/ as CSV.
  gt::gt(A$readmit_site |> filter(!is.na(pct_readmit30)) |> arrange(desc(pct_readmit30)) |>
     mutate(n_stays=round(n_stays), raw_readmit=round(raw_readmit)) |>
     select(Site=grp, `Index stays (sample)`=n_stays, `Re-admit within 30d`=raw_readmit, `% 30-day readmission`=pct_readmit30)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_comorbid <- function() {   # earlier chunk g-1-main-comorbidities-074
  # Table: Table G.1, Main comorbidities of cancer patients. Reads A$comorbid. Writes outputs/tables/G_Comorbid.csv.
  xlput("G_Comorbid", A$comorbid)
  gt::gt(A$comorbid |> arrange(desc(pct)) |> select(Comorbidity=komorbid, `Patients (sample)`=n_pts, `%`=pct)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_comorbid_n <- function() {   # earlier chunk g-2-number-of-comorbidities-per-patient-076
  # Table: Table G.2, Distribution of comorbidity count per patient. Reads A$comorbid_count. Writes outputs/tables/G_ComorbidCount.csv.
  xlput("G_ComorbidCount", A$comorbid_count)
  gt::gt(A$comorbid_count |> select(`Number of comorbidities`=n_komorbid, `Patients (sample)`=n_pts, `%`=pct, `Reading`=bound)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_cost_year <- function() {   # earlier chunk h-1-total-cancer-fkrtl-spending-per-year-078
  cy <- A$cost_year
  # Table: Table H.1, Cancer FKRTL spending per year (in-sample & national projection). Writes outputs/tables/H_CostYear.csv.
  xlput("H_CostYear", cy)
  gt::gt(cy |> select(Year=yr, `Claims (sample)`=n_claims_raw,
                      `In-sample spending (IDR billion)`=cost_bil_insample,
                      `National-projection spending (IDR billion)`=cost_bil_proj,
                      `Mean/claim (IDR)`=mean_cost, `Median/claim (IDR)`=median_cost)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gt::fmt_number(columns=3:4, decimals=1, use_seps=TRUE) |>
    gt::fmt_number(columns=5:6, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_cost_site_setting <- function() {   # earlier chunk spending-per-setting-op-vs-ip-081
  # Table: Table H.2, Cancer spending by site (%d). Reads A$cost_latest_year, A$cost_setting, A$cost_site. Writes outputs/tables/H_CostSite.csv, H_CostSetting.csv.
  xlput("H_CostSite", A$cost_site); xlput("H_CostSetting", A$cost_setting)
  gt::gt(A$cost_site |> arrange(desc(total_bil)) |> select(Site=grp, `Patients (sample)`=n_pts, `Spending (IDR billion)`=total_bil, `Mean/patient (IDR)`=mean_cost, `Median/patient (IDR)`=median_cost)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gt::fmt_number(columns=3, decimals=1, use_seps=TRUE) |>
    gt::fmt_number(columns=4:5, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_cbg <- function() {   # earlier chunk h-3-costliest-ina-cbg-packages-083
  # Table: Table H.3, Top 15 INA-CBG packages by spending (%d). Reads A$cbg_top, A$cost_latest_year. Writes outputs/tables/H_CBGtop.csv.
  xlput("H_CBGtop", A$cbg_top)
  gt::gt(A$cbg_top |> mutate(cbg=stringr::str_to_title(tolower(cbg))) |> arrange(desc(total_bil_idr)) |>
     select(`INA-CBG package`=cbg, `Claims (sample)`=n_claims, `Spending (IDR billion)`=total_bil_idr, `Mean/claim (IDR)`=mean_cost)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gt::fmt_number(columns=3, decimals=1, use_seps=TRUE) |>
    gt::fmt_number(columns=4, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_pareto <- function() {   # earlier chunk cancer-share-of-jkn-fkrtl-spending-086
  pr <- A$pareto
  # Table: Table H.4, Cancer spending concentration (Pareto). Reads A$cancer_share_fkrtl, A$cost_latest_bil_insample, A$cost_latest_bil_proj, A$cost_latest_year. Writes outputs/tables/H_Pareto.csv.
  xlput("H_Pareto", pr)
  gt::gt(pr |> select(`Top % costliest patients`=top_pct, `% of total spending`=spend_share)) |>
    gfmt()
}

t_ses_rate <- function() {   # earlier chunk i-1-served-rate-by-membership-segment-088
  # Table: Table I.1, Served rate by membership segment. Reads A$ses_gradient. Writes outputs/tables/I_SESgradient.csv.
  xlput("I_SESgradient", A$ses_gradient |> mutate(ca_wt=round(ca_wt), genpop_wt=round(genpop_wt)))
  gt::gt(A$ses_gradient |> arrange(desc(rate_per100k)) |> mutate(ca_wt=round(ca_wt)) |>
     select(Segment=segmen, `Status`=pbi, `Patients (weighted)`=ca_wt, `per 100k`=rate_per100k)) |>
    gt::fmt_number(columns=3, decimals=0, use_seps=TRUE) |>
    gt::data_color(columns=4, colors=scales::col_numeric(c("#fee2e2","#16a34a"),domain=NULL)) |>
    gfmt()
}

t_equity_seg <- function() {   # earlier chunk median-cost-per-patient-091
  # Table. Reads A$equity_segment. Writes outputs/tables/I_EquitySegment.csv.
  xlput("I_EquitySegment", A$equity_segment)
  gt::gt(A$equity_segment |> filter(pbi!="Missing") |> mutate(wt_pts=round(wt_pts)) |>
     select(Status=pbi, `Patients (sample)`=n_pts, `Patients (weighted)`=wt_pts, `Mean visits`=mean_visits, `% inpatient`=pct_inp, `Median cost (IDR)`=median_cost)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gt::fmt_number(columns=6, decimals=0, use_seps=TRUE) |>
    gt::sub_missing(missing_text="-") |>
    gfmt()
}

t_island_equity <- function() {   # earlier chunk i-3-between-island-inequality-093
  # Table. Reads A$equity_island. Writes outputs/tables/I_EquityIsland.csv.
  xlput("I_EquityIsland", A$equity_island)
  gt::gt(A$equity_island |> mutate(wt_pts=round(wt_pts)) |> arrange(desc(mean_visits)) |>
     select(Island=island, `Patients (sample)`=n_pts, `Patients (weighted)`=wt_pts, `Mean visits`=mean_visits, `% inpatient`=pct_inp, `Median cost (IDR)`=median_cost)) |>
    gt::fmt_number(columns=2:3, decimals=0, use_seps=TRUE) |>
    gt::fmt_number(columns=6, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_conc_index <- function() {   # earlier chunk concentration-index-i6-095
  cid <- data.frame(
    Measure=c("CI utilisation (visit count)","CI ever inpatient"),
    CI=c(A$ci_visits$CI, A$ci_inp$CI)) |> filter(!is.na(CI)) |> arrange(CI)
  # Table: Table I.4, Concentration Index (I6). Writes its numbers to outputs/tables/ as CSV.
  gt::gt(cid |> mutate(Direction=ifelse(CI>0,"Pro-better-off","Pro-poor")) |> select(Measure, `Concentration Index`=CI, Direction)) |>
    gt::fmt_number(columns=2, decimals=3) |>
    gfmt()
}

t_ses_test <- function() {   # earlier chunk ses-gradient-test-chi-square-cramer-v-i5-097
  # Table: Table I.5, SES gradient (chi-square + Cramer V, I5). Reads A$ses_gradient_inp. Writes its numbers to outputs/tables/ as CSV.
  gt::gt(A$ses_gradient_inp$table |> arrange(desc(pct_pos)) |>
     select(Segment=seg, `Sample`=n, `% ever inpatient`=pct_pos)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gfmt()
}

t_age_std <- function() {   # earlier chunk age-standardised-burden-ratio-i7-099
  # Table: Table I.6, Age-standardised ratio (I7). Reads A$age_std_seg. Writes its numbers to outputs/tables/ as CSV.
  gt::gt(A$age_std_seg |> filter(!is.na(std_ratio)) |> mutate(crude_n=round(crude_n)) |>
     select(Segment=group, `Patients (weighted)`=crude_n, `Age-std ratio`=std_ratio)) |>
    gt::fmt_number(columns=2, decimals=0, use_seps=TRUE) |>
    gt::fmt_number(columns=3, decimals=3) |>
    gfmt()
}

t_riskesdas_prov <- function() {   # earlier chunk gap-ratio-served-community-103
  # Table: Table J.1, Community vs served prevalence triangulation per province. Reads A$riskesdas_national, A$riskesdas_prov. Writes outputs/tables/J_RiskesdasProv.csv.
  xlput("J_RiskesdasProv", A$riskesdas_prov)
  gt::gt(A$riskesdas_prov |> filter(!is.na(comm_permil), prov_name!="Unknown") |> arrange(desc(served_permil)) |>
     select(Province=prov_name, Island=island, `Community (per 1,000)`=comm_permil, `JKN served (per 1,000)`=served_permil, `Ratio`=gap_ratio)) |>
    gt::data_color(columns=4, colors=scales::col_numeric(c("#fee2e2","#16a34a"),domain=NULL)) |>
    gfmt()
}

t_validator <- function() {   # earlier chunk consistency-validation-qa-104
  # Table: Table Q.1, Numeric consistency validator. Reads A$validator. Writes outputs/tables/Q_Validator.csv.
  xlput("Q_Validator", A$validator)
  vl <- A$validator |> select(Check=check, Observed=observed, Expected=expected, Status=status)
  vl$Check <- c("Patients by stratum add up to the cohort", "Weighted patients are at least the sampled patients in every stratum", "Percentages of each characteristic in the table of patient characteristics add up to about 100",
                "The cohort has at least as many patients as the patients with a hospital claim", "Shares of spending by costliest patients stay between 0 and 100 and do not fall as the group of patients widens",
                "Percentages of readmission, severe casemix, referral link and comorbidity are between 0 and 100")   # plain-word labels of the six checks, same order as make_validator()
  gt::gt(vl) |>
    gt::tab_style(style=gt::cell_text(weight="bold"), locations=gt::cells_body(columns=Status)) |>
    gfmt()
}

# ---- Text tables of the paper (no data of the engine) ---------------------------------------------------------------------------------
# a table of text: knitr pipe table with right-aligned numeric columns
tab <- function(x, align = NULL, ...) {
  x <- as.data.frame(x, check.names = FALSE)
  if (is.null(align)) align <- ifelse(vapply(x, is.numeric, logical(1)), "r", "l")
  knitr::kable(x, format = "pipe", align = align, ...)
}

# the ten headline figures; reads the register N
t_headline <- function() {
  d <- data.frame(
    Figure = c("Served patients per 100,000 members, 2024", "Rise of the served rate since 2015", "Share of patients with breast cancer, 2015 to 2024",
               "Patients recorded in hospital claims only", "Hospital patients ever treated with chemotherapy and with radiotherapy", "Admissions followed by another admission within 30 days",
               "Spending on cancer in hospital, 2024, verified amount", "Share of the cancer spending taken by the costliest 10% of the patients",
               "Served rate of self-paying members against members subsidised by the national budget", "Served prevalence of the decade against community prevalence"),
    Value = c(N$rate24$text, paste0(N$rate_fold$text, "-fold"), N$breast_pct$text, N$cov_fkrtl$text, paste(N$pt_chemo$text, "and", N$pt_radio$text), N$readmit$text,
              paste0(N$ct24$text, " (", N$share24$text, " of hospital spending)"), N$par10$text, paste0(N$ses_ratio$text, "-fold"), paste0(N$rk_ratio$text, "-fold")),
    Section = c("@sec-rq1-trend", "@sec-rq1-trend", "@sec-rq1-sites", "@sec-rq3-levels", "@sec-rq4-modality", "@sec-rq5-readmit", "@sec-rq6-growth", "@sec-rq6-concentration", "@sec-rq7-segment", "@sec-results-rq8"),
    check.names = FALSE)
  tab(d, align = c("l", "r", "l"))
}

# hypotheses and the evidence missing from claims; no data
t_hypotheses <- function() tab(data.frame(
  Hypothesis = c("H1 Served population", "H2 Profile and geography", "H3 Pathway", "H4 Treatment", "H5 Hospital care and outcomes", "H6 Spending", "H7 Inequality"),
  Expectation = c(
    "The served rate rises over the decade and falls in the pandemic years, and breast cancer is the most frequent cancer.",
    "Women, middle-aged adults and the self-paying segment are over-represented among patients, patients concentrate in Java, and the served rate is lowest in the eastern provinces.",
    "Hospital claims record most patients, the referral link is recorded on a minority of hospital claims, and most referrals stay in the district.",
    "Surgery, chemotherapy and radiotherapy each reach a minority of the hospital patients, radiotherapy the fewest, and palliative care is almost absent from the claims.",
    "The stay is longest and the recorded mortality highest for stomach, liver, lung and blood cancers, admissions after treatment cycles are frequent, and most patients carry no tracked comorbidity.",
    "A minority of the patients carries most of the spending, admissions carry most of the spending although admissions are few, and cancer takes a small share of the hospital spending.",
    "Self-paying members are served at a higher rate than subsidised members, the intensity of service falls from Java to the eastern islands, and the patients served exceed the community prevalence in every province."),
  `Evidence missing from claims` = c(
    "People with cancer who are never diagnosed or who are treated outside the scheme, the stage and the date of diagnosis.",
    "A registry that gives the true distribution of cancer, and the oncology capacity of each province.",
    "Referrals that the field does not record, and the route of patients who arrive without a referral.",
    "Treatment outside the scheme, packages whose description does not name the treatment, and the intent of treatment.",
    "Cause of death, survival from the date of diagnosis, stage and the complications of treatment.",
    "Drugs and services paid outside the packages, out-of-pocket payment and the cost to the hospital.",
    "Household wealth, the distance to the nearest oncology centre and the stage at diagnosis.")))

# measures, definitions and denominators; no data
t_measures <- function() tab(data.frame(
  Measure = c("Patient", "Served patients in a year", "Served rate per 100,000 members", "New patients of a year", "Cancer site", "Primary-care contact", "Hospital claim and visit",
              "Admission and length of stay", "Coverage pattern", "Treatment modality", "Readmission within 30 days", "First contact by admission", "Recorded death", "Comorbidity",
              "Spending", "Served rate by segment", "Concentration index", "Community prevalence"),
  Definition = c(
    "A member with at least one claim that carries an ICD-10 code from C00 to C97 in a hospital diagnosis field (FKL15A, FKL16, FKL17A, FKL18, SDX) or in the primary-care field FKP15, 2015 to 2024.",
    "Patients with at least one qualifying claim in the year, each counted once, weighted by PSTV15.",
    "Weighted served patients of the year divided by the national membership of the scheme in the year, times 100,000.",
    "Patients whose first qualifying claim in the window falls in the year; 2015 is excluded.",
    "One of twelve named sites or the group of other sites, assigned from the ICD-10 codes of the patient by a fixed priority order.",
    "A primary-care record with a cancer code in FKP15.",
    "A hospital claim; an inpatient claim has FKL10 equal to 2 and every other claim is an outpatient visit.",
    "An inpatient claim; length of stay is the days between admission and discharge.",
    "The level of care that recorded the patient: primary care only, hospital only or both.",
    "Read from the INA-CBG package description: chemotherapy, radiotherapy, surgery or procedure, diagnostic work, inpatient care, consultation or other.",
    "An admission followed by another admission of the same patient within 30 days of discharge, whatever the reason.",
    "A patient whose first hospital claim is an admission with no earlier outpatient or primary-care record.",
    "A year of death in the member file (PSTV18); crude, uncensored, with no cause.",
    "Eight conditions in the admission diagnosis and the secondary diagnoses of hospital claims; a missing field is no diagnosis.",
    "The verified amount (FKL48) of claims with an amount above zero, weighted by the weight of the claim, nominal.",
    "Weighted patients per 100,000 weighted members of the segment in the sample, accumulated over 2015 to 2024.",
    "Twice the weighted covariance of the outcome with the fractional rank of the membership segment, divided by the mean of the outcome.",
    "Weighted share of Riskesdas 2018 respondents who answered that a doctor had ever diagnosed cancer (B10B04)."),
  `Denominator or unit` = c("Unique person", "Unique persons of the year", "National membership of the scheme", "Unique persons", "Unique person", "Contact", "Claim or visit",
    "Admission", "Unique person", "Claim; patient for the share ever treated", "Admission", "Unique person with a hospital claim", "Unique person", "Unique person with a hospital claim",
    "Claim; patient for the cost per patient", "Weighted members of the segment", "Patients in the claims", "Respondents of the survey")))

# diagnosis fields of the hospital claims by year, from the raw claims; writes outputs/tables/fields_by_year.csv (R/05_load.R)
t_fields <- function() xt_(FIELDS)
xt_ <- function(d) { d <- as.data.frame(d, check.names = FALSE)
  for (cn in names(d)) if (is.numeric(d[[cn]]) && cn != "Year") d[[cn]] <- formatC(d[[cn]], format = "d", big.mark = ",")
  knitr::kable(d, format = "pipe", align = c("l", rep("r", ncol(d) - 1)), row.names = FALSE) }

# named gaps in the evidence; no data
t_gaps <- function() tab(data.frame(
  Gap = c("Stage at diagnosis", "Date of diagnosis", "Survival", "Care outside the scheme", "Membership by province, segment and age", "Radiotherapy sessions and drugs", "Palliative care", "Oncology capacity by province"),
  `What is missing` = c("No TNM stage in the claims; the severity digit grades the hospital episode and exists for 2015 and 2016 only.",
    "The first claim in the window is not the start of the disease; a patient already ill in 2015 appears as new when the first claim comes later.",
    "The member file gives a year of death and no cause, and the deaths are crude and uncensored.",
    "Patients treated privately or abroad do not appear, and the share is unknown.",
    "The national membership is taken from the published series of the national social security council and the weighted sample members differ; no verified source for every year.",
    "Packages name the modality and not the drug, the number of sessions or the intent of treatment.",
    "No package names palliative care, and 141 patients carry the code Z51.5.",
    "The number of oncology centres, radiotherapy machines and specialists by province is not in the claims.")))

# reading of the seven hypotheses against the claims; reads the register N
t_hyp_read <- function() tab(data.frame(
  Hypothesis = c("H1 Served population", "H2 Profile and geography", "H3 Pathway", "H4 Treatment", "H5 Hospital care and outcomes", "H6 Spending", "H7 Inequality"),
  Verdict = rep("Supported", 7),
  `Evidence in the claims` = c(
    paste0("The served rate rose ", N$rate_fold$text, "-fold, fell by ", N$pand_drop$text, " from 2019 to 2021 and passed the earlier peak in 2023; breast cancer holds ", N$breast_pct$text, " of the patients."),
    paste0("Women are ", N$fem_pat$text, " of the patients, the self-paying segment is over-represented ", N$ri_pbpu$text, " times, Java holds ", N$java_pct_k$text, " of the patients, and the served rate is ", N$desert_ratio$text, " times lower in ", N$desert_lo_name$text, " than in ", N$desert_hi_name$text, "."),
    paste0("Hospital claims record ", N$cov_any_fkrtl$text, " of the patients, the referral link is on ", N$ref24$text, " of the hospital claims in 2024, and ", N$refgeo_same$text, " of the admissions with a recorded referrer are in the district."),
    paste0("Surgery or a procedure ", N$pt_surg$text, ", chemotherapy ", N$pt_chemo$text, " and radiotherapy ", N$pt_radio$text, " of the hospital patients; ", N$z515_n$text, " patients carry a palliative code."),
    paste0("The stay is ", N$los_hi$text, " days for stomach cancer against ", N$los_lo$text, " for breast cancer, recorded deaths per 1,000 patients are ", N$mort_lung$text, " for lung cancer, ", N$readmit$text, " of the admissions are followed by another within 30 days, and ", N$cm0$text, " of the patients carry no tracked condition."),
    paste0("The costliest 10% of the patients take ", N$par10$text, " of the spending, inpatient claims take ", N$inp_pct$text, " of the spending, and cancer takes ", N$share24$text, " of the hospital spending."),
    paste0("The served rate of the self-paying segment is ", N$ses_ratio$text, " times the rate of the segment subsidised by the national budget, patients in Java average ", N$vis_java$text, " visits against ", N$vis_mp$text, " in Maluku and Papua, and the patients served exceed the community prevalence in every province (ratio from ", N$gap_lo$text, " to ", N$gap_hi$text, ")."))))

# statements of the third edition that change, old against new; reads the register N
t_corrections <- function() tab(data.frame(
  Statement = c("Districts with the most patients", "Cancers at the top of the ranking", "Patients served and the share of hospital spending", "Care within the own area", "Referring facility",
                "Provinces with the lowest served rate", "Years with a recorded referral link", "Palliative care", "Severity of the casemix", "Gradient between segments", "Mortality by site"),
  `Third edition` = c(
    "Shown by area code only, with the statement that the districts are oncology referral centres of major cities.",
    "Breast and cervical cancer occupy the top two ranks.",
    "About 2.9 million members are served and absorb 5.23% of hospital spending in 2024.",
    "Care of cancer patients: 94.5% within the own province and 86.6% within the own district or city.",
    "Most referrals are from hospital to hospital, so patients enter the referral system after an initial stage.",
    "Service deserts concentrate in eastern Indonesia and Nusa Tenggara.",
    "The link is populated from about 2018 to 2023.",
    "Palliative care is almost entirely uncoded, a serious under-coding.",
    "Severity III is rare because most cancer codes carry no severity marker.",
    "An inverse care law pattern that signals access barriers among vulnerable groups.",
    "Highest for lung, leukaemia and liver cancer, sites with poor prognosis and late detection."),
  `This edition` = c(
    paste0("Named through the crosswalk of the statistics agency; ", N$dist_java$text, " of the twenty districts are in Java and the districts are populous."),
    paste0("Breast cancer is first (", N$breast_pct$text, "), colorectal cancer second (", N$colorectal_pct$text, ") and cervical cancer third (", N$cervix_pct$text, ")."),
    paste0("The 2.9 million patients are the patients of the decade; ", N$w24$text, " patients are served in 2024, and cancer takes ", N$share24$text, " of hospital spending."),
    paste0("The measure is the registered primary-care facility of all members of the regular sample: ", N$mf_prov$text, " in the province and ", N$mf_kab$text, " in the district of residence; the numbers are unchanged."),
    paste0("Of the admissions with a recorded referrer, ", N$referrer_hosp$text, " name a hospital; the field does not say whether the hospital is the admitting hospital, and the paper draws no conclusion about the stage."),
    paste0("The six lowest are ", N$desert_six$text, "."),
    paste0("The link is recorded from 2018 and is still recorded in 2024 (", N$gate_out24$text, " of outpatient claims)."),
    paste0("No package names palliative care and ", N$z515_n$text, " patients carry the code Z51.5; the claims cannot tell uncoded care from care outside the scheme."),
    "The digit exists in the data for 2015 and 2016 only, and the share of severity III is zero from 2017 because the field then holds descriptions.",
    "An association with the membership segment; the claims cannot separate access, disease and diagnosis.",
    "Crude recorded deaths per 1,000 patients; the paper makes no statement about prognosis or stage.")))

# the exhibits of the earlier edition and their place in this paper; reads data/exhibit_map.csv
t_exhibit_map <- function() tab(utils::read.csv("data/exhibit_map.csv", stringsAsFactors = FALSE, check.names = FALSE))

# the code map; no data
t_code_map <- function() tab(data.frame(
  Script = c("R/00_extract.R", "R/00_riskesdas.R", "R/01_clean.R", "R/02_tables.R", "R/03_raw.R", "R/04_setup.R", "R/05_load.R", "R/06_house.R", "R/07_text_helpers.R", "R/08_numbers.R",
             "R/09_figures.R", "R/10_tables.R", "R/11_workbook.R", "R/12_revisions.R", "R/arc_style.R", "R/sql_engine/"),
  `What it does` = c("Database step, run once by an authorised person: draws the raw hospital claims of the case patients and the primary-care contacts, with no decision.",
    "Counts the Riskesdas 2018 answer on cancer by province from the survey file (first run only).",
    "Loads the aggregate tables and the cost bundle, gives English labels, and switches to the raw claims when the raw files exist.",
    "Builds the tables the bundle lacks: service deserts, the tests and indices of inequality, the Riskesdas comparison and the consistency checks.",
    "Recomputes spending, comorbidity, readmission, first contact and the referral link from the raw claims, and writes the comparison with the printed values.",
    "Packages, options and folders.", "Loads the data of the paper and the diagnosis fields of the raw claims.", "Chart colours, chart theme without titles, and the helpers that write the numbers behind every exhibit.",
    "Number formats and the register of numbers.", "Every number quoted in the text, computed once.", "The 55 figures.", "The tables.", "The companion workbook.", "The rows of the revision history.",
    "Chart theme and table style of the house.", "The database engines that wrote the bundles, kept for the record and not run."),
  Reads = c("Database (read only)", "Survey file of the Dataverse", "cancer_jkn_aggregates.rds, cancer_jkn_cost_fkl48.rds, data/frozen/", "A", "data/raw/", "-", "R/01_clean.R, data/raw/", "R/arc_style.R", "-", "A, pt, data/",
            "A, pt, R/06_house.R", "A, R/08_numbers.R", "XL", "N", "-", "-"),
  Writes = c("data/raw/", "data/riskesdas2018_b10b04_province.csv", "-", "-", "outputs/tables/raw_vs_published.csv, outputs/tables/revision_raw_vs_frozen.csv", "outputs/", "outputs/tables/fields_by_year.csv", "outputs/tables/", "outputs/_numbers.csv", "-",
             "outputs/tables/*_fig1.csv", "outputs/tables/*.csv", "outputs/tables_cancer.xlsx", "-", "-", "-"),
  check.names = FALSE))
t_summary <- function() {   # earlier chunk executive-summary-003
  # Table: Executive Summary, Cancer in JKN 2015-2024. Reads A$cancer_share_fkrtl, A$cohort_flow, A$cost_latest_bil_insample, A$cost_latest_bil_proj, A$modality_pt and more. Writes outputs/tables/Summary.csv.
  cf <- A$cohort_flow
  n_ca <- nrow(pt); n_ca_wt <- round(sum(pt$w))
  top3 <- A$site_total |> filter(grp!="Other (other C codes)") |> head(3)
  es <- data.frame(
    Indicator=c(
      "Cancer patients served (raw sample)",
      "Weighted national projection (patients ever served 2015-2024)",
      "Served prevalence per 100,000 members (2024)",
      "Most frequent site (unique patients)",
      paste0("Cancer FKRTL spending ", A$cancer_share_fkrtl$year, " (national projection)"),
      paste0("Cancer share of JKN FKRTL spending (", A$cancer_share_fkrtl$year, ")"),
      "Cost concentration: spending share of top 10% costliest patients",
      "Patients receiving chemotherapy / radiotherapy / surgery (ever)",
      "Childhood cancer (<18 years)",
      "Community prevalence (Riskesdas 2018, self-report) vs served 2024"),
    Value=c(
      fmt(n_ca),
      paste0(fmt(n_ca_wt)," members"),
      paste0(A$prev_year_total$rate_per100k[A$prev_year_total$yr==2024]," / 100k"),
      paste0(top3$grp[1]," (",top3$pct[1],"%), ",top3$grp[2]," (",top3$pct[2],"%), ",top3$grp[3]," (",top3$pct[3],"%)"),
      paste0("IDR ", fmt(A$cost_latest_bil_proj)," billion (national projection; raw in-sample IDR ", fmt(A$cost_latest_bil_insample)," billion)"),
      paste0(A$cancer_share_fkrtl$pct,"%"),
      paste0(A$pareto$spend_share[A$pareto$top_pct==10],"%"),
      paste0(A$modality_pt$pct_chemo,"% / ",A$modality_pt$pct_radio,"% / ",A$modality_pt$pct_surgery,"%"),
      paste0(fmt(A$paed_total$n_paed)," patients (",A$paed_total$pct_paed,"% of cohort)"),
      paste0(A$riskesdas_national$prev_permil," per 1000 vs ",round(A$prev_year_total$rate_per100k[A$prev_year_total$yr==2024]/10,2)," per 1000")))
  xlput("Summary", es)
  gt::gt(es) |>
    gfmt()
}

t_revision_changes <- function() {   # earlier chunk revision-changes
  # Table R.1: every figure of the printed 3 July edition that changes in edition 3, old against new. Old = data/published_values.csv
  # (printed values of edition 2); new = this render. Reads data/published_values.csv, A; writes outputs/tables/revision-changes.csv.
  pubv <- read.csv("data/published_values.csv", stringsAsFactors = FALSE)
  pvv  <- function(obj, key) pubv$value[pubv$object == obj & pubv$group == key]
  f1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
  f0 <- function(x) formatC(round(x), format = "d", big.mark = ",")
  f2 <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")
  rows <- list()
  add  <- function(item, old, new) rows[[length(rows) + 1]] <<- data.frame(Item = item, `Edition 2` = old, `Edition 3` = new, check.names = FALSE)
  chk  <- function(item, old, new, fmt_ = f1) { if (length(old) == 1 && !is.na(new) && !isTRUE(all.equal(old, new))) add(item, fmt_(old), fmt_(new)) }
  ## comorbidity: shares on the patients with a hospital claim; "3 or more" bounded or exact
  for (i in seq_len(nrow(A$comorbid))) chk(paste0("Comorbidity, % of patients: ", A$comorbid$komorbid[i]), pvv("comorbid_pct", A$comorbid$komorbid[i]), A$comorbid$pct[i])
  for (k in seq_len(nrow(A$comorbid_count))) {
    b <- A$comorbid_count$n_komorbid[k]; po <- pvv("comorbid_count_pct", b); pn <- A$comorbid_count$pct[k]; bd <- A$comorbid_count$bound[k]
    if (!isTRUE(all.equal(po, pn))) add(paste0("Comorbidities per patient, ", b, ", % of patients"), f1(po), if (bd == "exact") f1(pn) else paste(bd, f1(pn)))
  }
  no <- pvv("comorbid_count_n", "3+"); nn <- A$comorbid_count$n_pts[A$comorbid_count$n_komorbid == "3+"]
  if (!isTRUE(all.equal(no, nn))) add("Patients with three or more tracked comorbidities", f0(no), if (RAW_MODE) f0(nn) else paste("at most", f0(nn)))
  ## spending of the latest year and the whole-period cost table (identical until the raw claims are extracted)
  for (y in A$cost_year$yr) { chk(paste0("Cancer FKRTL spending ", y, ", billion IDR (weighted)"), pvv("cost_year_proj_bil", as.character(y)), A$cost_year$cost_bil_proj[A$cost_year$yr == y])
    chk(paste0("Cancer FKRTL claims ", y, " (sample)"), pvv("cost_year_claims", as.character(y)), A$cost_year$n_claims_raw[A$cost_year$yr == y], f0) }
  for (p in A$pareto$top_pct) chk(paste0("Share of spending by the costliest ", p, "% of patients, %"), pvv("pareto_spend_share", as.character(p)), A$pareto$spend_share[A$pareto$top_pct == p])
  chk("Cancer share of JKN FKRTL spending 2024, %", pvv("cancer_share_fkrtl_2024", "2024"), A$cancer_share_fkrtl$pct, f2)
  ## consistency check
  add("Consistency check, Table 1 percentages sum to 100: observed", "99.7", f1(A$validator$observed[3]))
  chg <- do.call(rbind, rows)
  chg <- chg[chg[["Edition 2"]] != chg[["Edition 3"]], ]
  addXL("revision-changes", chg)
  gt::gt(chg) |>
    gfmt()
}
