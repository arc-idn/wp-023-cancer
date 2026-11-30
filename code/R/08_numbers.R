# Step 8. The number register: every number quoted in the text is computed here from the objects of R/05_load.R (list A and the patient table)
# and registered once under a key; the text reads N$key$text. A number of the literature is registered with its source in a comment. Reads A, pt,
# FIELDS, data/published_values.csv and outputs/tables/raw_vs_published.csv; writes nothing.

fold <- function(x) if (x < 2) f(x, 2) else f(x, 1)
yr_  <- function(d, y, col, ycol = "yr") d[[col]][d[[ycol]] == y]
cnt  <- function(x) f(x, 0)

## ---- Literature: figures quoted from the sources of references.bib ------------------------------------------------------------------
num("gco_new", 474083, "474,083"); num("gco_deaths", 283299, "283,299"); num("gco_prev5", 1130213, "1,130,213")     # GLOBOCAN 2024, Indonesia [gco2024]
num("gco_breast", 93236, "93,236"); num("gco_breast_pct", 19.7, "19.7%"); num("gco_lung_pct", 12.3, "12.3%")                                              # [gco2024]
num("sullivan_need", 80, "80%"); num("sullivan_access", 25, "25%")                                                      # [sullivan2015]
num("hanna_lo", 1.06, "1.06"); num("hanna_hi", 1.08, "1.08")                                                            # [hanna2020]
num("darmawan_n", 34904, "34,904"); num("darmawan_sev", 0.78, "0.78"); num("darmawan_death", 0.67, "0.67")             # [darmawan2025]
num("setyawan_n", 4959, "4,959"); num("setyawan_met", 20.1, "20.1%")                                                    # [setyawan2023]
num("ste_wsr", 140.6, "140.6")                                                                                           # [steliarova2017]

## ---- Data: sample, cohort, weights -----------------------------------------------------------------------------------------------------
dz <- A$design
num("n_members", dz$reg_indiv, cnt(dz$reg_indiv)); num("n_hh", dz$reg_hh, cnt(dz$reg_hh)); num("hh_ratio", dz$reg_per_hh, f(dz$reg_per_hh, 2))
num("n_cohort", A$n_ca_pts, cnt(A$n_ca_pts)); num("n_fkrtl", cf$fkrtl_ca_pts, cnt(cf$fkrtl_ca_pts)); num("n_fktp", cf$fktp_ca_pts, cnt(cf$fktp_ca_pts))
num("n_wt_cohort", sum(pt$w), cnt(sum(pt$w))); num("n_rows", A$meta$ca_rows, cnt(A$meta$ca_rows))
num("n_benign", A$excluded_codes$n_benign_insitu, cnt(A$excluded_codes$n_benign_insitu)); num("n_hist", A$excluded_codes$n_history, cnt(A$excluded_codes$n_history))
num("n_screen", A$excluded_codes$n_screening, cnt(A$excluded_codes$n_screening))
st <- A$site_total
num("other_pct", st$pct[grepl("^Other", st$grp)], pct(st$pct[grepl("^Other", st$grp)]))
num("n_hosp", N_SCAN, cnt(N_SCAN)); num("n_claims_raw", N_CLAIMS_RAW, cnt(N_CLAIMS_RAW))
mw <- A$member_year
num("memw15", mw$wt[mw$yr == 2015], f(mw$wt[mw$yr == 2015] / 1e6, 0)); num("memw24", mw$wt[mw$yr == 2024], f(mw$wt[mw$yr == 2024] / 1e6, 0))
dj <- A$djsn
num("djsn15", yr_(dj, 2015, "djsn_mil"), f(yr_(dj, 2015, "djsn_mil"), 1)); num("djsn24", yr_(dj, 2024, "djsn_mil"), f(yr_(dj, 2024, "djsn_mil"), 1))
num("w_min", min(pt$w), f(min(pt$w), 1)); num("w_max", max(pt$w), f(max(pt$w), 1)); num("w_med", stats::median(pt$w), f(stats::median(pt$w), 1))
rvp <- utils::read.csv("outputs/tables/raw_vs_published.csv", stringsAsFactors = FALSE)
rvp <- rvp[!is.na(rvp$published) & !is.na(rvp$recomputed), ]
dec_ <- function(x) vapply(x, function(v) { s <- format(v, scientific = FALSE, trim = TRUE); if (grepl("\\.", s)) nchar(sub("^.*\\.", "", s)) else 0L }, 0L)   # decimals of a printed value
same_ <- abs(rvp$recomputed - rvp$published) <= 0.5 * 10^(-dec_(rvp$published)) + 1e-9          # a printed value is compared at the precision it was printed with
num("pub_n", nrow(rvp), cnt(nrow(rvp))); num("pub_same", sum(same_), cnt(sum(same_))); num("pub_diff", sum(!same_), cnt(sum(!same_)))
num("pub_maxdiff", max(abs(rvp$published - rvp$recomputed)[!same_]), f(max(abs(rvp$published - rvp$recomputed)[!same_]), 0))
stopifnot("every differing cell of the parity table must belong to the readmission table" = all(rvp$object[!same_] == "readmit_site"))

## ---- RQ1: size and trend ---------------------------------------------------------------------------------------------------------------
pv <- A$prev_year_total; ic <- A$incidence
rt <- setNames(pv$rate_per100k, pv$yr); wt_ <- setNames(pv$wt_pts, pv$yr); rw <- setNames(pv$raw_pts, pv$yr)
num("w15", wt_[["2015"]], cnt(wt_[["2015"]])); num("w24", wt_[["2024"]], cnt(wt_[["2024"]]))
num("rate15", rt[["2015"]], f(rt[["2015"]], 1)); num("rate16", rt[["2016"]], f(rt[["2016"]], 1)); num("rate17", rt[["2017"]], f(rt[["2017"]], 1))
num("rate19", rt[["2019"]], f(rt[["2019"]], 1)); num("rate21", rt[["2021"]], f(rt[["2021"]], 1)); num("rate24", rt[["2024"]], f(rt[["2024"]], 1))
num("w_fold", wt_[["2024"]] / wt_[["2015"]], fold(wt_[["2024"]] / wt_[["2015"]]))
num("mem_fold", yr_(dj, 2024, "djsn_mil") / yr_(dj, 2015, "djsn_mil"), fold(yr_(dj, 2024, "djsn_mil") / yr_(dj, 2015, "djsn_mil")))
num("rate_fold", rt[["2024"]] / rt[["2015"]], fold(rt[["2024"]] / rt[["2015"]]))
num("raw15", rw[["2015"]], cnt(rw[["2015"]])); num("raw16", rw[["2016"]], cnt(rw[["2016"]])); num("raw17", rw[["2017"]], cnt(rw[["2017"]])); num("raw24", rw[["2024"]], cnt(rw[["2024"]]))
num("pand_drop", 100 * (1 - rt[["2021"]] / rt[["2019"]]), pct(100 * (1 - rt[["2021"]] / rt[["2019"]])))
num("rate24_vs17", rt[["2024"]] / rt[["2017"]], f(rt[["2024"]] / rt[["2017"]], 2))
ir <- setNames(ic$inc_per100k, ic$yr); iw <- setNames(ic$wt_new, ic$yr)
num("new24", iw[["2024"]], cnt(iw[["2024"]]))
num("new_share24", 100 * iw[["2024"]] / wt_[["2024"]], pct(100 * iw[["2024"]] / wt_[["2024"]])); num("new_share17", 100 * iw[["2017"]] / wt_[["2017"]], pct(100 * iw[["2017"]] / wt_[["2017"]]))
num("inc16", ir[["2016"]], f(ir[["2016"]], 1)); num("inc17", ir[["2017"]], f(ir[["2017"]], 1)); num("inc21", ir[["2021"]], f(ir[["2021"]], 1)); num("inc24", ir[["2024"]], f(ir[["2024"]], 1))
num("served_vs_prev5", wt_[["2024"]] / 1130213, pct(100 * wt_[["2024"]] / 1130213, 0))
num("cont17", rt[["2017"]] - ir[["2017"]], f(rt[["2017"]] - ir[["2017"]], 1)); num("cont24", rt[["2024"]] - ir[["2024"]], f(rt[["2024"]] - ir[["2024"]], 1))
sp <- function(g) st$pct[st$grp == g]
num("breast_pct", sp("Breast (C50)"), pct(sp("Breast (C50)"))); num("colorectal_pct", sp("Colorectal (C18-21)"), pct(sp("Colorectal (C18-21)")))
num("cervix_pct", sp("Cervix (C53)"), pct(sp("Cervix (C53)"))); num("lymphoma_pct", sp("Lymphoma (C81-88)"), pct(sp("Lymphoma (C81-88)"))); num("lung_pct", sp("Lung/Bronchus (C33-34)"), pct(sp("Lung/Bronchus (C33-34)")))
s24 <- A$site_2024; sp24 <- function(g) s24$pct[s24$grp == g]
num("breast_pct24", sp24("Breast (C50)"), pct(sp24("Breast (C50)"))); num("colorectal_pct24", sp24("Colorectal (C18-21)"), pct(sp24("Colorectal (C18-21)")))
num("lung_pct24", sp24("Lung/Bronchus (C33-34)"), pct(sp24("Lung/Bronchus (C33-34)"))); num("ovary_pct24", sp24("Ovary (C56)"), pct(sp24("Ovary (C56)")))
sy <- A$site_year; sy$g <- as.character(sy$grp)
b15 <- sy$wt_pts[sy$yr == 2015 & sy$g == "Breast (C50)"]; b24 <- sy$wt_pts[sy$yr == 2024 & sy$g == "Breast (C50)"]
nb15 <- sum(sy$wt_pts[sy$yr == 2015 & sy$g != "Breast (C50)"]); nb24 <- sum(sy$wt_pts[sy$yr == 2024 & sy$g != "Breast (C50)"])
num("breast15", b15, cnt(b15)); num("breast24", b24, cnt(b24)); num("breast_fold", b24 / b15, fold(b24 / b15)); num("nonbreast_fold", nb24 / nb15, fold(nb24 / nb15))
num("breast_pct15", 100 * b15 / sum(sy$wt_pts[sy$yr == 2015]), pct(100 * b15 / sum(sy$wt_pts[sy$yr == 2015])))
i3 <- A$top_icd3; ip <- function(code) pct(i3$pct[i3$icd3 == code], 1)
num("c50_pct", 0, ip("C50")); num("c49_pct", 0, ip("C49")); num("c44_pct", 0, ip("C44")); num("c43_pct", 0, ip("C43")); num("c76_pct", 0, ip("C76"))

## ---- RQ2: profile and geography ---------------------------------------------------------------------------------------------------------
t1 <- A$table1; tv <- function(ch, lv, col) t1[[col]][t1$char == ch & t1$level == lv]
num("fem_pat", tv("Sex", "Female", "Overall"), pct(tv("Sex", "Female", "Overall"))); num("fem_mem", tv("Sex", "Female", "GeneralPop"), pct(tv("Sex", "Female", "GeneralPop")))
for (a in c("40-59", "<18", "≥60")) { k <- switch(a, "40-59" = "a4059", "<18" = "a18", "a60")
  num(paste0(k, "_pat"), tv("Age group", a, "Overall"), pct(tv("Age group", a, "Overall"))); num(paste0(k, "_mem"), tv("Age group", a, "GeneralPop"), pct(tv("Age group", a, "GeneralPop"))) }
as_ <- A$age_sex; as_$f <- grepl("Perempuan|Female", as_$sex_lab)
num("a4059_f", 0, pct(100 * sum(as_$wt_pts[as_$f & as_$age_kat == "40-59"]) / sum(as_$wt_pts[as_$f])))
num("a4059_m", 0, pct(100 * sum(as_$wt_pts[!as_$f & as_$age_kat == "40-59"]) / sum(as_$wt_pts[!as_$f])))
num("pbpu_pat", 0, pct(tv("Membership segment", "PBPU (self-paying)", "Overall"))); num("pbpu_mem", 0, pct(tv("Membership segment", "PBPU (self-paying)", "GeneralPop")))
num("ri_pbpu", 0, f(tv("Membership segment", "PBPU (self-paying)", "Overall") / tv("Membership segment", "PBPU (self-paying)", "GeneralPop"), 2))
pbi_o <- tv("Membership segment", "PBI APBN", "Overall") + tv("Membership segment", "PBI APBD", "Overall"); pbi_g <- tv("Membership segment", "PBI APBN", "GeneralPop") + tv("Membership segment", "PBI APBD", "GeneralPop")
num("pbi_pat", pbi_o, pct(pbi_o)); num("pbi_mem", pbi_g, pct(pbi_g)); num("pbi_repr", pbi_o / pbi_g, f(pbi_o / pbi_g, 2))
num("w3_pat", 0, pct(tv("Ward class", "Ward class III", "Overall"))); num("w3_mem", 0, pct(tv("Ward class", "Ward class III", "GeneralPop")))
gi <- A$geo_island; gp <- function(i) gi$pct[gi$island == i]
num("java_pct", gp("Jawa"), pct(gp("Jawa"))); num("java_pct_k", 0, pct(tv("Island", "Jawa", "Overall"))); num("java_mem", 0, pct(tv("Island", "Jawa", "GeneralPop")))
num("mp_pct", gp("Maluku-Papua"), pct(gp("Maluku-Papua"))); num("mp_mem", 0, pct(tv("Island", "Maluku-Papua", "GeneralPop"))); num("sum_pct", gp("Sumatera"), pct(gp("Sumatera")))
gv <- A$geo_prov; gtot <- sum(gv$wt_pts)
num("top3_pct", 0, pct(100 * sum(gv$wt_pts[gv$prov_name %in% c("Jawa Barat", "Jawa Timur", "Jawa Tengah")]) / gtot))
num("jkt_pct", 0, pct(100 * sum(gv$wt_pts[gv$prov_name == "DKI Jakarta"]) / gtot))
DIST <- local({
  xw <- utils::read.csv("data/xwalk_bps_kemendagri.csv", stringsAsFactors = FALSE)
  d <- A$district_prev |> dplyr::mutate(wt_pts = round(wt_pts), kab = as.integer(kab)) |> dplyr::arrange(dplyr::desc(wt_pts))
  nm <- tools::toTitleCase(tolower(xw$kab_name_canonical[match(d$kab, xw$bps_code)])); d$city <- grepl("^Kota ", nm); d$name <- ifelse(d$city, nm, paste("Kabupaten", nm))
  d })
d20 <- DIST[1:20, ]
num("dist20_pct", 0, pct(100 * sum(d20$wt_pts) / sum(DIST$wt_pts)))
dn <- function(i) DIST$name[i]
num("dist1_name", 0, dn(1)); num("dist2_name", 0, dn(2)); num("dist3_name", 0, dn(3)); num("dist1_wt", 0, cnt(DIST$wt_pts[1]))
num("dist_java", 0, as.character(sum(floor(d20$kab / 100) %in% 31:36)))
num("dist_med", stats::median(DIST$raw_pts), f(stats::median(DIST$raw_pts), 0)); num("dist_lt10", sum(DIST$raw_pts < 10), cnt(sum(DIST$raw_pts < 10)))
sd_ <- A$service_deserts[order(A$service_deserts$per_1000), ]
num("desert_lo", sd_$per_1000[1], f(sd_$per_1000[1], 2)); num("desert_hi", max(sd_$per_1000), f(max(sd_$per_1000), 2))
num("desert_lo_name", 0, sd_$prov_name[1]); num("desert_hi_name", 0, sd_$prov_name[which.max(sd_$per_1000)])
num("desert_ratio", max(sd_$per_1000) / sd_$per_1000[1], f(max(sd_$per_1000) / sd_$per_1000[1], 1))
six <- sd_$prov_name[1:6]; num("desert_six", 0, paste0(paste(six[1:5], collapse = ", "), " and ", six[6])); num("desert_six_hi", sd_$per_1000[6], f(sd_$per_1000[6], 2))

## ---- RQ3: pathway ------------------------------------------------------------------------------------------------------------------------
cv <- setNames(A$coverage$pct, A$coverage$grpc)
num("cov_fkrtl", cv[["FKRTL saja"]], pct(cv[["FKRTL saja"]])); num("cov_both", cv[["FKTP + FKRTL"]], pct(cv[["FKTP + FKRTL"]])); num("cov_fktp", cv[["FKTP saja"]], pct(cv[["FKTP saja"]]))
num("cov_any_fktp", 0, pct(cv[["FKTP saja"]] + cv[["FKTP + FKRTL"]])); num("cov_any_fkrtl", 0, pct(cv[["FKRTL saja"]] + cv[["FKTP + FKRTL"]]))
fy <- A$fktp_year; num("fktp15", 0, cnt(yr_(fy, 2015, "wt"))); num("fktp24", 0, cnt(yr_(fy, 2024, "wt"))); num("fktp_fold", 0, fold(yr_(fy, 2024, "wt") / yr_(fy, 2015, "wt")))
fd <- A$fktp_dx; fd$wt <- as.numeric(fd$wt)
num("fktp_breast", 0, pct(100 * fd$wt[fd$grp == "Breast (C50)"] / sum(fd$wt))); num("fktp_other", 0, pct(100 * fd$wt[grepl("^Other", fd$grp)] / sum(fd$wt)))
uy <- A$util_year; uv <- function(l, y) uy$wt_visits[uy$lvl == l & uy$yr == y]
num("util_out", 0, fold(uv("fkrtl_out", 2024) / uv("fkrtl_out", 2015))); num("util_inp", 0, fold(uv("fkrtl_inp", 2024) / uv("fkrtl_inp", 2015))); num("util_fktp", 0, fold(uv("fktp", 2024) / uv("fktp", 2015)))
num("out15", 0, cnt(uv("fkrtl_out", 2015))); num("out24", 0, cnt(uv("fkrtl_out", 2024))); num("out_per_inp", 0, f(uv("fkrtl_out", 2024) / uv("fkrtl_inp", 2024), 1))
rr <- setNames(A$referral_rate_year$pct_via_fktp, A$referral_rate_year$yr)
for (y in c(16, 17, 18, 19, 24)) num(paste0("ref", y), 0, pct(rr[[paste0("20", y)]]))
num("ref_lo", 0, pct(min(rr[as.character(2019:2024)]))); num("ref_hi", 0, pct(max(rr[as.character(2019:2024)])))
rg <- A$ref_gate_lvl; gv_ <- function(l, y) rg$pct_gate[rg$lvl == l & rg$yr == y]
num("gate_out19", 0, pct(gv_("out", 2019))); num("gate_inp19", 0, pct(gv_("inp", 2019))); num("gate_out24", 0, pct(gv_("out", 2024))); num("gate_inp24", 0, pct(gv_("inp", 2024)))
rf <- A$referrer_type; rfp <- function(p) pct(rf$pct[rf$perujuk == p][1])
num("referrer_hosp", 0, rfp("Rumah Sakit")); num("referrer_pusk", 0, rfp("Puskesmas")); num("referrer_gp", 0, rfp("Dokter Umum")); num("referrer_clinic", 0, rfp("Klinik Pratama"))
g <- A$referral_geo
num("refgeo_same", 0, pct(100 * g$same_kab / g$tot)); num("refgeo_cross", 0, pct(100 * g$cross_kab / g$tot)); num("refgeo_prov", 0, pct(100 * g$cross_prov / g$tot))
num("refgeo_same_n", 0, cnt(g$same_kab)); num("refgeo_tot", 0, cnt(g$tot))
num("mf_prov", 0, pct(A$mf_geo$same_prov)); num("mf_kab", 0, pct(A$mf_geo$same_kab))
mp <- A$mf_geo_prov |> dplyr::filter(!is.na(prov_name), prov_name != "Unknown")
num("mfp_lo", 0, pct(min(mp$pct_same_kab))); num("mfp_hi", 0, pct(max(mp$pct_same_kab)))
num("mfp_lo_name", 0, mp$prov_name[which.min(mp$pct_same_kab)]); num("mfp_hi_name", 0, mp$prov_name[which.max(mp$pct_same_kab)])

## ---- RQ4: treatment ------------------------------------------------------------------------------------------------------------------------
mpt <- A$modality_pt
num("pt_surg", 0, pct(mpt$pct_surgery)); num("pt_chemo", 0, pct(mpt$pct_chemo)); num("pt_radio", 0, pct(mpt$pct_radio))
mt <- A$modality_total; mraw <- function(m) mt$raw[mt$modality == m]
num("rt_claims", 0, cnt(mraw("Radioterapi"))); num("ct_claims", 0, cnt(mraw("Kemoterapi"))); num("sg_claims", 0, cnt(mraw("Bedah/Prosedur")))
num("rt_per_pt", 0, f(mraw("Radioterapi") / (mpt$pct_radio / 100 * mpt$n_pts), 0)); num("other_mod", 0, pct(100 * mt$wt[mt$modality == "Lainnya"] / sum(mt$wt)))
ps <- A$paed_sites; pp <- function(g) ps$pct[ps$grp == g]
num("paed_pct", 0, pct(A$paed_total$pct_paed)); num("paed_n", 0, cnt(A$paed_total$n_paed))
num("paed_leuk", 0, pct(pp("Leukaemia (C90-96)"))); num("paed_lymph", 0, pct(pp("Lymphoma (C81-88)"))); num("paed_other", 0, pct(pp("Other (other C codes)")))
num("paed_breast", 0, pct(pp("Breast (C50)"))); num("paed_breast_n", 0, cnt(ps$raw_pts[ps$grp == "Breast (C50)"]))
py <- A$paed_year; pw <- function(y) cnt(py$wt_new[py$yr == y])
num("paed15", 0, pw(2015)); num("paed17", 0, pw(2017)); num("paed21", 0, pw(2021)); num("paed24", 0, pw(2024))
num("z515_n", 0, cnt(A$palliative_z515$n)); num("z515_pct", 0, pct(100 * A$palliative_z515$n / A$n_ca_pts, 2))


## modality shares of the claims of each site (the four core modalities of the figure, as in the figure)
msd <- A$modality_site |> dplyr::mutate(wt = as.numeric(wt)) |> dplyr::filter(modality %in% c("Kemoterapi", "Radioterapi", "Bedah/Prosedur", "Diagnostik/Penunjang")) |>
  dplyr::group_by(grp) |> dplyr::mutate(share = 100 * wt / sum(wt)) |> dplyr::ungroup()
msv <- function(g, m) pct(msd$share[msd$grp == g & msd$modality == m])
num("ms_cerv_rt", 0, msv("Cervix (C53)", "Radioterapi")); num("ms_np_rt", 0, msv("Nasopharynx (C11)", "Radioterapi")); num("ms_leuk_ct", 0, msv("Leukaemia (C90-96)", "Kemoterapi"))
num("ms_breast_ct", 0, msv("Breast (C50)", "Kemoterapi")); num("ms_thy_sg", 0, msv("Thyroid (C73)", "Bedah/Prosedur"))

## ---- RQ5: hospital care and outcomes ------------------------------------------------------------------------------------------------------
lo <- A$los; lg_ <- function(g) f(lo$mean_los[lo$grp == g], 1)
num("los_all", 0, f(sum(lo$mean_los * lo$n_inp) / sum(lo$n_inp), 1))
num("los_lo", 0, lg_("Breast (C50)")); num("los_hi", 0, lg_("Stomach (C16)")); num("los_liver", 0, lg_("Liver (C22)")); num("los_lung", 0, lg_("Lung/Bronchus (C33-34)")); num("los_leuk", 0, lg_("Leukaemia (C90-96)"))
lc <- A$los_class; lcv <- function(k) f(lc$mean_los[lc$kelas_rs == k], 1)
num("los_a", 0, lcv("RS Kelas A")); num("los_c", 0, lcv("RS Kelas C")); num("los_d", 0, lcv("RS Kelas D"))
hc <- A$hosp_class_year |> dplyr::filter(yr == 2024); hcs <- function(k) 100 * sum(hc$raw[grepl(k, hc$kelas_rs)]) / sum(hc$raw)
num("hcA24", 0, pct(hcs("Kelas A"))); num("hcB24", 0, pct(hcs("Kelas B"))); num("hcC24", 0, pct(hcs("Kelas C"))); num("hcD24", 0, pct(hcs("Kelas D"))); num("hcS24", 0, pct(hcs("Khusus")))
num("hcAB24", 0, pct(hcs("Kelas A") + hcs("Kelas B")))
ow <- A$ownership; num("pub_pct", 0, pct(100 * ow$wt[ow$owner == "Publik"] / sum(ow$wt))); num("priv_pct", 0, pct(100 * ow$wt[ow$owner == "Swasta"] / sum(ow$wt)))
sv <- A$severity; num("sev_none", 0, pct(100 * sv$wt[sv$severitas == "Lainnya"] / sum(sv$wt)))
em <- A$emergency_year; num("ed24", 0, pct(yr_(em, 2024, "pct_igd"))); num("ed_max", 0, pct(max(em$pct_igd))); num("ed_max_yr", 0, as.character(em$yr[which.max(em$pct_igd)]))
rs <- A$readmit_site
num("readmit", 0, pct(A$readmit$pct_readmit30)); num("readmit_w", 0, pct(A$readmit$pct_readmit30_wt))
num("readmit_lo", 0, pct(min(rs$pct_readmit30))); num("readmit_hi", 0, pct(max(rs$pct_readmit30)))
num("first_inp", 0, pct(A$late_first_inp$pct_first_inp)); num("first_inp_w", 0, pct(A$late_first_inp$pct_first_inp_wt))
mo <- A$mort_overall; num("death_n", 0, cnt(mo$deaths_pstv18)); num("death_pct", 0, pct(mo$crude_pct)); num("death_hosp", 0, cnt(mo$inhosp_deaths))
ms <- A$mort_site; mm <- function(g) f(ms$mort_per1k[ms$grp == g], 1)
num("mort_lung", 0, mm("Lung/Bronchus (C33-34)")); num("mort_leuk", 0, mm("Leukaemia (C90-96)")); num("mort_liver", 0, mm("Liver (C22)")); num("mort_breast", 0, mm("Breast (C50)")); num("mort_other", 0, mm("Other (other C codes)"))
md <- A$mort_pstv18; num("deaths17", 0, cnt(md$wt_deaths[md$dyear == 2017])); num("deaths24", 0, cnt(md$wt_deaths[md$dyear == 2024]))
cmb <- A$comorbid; cmv <- function(k) pct(cmb$pct[cmb$komorbid == k])
num("cm_resp", 0, cmv("Respiratory disease (J)")); num("cm_anaemia", 0, cmv("Anaemia (D50-69)")); num("cm_ht", 0, cmv("Hypertension (I10-15)")); num("cm_dm", 0, cmv("Diabetes (E10-14)"))
num("cm_ihd", 0, cmv("Ischaemic heart disease (I20-25)")); num("cm_ckd", 0, cmv("Kidney disorder (N17-19)")); num("cm_stroke", 0, cmv("Stroke (I60-69)")); num("cm_liver", 0, cmv("Liver disease (K70-77)"))
cc_ <- A$comorbid_count; ccv <- function(k) cc_$pct[cc_$n_komorbid == k]
num("cm0", 0, pct(ccv("0"))); num("cm1", 0, pct(ccv("1"))); num("cm2", 0, pct(ccv("2"))); num("cm3", 0, pct(ccv("3+"))); num("cm_any", 0, pct(100 - ccv("0")))
pubv <- utils::read.csv("data/published_values.csv", stringsAsFactors = FALSE)
num("cm3_old", 0, pct(pubv$value[pubv$object == "comorbid_count_pct" & pubv$group == "3+"]))

## ---- RQ6: spending -------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cyv <- function(y, col) cy[[col]][cy$yr == y]
num("ct15", 0, bil(cyv(2015, "cost_bil_proj"), 0)); num("ct24", 0, bil(cyv(2024, "cost_bil_proj"), 0)); num("ct_fold", 0, fold(cyv(2024, "cost_bil_proj") / cyv(2015, "cost_bil_proj")))
num("ct_total", 0, bil(sum(cy$cost_bil_proj), 0)); num("ct15_s", 0, bil(cyv(2015, "cost_bil_insample"), 1)); num("ct24_s", 0, bil(cyv(2024, "cost_bil_insample"), 1))
mcm <- function(x) paste0("IDR ", f(x / 1e6, 2), " million")
num("mc15", 0, mcm(cyv(2015, "mean_cost"))); num("mc24", 0, mcm(cyv(2024, "mean_cost"))); num("med15", 0, mcm(cyv(2015, "median_cost"))); num("med24", 0, mcm(cyv(2024, "median_cost")))
num("nc15", 0, cnt(cyv(2015, "n_claims_raw"))); num("nc24", 0, cnt(cyv(2024, "n_claims_raw"))); num("nc_fold", 0, fold(cyv(2024, "n_claims_raw") / cyv(2015, "n_claims_raw")))
cs <- A$cost_site; ctot24 <- sum(cs$total_bil)
num("cs_breast", 0, pct(100 * cs$total_bil[cs$grp == "Breast (C50)"] / ctot24)); num("cs_breast_bn", 0, bil(cs$total_bil[cs$grp == "Breast (C50)"], 0)); num("cs_other_bn", 0, bil(cs$total_bil[grepl("^Other", cs$grp)], 0))
cset <- A$cost_setting; ci_ <- cset[cset$setting == "Inpatient", ]; co_ <- cset[cset$setting == "Outpatient", ]
num("inp_claim_pct", 0, pct(100 * ci_$n_claims / (ci_$n_claims + co_$n_claims))); num("inp_pct", 0, pct(100 * ci_$total_bil_idr / (ci_$total_bil_idr + co_$total_bil_idr))); num("out_pct", 0, pct(100 * co_$total_bil_idr / (ci_$total_bil_idr + co_$total_bil_idr)))
num("inp_mean", 0, mcm(ci_$mean_cost)); num("out_mean", 0, mcm(co_$mean_cost)); num("inp_out_ratio", 0, f(ci_$mean_cost / co_$mean_cost, 1))
cb <- A$cbg_top
num("cbg15_pct", 0, pct(100 * sum(cb$total_bil_idr) / ctot24)); num("cbg1_bn", 0, bil(cb$total_bil_idr[1], 0)); num("cbg1_pct", 0, pct(100 * cb$total_bil_idr[1] / ctot24)); num("cbg1_n", 0, cnt(cb$n_claims[1]))
num("cbg2_bn", 0, bil(cb$total_bil_idr[2], 0)); num("cbg2_n", 0, cnt(cb$n_claims[2]))
vv <- cb[grepl("with tracheostomy", cb$cbg), ]; num("cbg_vent", 0, paste0("IDR ", f(vv$mean_cost / 1e6, 0), " million")); num("cbg_vent_n", 0, cnt(vv$n_claims))
pa <- A$pareto; pap <- function(p) pct(pa$spend_share[pa$top_pct == p])
num("par1", 0, pap(1)); num("par5", 0, pap(5)); num("par10", 0, pap(10)); num("par20", 0, pap(20))
csf <- A$cancer_share_fkrtl; num("share24", 0, pct(csf$pct, 2)); num("cs24_bn", 0, cnt(csf$cancer_bil)); num("tot24_bn", 0, cnt(csf$total_fkrtl_bil))
num("share_cum", 0, pct(A$cost_cumulative$cancer_share_fkrtl$pct, 2))

## ---- RQ7: inequality ---------------------------------------------------------------------------------------------------------------------------
sg <- A$ses_gradient; sgv <- function(s) sg$rate_per100k[sg$segmen == s]
num("ses_pbpu", 0, cnt(sgv("PBPU (self-paying)"))); num("ses_apbn", 0, cnt(sgv("PBI APBN"))); num("ses_apbd", 0, cnt(sgv("PBI APBD"))); num("ses_bp", 0, cnt(sgv("Non-worker (BP)"))); num("ses_ppu", 0, cnt(sgv("PPU")))
num("ses_ratio", 0, f(sgv("PBPU (self-paying)") / sgv("PBI APBN"), 1))
eq <- A$equity_segment; eqv <- function(p, col) eq[[col]][eq$pbi == p]
num("vis_nonpbi", 0, f(eqv("Non-PBI", "mean_visits"), 1)); num("vis_pbi", 0, f(eqv("PBI (subsidised)", "mean_visits"), 1))
num("mcost_nonpbi", 0, mcm(eqv("Non-PBI", "median_cost"))); num("mcost_pbi", 0, mcm(eqv("PBI (subsidised)", "median_cost")))
num("mcost_ratio", 0, f(eqv("Non-PBI", "median_cost") / eqv("PBI (subsidised)", "median_cost"), 2))
num("inp_nonpbi", 0, pct(eqv("Non-PBI", "pct_inp"))); num("inp_pbi", 0, pct(eqv("PBI (subsidised)", "pct_inp")))
ei <- A$equity_island; eiv <- function(i, col) ei[[col]][ei$island == i]
num("vis_java", 0, f(eiv("Jawa", "mean_visits"), 1)); num("vis_mp", 0, f(eiv("Maluku-Papua", "mean_visits"), 1)); num("vis_sum", 0, f(eiv("Sumatera", "mean_visits"), 1))
num("mc_java", 0, mcm(eiv("Jawa", "median_cost"))); num("mc_mp", 0, mcm(eiv("Maluku-Papua", "median_cost")))
num("inp_java", 0, pct(eiv("Jawa", "pct_inp"))); num("inp_mp", 0, pct(eiv("Maluku-Papua", "pct_inp")))
num("ci_visits", 0, f(A$ci_visits$CI, 3)); num("ci_inp", 0, f(A$ci_inp$CI, 3))
sgi <- A$ses_gradient_inp; sgt <- sgi$table
num("chisq", 0, f(sgi$chisq, 1)); num("chidf", 0, as.character(sgi$df)); num("cramer", 0, f(sgi$cramers_v, 3))
num("inp_ppu", 0, pct(sgt$pct_pos[sgt$seg == "PPU"])); num("inp_bp", 0, pct(sgt$pct_pos[sgt$seg == "Non-worker (BP)"]))
asg <- A$age_std_seg; asv <- function(s) f(asg$std_ratio[asg$group == s], 2)
num("as_apbn", 0, asv("PBI APBN")); num("as_apbd", 0, asv("PBI APBD")); num("as_pbpu", 0, asv("PBPU (self-paying)")); num("as_ppu", 0, asv("PPU")); num("as_bp", 0, asv("Non-worker (BP)"))

## ---- RQ8: community gap ---------------------------------------------------------------------------------------------------------------------
rn <- A$riskesdas_national; rsu <- A$riskesdas_summary
num("rk_comm", 0, f(rsu$community_permil, 2)); num("rk_cum", 0, f(rsu$served_cumulative_permil, 2)); num("rk_ratio", 0, f(rsu$served_cumulative_permil / rsu$community_permil, 1))
num("rk_yes", 0, cnt(rn$raw_yes)); num("rk_denom", 0, cnt(rn$raw_denom)); num("rk_2024", 0, f(rsu$served_2024_per100k / 100, 2)); num("rk_ratio24", 0, f(rsu$served_2024_per100k / 100 / rsu$community_permil, 1))
rp <- A$riskesdas_prov |> dplyr::filter(!is.na(gap_ratio), prov_name != "Unknown") |> dplyr::arrange(gap_ratio)
num("gap_lo", 0, f(min(rp$gap_ratio), 1)); num("gap_hi", 0, f(max(rp$gap_ratio), 1)); num("gap_med", 0, f(stats::median(rp$gap_ratio), 1))
num("gap_lo_name", 0, rp$prov_name[1]); num("gap_lo2_name", 0, rp$prov_name[2]); num("gap_hi_name", 0, rp$prov_name[nrow(rp)])
