# Step 9. Figures of the paper, one function per figure. Each draws one chart with the chart theme of R/06_house.R and writes the numbers it
# shows to outputs/tables/<chunk of the earlier edition>_fig1.csv. The title, the unit and the source of each figure are written in its caption
# in the text. Reads the objects of R/05_load.R and the colours of R/06_house.R; every chart has black x and y axes (theme_arc).

f_members <- function() {   # earlier chunk sample-design-validation-regular-007
  .FIGLAB <<- "sample-design-validation-regular-007"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Regular-sample member coverage per year (weighted projection). Reads A$member_year. Writes its numbers to outputs/tables/ as CSV.
  my <- A$member_year
  p <- ggplot(my, aes(yr, wt/1e6)) +
    geom_col(fill=BLUE, width=.65) +
    geom_text(aes(label=round(wt/1e6,0)), vjust=-0.4, size=3, color=NAVY) +
    geom_hline(yintercept=0, color=GREY, linewidth=.3) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(title="Regular-sample member coverage per year (weighted projection)",
         subtitle="Continuous household sample, the population denominator base · Unit: Unique members (weighted, millions)",
         x="Year", y="Members (millions, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_sites_total <- function() {   # earlier chunk total-cumulative-010
  .FIGLAB <<- "total-cumulative-010"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer patients served by site (cumulative 2015-2024). Reads A$site_total. Writes its numbers to outputs/tables/ as CSV.
  st <- A$site_total |> arrange(wt_pts)
  st$grp <- factor(st$grp, levels=st$grp)
  p <- ggplot(st, aes(grp, wt_pts/1000, fill=as.character(grp))) +
    geom_col(width=.72) +
    geom_text(aes(label=paste0(fmt(wt_pts/1000),"k (",pct,"%)")), hjust=-0.08, size=3, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(st$wt_pts/1000)*1.18)) +
    labs(title="Cancer patients served by site (cumulative 2015-2024)",
         subtitle="Site assigned from the most severe/priority diagnosis per patient · Unit: Unique patients (weighted, thousands)",
         x=NULL, y="Patients (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_sites_year <- function() {   # earlier chunk per-year-012
  .FIGLAB <<- "per-year-012"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Trend in served patients by cancer site, 2015-2024. Reads A$site_year. Writes its numbers to outputs/tables/ as CSV.
  sy <- A$site_year |> filter(grp!="Other (other C codes)")
  p <- ggplot(sy, aes(yr, wt_pts/1000, color=grp)) +
    geom_line(linewidth=.9) + geom_point(size=1.6) +
    scale_color_manual(values=SITE_COLS, name=NULL) + yrx() +
    scale_y_continuous(limits=c(0,NA)) +
    labs(title="Trend in served patients by cancer site, 2015-2024",
         subtitle="Regular sample (unbiased trend) · COVID-19 depressed services 2020-21 · Unit: Unique patients (weighted, thousands)",
         x="Year", y="Patients (thousands, weighted)", caption=CAP) + th() +
    guides(color=guide_legend(nrow=3))
  print(arc_wrap_labels(p))
}

f_icd3 <- function() {   # earlier chunk top-icd-10-detail-014
  .FIGLAB <<- "top-icd-10-detail-014"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer-site detail by ICD-10 code (3-character), top 18. Reads A$top_icd3. Writes its numbers to outputs/tables/ as CSV.
  ti <- A$top_icd3 |> head(18) |> arrange(wt_pts)
  ti$lab <- factor(paste0(ti$icd3," ",ti$site_name), levels=paste0(ti$icd3," ",ti$site_name))
  p <- ggplot(ti, aes(lab, wt_pts/1000)) +
    geom_col(fill=NAVY, width=.72) +
    geom_text(aes(label=fmt(wt_pts/1000)), hjust=-0.12, size=2.8, color=NAVY) +
    coord_flip() + scale_y_continuous(limits=c(0,max(ti$wt_pts/1000)*1.15)) +
    labs(title="Cancer-site detail by ICD-10 code (3-character), top 18",
         subtitle="Breaks out the 'Other' group, e.g. C49 soft tissue, C44/C43 skin, C76 ill-defined site · Unit: Unique patients (weighted, thousands)",
         x=NULL, y="Patients (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_prev <- function() {   # earlier chunk served-prevalence-016
  .FIGLAB <<- "served-prevalence-016"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Served cancer prevalence per 100,000 JKN members, 2015-2024. Reads A$prev_year_total. Writes its numbers to outputs/tables/ as CSV.
  pv <- A$prev_year_total
  p <- ggplot(pv, aes(yr, rate_per100k)) +
    geom_col(fill=TEAL, width=.65) +
    geom_text(aes(label=rate_per100k), vjust=-0.4, size=3, color=NAVY) +
    annotate("rect", xmin=2019.5, xmax=2021.5, ymin=0, ymax=Inf, alpha=.08, fill=RED) +
    annotate("text", x=2020.5, y=max(pv$rate_per100k)*.95, label="COVID-19 dip", size=3, color=RED) +
    yrx() + scale_y_continuous(limits=c(0,max(pv$rate_per100k)*1.12)) +
    labs(title="Served cancer prevalence per 100,000 JKN members, 2015-2024",
         subtitle="Patients served in year Y ÷ national JKN members (DJSN) · Unit: Unique patients (weighted) / 100k",
         x="Year", y="per 100,000 members", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_incidence <- function() {   # earlier chunk served-incidence-new-cases-018
  .FIGLAB <<- "served-incidence-new-cases-018"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Served cancer incidence per 100,000 members (new cases by first claim year). Reads A$incidence. Writes its numbers to outputs/tables/ as CSV.
  ic <- A$incidence
  p <- ggplot(ic, aes(yr, inc_per100k)) +
    geom_col(fill=AMBER, width=.65) +
    geom_text(aes(label=inc_per100k), vjust=-0.4, size=3, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,max(ic$inc_per100k)*1.12)) +
    labs(title="Served cancer incidence per 100,000 members (new cases by first claim year)",
         subtitle="Incidence proxy; first year the case appears in JKN, not the true diagnosis date · Unit: New patients (weighted)/100k",
         x="Year", y="new cases per 100,000", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_site2024 <- function() {   # earlier chunk a-3-latest-year-snapshot-2024-020
  .FIGLAB <<- "a-3-latest-year-snapshot-2024-020"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Served cancer sites, latest year 2024. Reads A$site_2024. Writes its numbers to outputs/tables/ as CSV.
  s24 <- A$site_2024 |> filter(grp!="Other (other C codes)") |> arrange(wt_pts)
  s24$grp <- factor(s24$grp, levels=s24$grp)
  p <- ggplot(s24, aes(grp, wt_pts/1000, fill=as.character(grp))) +
    geom_col(width=.7) +
    geom_text(aes(label=paste0(fmt(wt_pts/1000),"k (",pct,"%)")), hjust=-0.06, size=2.8, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(s24$wt_pts/1000)*1.2)) +
    labs(title="Served cancer sites, latest year 2024",
         subtitle="Site composition of patients served in 2024 · Unit: Unique patients (weighted, thousands)",
         x=NULL, y="Patients 2024 (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_agesex <- function() {   # earlier chunk a-4-age-sex-structure-022
  .FIGLAB <<- "a-4-age-sex-structure-022"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Age-sex pyramid of served cancer patients. Reads A$age_sex. Writes its numbers to outputs/tables/ as CSV.
  as <- A$age_sex |> mutate(val=ifelse(sex_lab=="Laki-laki", -wt_pts, wt_pts),
    sex_lab=dplyr::recode(sex_lab, "Laki-laki"="Male", "Perempuan"="Female"))
  p <- ggplot(as, aes(age_kat, val/1000, fill=sex_lab)) +
    geom_col(width=.7) +
    geom_hline(yintercept=0, color=GREY, linewidth=.4) +
    coord_flip() +
    scale_fill_manual(values=c("Male"=BLUE,"Female"=RED), name=NULL) +
    scale_y_continuous(labels=function(x) fmt(abs(x))) +
    labs(title="Age-sex pyramid of served cancer patients",
         subtitle="Dominance of age ≥60 and women (breast/cervical cancer) · Unit: Unique patients (weighted, thousands)",
         x="Age group", y="Patients (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_island <- function() {   # earlier chunk per-island-024
  .FIGLAB <<- "per-island-024"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer patients served by island. Reads A$geo_island. Writes its numbers to outputs/tables/ as CSV.
  gi <- A$geo_island |> arrange(wt_pts)
  gi$island <- factor(gi$island, levels=gi$island)
  p <- ggplot(gi, aes(island, wt_pts/1000, fill=island)) +
    geom_col(width=.7) +
    geom_text(aes(label=paste0(fmt(wt_pts/1000),"k (",pct,"%)")), hjust=-0.06, size=2.9, color=NAVY) +
    coord_flip() + scale_fill_manual(values=ISLAND_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(gi$wt_pts/1000)*1.2)) +
    labs(title="Cancer patients served by island",
         subtitle="Concentrated in Java · Unit: Unique patients (weighted, thousands)",
         x=NULL, y="Patients (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_prov <- function() {   # earlier chunk top-provinces-026
  .FIGLAB <<- "top-provinces-026"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: 15 provinces with the most cancer patients served. Reads A$geo_prov. Writes its numbers to outputs/tables/ as CSV.
  gp <- A$geo_prov |> filter(prov_name!="Unknown") |> arrange(desc(wt_pts)) |> head(15) |> arrange(wt_pts)
  gp$prov_name <- factor(gp$prov_name, levels=gp$prov_name)
  p <- ggplot(gp, aes(prov_name, wt_pts/1000, fill=island)) +
    geom_col(width=.72) +
    geom_text(aes(label=fmt(wt_pts/1000)), hjust=-0.12, size=2.8, color=NAVY) +
    coord_flip() + scale_fill_manual(values=ISLAND_COLS, name=NULL) +
    scale_y_continuous(limits=c(0,max(gp$wt_pts/1000)*1.15)) +
    labs(title="15 provinces with the most cancer patients served",
         subtitle="Unit: Unique patients (weighted, thousands)", x=NULL, y="Patients (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_fktp_year <- function() {   # earlier chunk b-1-cancer-related-fktp-contacts-per-yea-029
  .FIGLAB <<- "b-1-cancer-related-fktp-contacts-per-yea-029"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer-related FKTP contacts per year (weighted). Reads A$fktp_year. Writes its numbers to outputs/tables/ as CSV.
  fy <- A$fktp_year |> mutate(wt=as.numeric(wt))
  p <- ggplot(fy, aes(yr, wt/1000)) +
    geom_col(fill=TEAL, width=.65) +
    geom_text(aes(label=fmt(wt/1000)), vjust=-0.4, size=3, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,max(fy$wt/1000)*1.13)) +
    labs(title="Cancer-related FKTP contacts per year (weighted)",
         subtitle="FKTP record contacts/referrals/supportive care, not definitive therapy · Unit: Visits/contacts (weighted, thousands)",
         x="Year", y="FKTP contacts (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_fktp_dx <- function() {   # earlier chunk b-2-cancer-sites-appearing-at-fktp-031
  .FIGLAB <<- "b-2-cancer-sites-appearing-at-fktp-031"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer sites at FKTP contacts (cumulative). Reads A$fktp_dx. Writes its numbers to outputs/tables/ as CSV.
  fx <- A$fktp_dx |> mutate(wt=as.numeric(wt)) |> filter(grp!="Other (other C codes)") |> arrange(wt)
  fx$grp <- factor(fx$grp, levels=fx$grp)
  p <- ggplot(fx, aes(grp, wt/1000, fill=as.character(grp))) +
    geom_col(width=.72) +
    geom_text(aes(label=fmt(wt/1000)), hjust=-0.1, size=2.9, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(fx$wt/1000)*1.18)) +
    labs(title="Cancer sites at FKTP contacts (cumulative)",
         subtitle="FKP15 diagnoses in primary care · Unit: Contacts (weighted, thousands)",
         x=NULL, y="FKTP contacts (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_coverage <- function() {   # earlier chunk b-3-fktp-fkrtl-coverage-pattern-033
  .FIGLAB <<- "b-3-fktp-fkrtl-coverage-pattern-033"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer patient coverage pattern: FKTP, FKRTL, or both. Reads A$coverage. Writes its numbers to outputs/tables/ as CSV.
  cv <- A$coverage |> mutate(wt=as.numeric(wt), grpc=dplyr::recode(grpc,"FKTP saja"="FKTP only","FKTP + FKRTL"="FKTP + FKRTL","FKRTL saja"="FKRTL only")) |> arrange(wt)
  cv$grpc <- factor(cv$grpc, levels=cv$grpc)
  p <- ggplot(cv, aes(grpc, wt/1000, fill=grpc)) +
    geom_col(width=.62) +
    geom_text(aes(label=paste0(fmt(wt/1000),"k (",pct,"%)")), hjust=-0.05, size=3, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("FKTP only"=TEAL,"FKTP + FKRTL"=BLUE,"FKRTL only"=NAVY), guide="none") +
    scale_y_continuous(limits=c(0,max(cv$wt/1000)*1.22)) +
    labs(title="Cancer patient coverage pattern: FKTP, FKRTL, or both",
         subtitle="Most patients are seen in FKRTL (referral/hospital); FKTP-only is relatively small · Unit: Unique patients (weighted, thousands)",
         x=NULL, y="Patients (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_util <- function() {   # earlier chunk visit-volume-035
  .FIGLAB <<- "visit-volume-035"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer service utilisation volume per year by level of care. Reads A$util_year. Writes its numbers to outputs/tables/ as CSV.
  uy <- A$util_year |> mutate(wt_visits=as.numeric(wt_visits),
    level=dplyr::recode(level,"FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient"))
  uy$level <- factor(uy$level, levels=c("FKTP (Primary)","FKRTL Outpatient","FKRTL Inpatient"))
  p <- ggplot(uy, aes(yr, wt_visits/1000, fill=level)) +
    geom_col(width=.7) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    scale_fill_manual(values=LVL_COLS, name=NULL) +
    labs(title="Cancer service utilisation volume per year by level of care",
         subtitle="Outpatient dominates (chemotherapy/radiotherapy/repeat follow-up) · Unit: Visits (weighted, thousands)",
         x="Year", y="Visits (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_los <- function() {   # earlier chunk c-2-length-of-stay-los-per-cancer-site-037
  .FIGLAB <<- "c-2-length-of-stay-los-per-cancer-site-037"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Mean length of stay (LOS) per cancer site. Reads A$los. Writes its numbers to outputs/tables/ as CSV.
  ls <- A$los |> filter(grp!="Other (other C codes)") |> arrange(mean_los)
  ls$grp <- factor(ls$grp, levels=ls$grp)
  p <- ggplot(ls, aes(grp, mean_los, fill=as.character(grp))) +
    geom_col(width=.72) +
    geom_text(aes(label=sprintf("%.1f d (med %g)", mean_los, median_los)), hjust=-0.05, size=2.8, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(ls$mean_los)*1.3)) +
    labs(title="Mean length of stay (LOS) per cancer site",
         subtitle="Inpatient episodes; LOS is longer for stomach/liver/lung cancer · Unit: Inpatient episodes (days)",
         x=NULL, y="Mean LOS (days)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_hosp_class <- function() {   # earlier chunk hospital-class-trend-039
  .FIGLAB <<- "hospital-class-trend-039"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: FKRTL cancer claims by hospital class, per year. Reads A$hosp_class_year. Writes its numbers to outputs/tables/ as CSV.
  hc <- A$hosp_class_year |> mutate(wt=as.numeric(wt),
    kelas_rs=dplyr::recode(kelas_rs,"RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C","RS Kelas D"="Hospital Class D","RS Khusus/Lain"="Specialty/Other"))
  hc$kelas_rs <- factor(hc$kelas_rs, levels=c("Hospital Class A","Hospital Class B","Hospital Class C","Hospital Class D","Specialty/Other"))
  p <- ggplot(hc, aes(yr, wt/1000, fill=kelas_rs)) +
    geom_col(width=.7) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    scale_fill_manual(values=c("Hospital Class A"=NAVY,"Hospital Class B"=BLUE,"Hospital Class C"=TEAL,"Hospital Class D"=AMBER,"Specialty/Other"=PURPLE), name=NULL) +
    labs(title="FKRTL cancer claims by hospital class, per year",
         subtitle="Cancer care concentrates in Class A & B hospitals (oncology capacity) · Unit: Claims (weighted, thousands)",
         x="Year", y="Claims (thousands, weighted)", caption=CAP) + th() +
    guides(fill=guide_legend(nrow=2))
  print(arc_wrap_labels(p))
}

f_ownership <- function() {   # earlier chunk ownership-public-vs-private-040
  .FIGLAB <<- "ownership-public-vs-private-040"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: FKRTL cancer claims by hospital ownership. Reads A$ownership. Writes its numbers to outputs/tables/ as CSV.
  ow <- A$ownership |> mutate(wt=as.numeric(wt), owner=dplyr::recode(owner,"Publik"="Public","Swasta"="Private","Lainnya"="Other")) |> mutate(pct=round(100*wt/sum(wt),1)) |> arrange(wt)
  ow$owner <- factor(ow$owner, levels=ow$owner)
  p <- ggplot(ow, aes(owner, wt/1e6, fill=owner)) +
    geom_col(width=.55) +
    geom_text(aes(label=paste0(fmt(wt/1e6)," M (",pct,"%)")), hjust=-0.05, size=3, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("Public"=NAVY,"Private"=TEAL,"Other"=GREY), guide="none") +
    scale_y_continuous(limits=c(0,max(ow$wt/1e6)*1.25)) +
    labs(title="FKRTL cancer claims by hospital ownership",
         subtitle="Public hospitals dominate · Unit: Claims (weighted, millions)",
         x=NULL, y="Claims (millions, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_severity <- function() {   # earlier chunk casemix-severity-042
  .FIGLAB <<- "casemix-severity-042"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: INA-CBG casemix severity distribution (cancer claims). Reads A$severity. Writes its numbers to outputs/tables/ as CSV.
  sv <- A$severity |> mutate(wt=as.numeric(wt), severitas=dplyr::recode(severitas,"Ringan (I)"="Mild (I)","Sedang (II)"="Moderate (II)","Berat (III)"="Severe (III)","Lainnya"="Other")) |> mutate(pct=round(100*wt/sum(wt),2)) |> arrange(wt)
  sv$severitas <- factor(sv$severitas, levels=sv$severitas)
  p <- ggplot(sv, aes(severitas, wt/1e6, fill=severitas)) +
    geom_col(width=.6) +
    geom_text(aes(label=paste0(fmt(wt/1e6)," M (",pct,"%)")), hjust=-0.05, size=2.9, color=NAVY) +
    coord_flip() +
    scale_fill_manual(values=c("Mild (I)"=TEAL,"Moderate (II)"=AMBER,"Severe (III)"=RED,"Other"=GREY), guide="none") +
    scale_y_continuous(limits=c(0,max(sv$wt/1e6)*1.25)) +
    labs(title="INA-CBG casemix severity distribution (cancer claims)",
         subtitle="Casemix complexity, NOT cancer stage · Unit: Claims (weighted, millions)",
         x=NULL, y="Claims (millions, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_emergency <- function() {   # earlier chunk admission-via-ed-per-year-043
  .FIGLAB <<- "admission-via-ed-per-year-043"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Proportion of FKRTL cancer claims admitted via the ED, per year. Reads A$emergency_year. Writes its numbers to outputs/tables/ as CSV.
  em <- A$emergency_year
  p <- ggplot(em, aes(yr, pct_igd)) +
    geom_col(fill=ORANGE, width=.65) +
    geom_text(aes(label=paste0(pct_igd,"%")), vjust=-0.4, size=3, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,max(em$pct_igd)*1.2)) +
    labs(title="Proportion of FKRTL cancer claims admitted via the ED, per year",
         subtitle="Proxy for emergency/acute presentation; low proportion (mostly scheduled) · Unit: % of FKRTL claims",
         x="Year", y="% of claims via ED", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_referral <- function() {   # earlier chunk d-1-referral-via-fktp-per-year-gatekeepi-045
  .FIGLAB <<- "d-1-referral-via-fktp-per-year-gatekeepi-045"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Proportion of FKRTL cancer claims with a referral recorded via FKTP. Reads A$referral_rate_year. Writes its numbers to outputs/tables/ as CSV.
  rr <- A$referral_rate_year
  p <- ggplot(rr, aes(yr, pct_via_fktp)) +
    geom_col(fill=BLUE, width=.65) +
    geom_text(aes(label=paste0(pct_via_fktp,"%")), vjust=-0.4, size=3, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,max(rr$pct_via_fktp)*1.2)) +
    labs(title="Proportion of FKRTL cancer claims with a referral recorded via FKTP",
         subtitle="Referral recording improved from 2018 (tiered referral system); early years under-recorded · Unit: % of FKRTL claims",
         x="Year", y="% via FKTP referral", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_referrer <- function() {   # earlier chunk d-2-referring-facility-type-047
  .FIGLAB <<- "d-2-referring-facility-type-047"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Referring facility type for FKRTL cancer claims. Reads A$referrer_type. Writes its numbers to outputs/tables/ as CSV.
  rt <- A$referrer_type |> filter(pct>=0.1) |> arrange(pct)
  rt$perujuk <- factor(rt$perujuk, levels=unique(rt$perujuk))
  p <- ggplot(rt, aes(perujuk, pct, fill=perujuk)) +
    geom_col(width=.62) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3, color=NAVY) +
    coord_flip() + scale_fill_manual(values=COLS6[1:length(unique(rt$perujuk))], guide="none") +
    scale_y_continuous(limits=c(0,max(rt$pct)*1.15)) +
    labs(title="Referring facility type for FKRTL cancer claims",
         subtitle="Most referrals are hospital-to-hospital (onward referral to oncology centres) · Unit: % of claims with a recorded referrer",
         x=NULL, y="% of claims", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_ref_geo <- function() {   # earlier chunk d-3-referral-geography-cross-area-049
  .FIGLAB <<- "d-3-referral-geography-cross-area-049"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer referral geography: within vs cross area. Reads A$referral_geo. Writes outputs/tables/D_ReferralGeo.csv.
  rg <- A$referral_geo
  rgd <- data.frame(
    Type=c("Within same district/city","Cross-district/city (within province)","Cross-province"),
    n=c(rg$same_kab, rg$cross_kab, rg$cross_prov)) |>
    mutate(pct=round(100*n/rg$tot,1)) |> arrange(n)
  rgd$Type <- factor(rgd$Type, levels=rgd$Type)
  xlput("D_ReferralGeo", rgd)
  p <- ggplot(rgd, aes(Type, pct, fill=Type)) +
    geom_col(width=.6) +
    geom_text(aes(label=paste0(pct,"% (",fmt(n),")")), hjust=-0.05, size=3, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("Within same district/city"=TEAL,"Cross-district/city (within province)"=AMBER,"Cross-province"=RED), guide="none") +
    scale_y_continuous(limits=c(0,max(rgd$pct)*1.2)) +
    labs(title="Cancer referral geography: within vs cross area",
         subtitle="Cross-province referrals signal centralisation of oncology centres · Unit: Referral episodes",
         x=NULL, y="% of referral episodes", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_ref_gate <- function() {   # earlier chunk referral-gate-trend-proxy-050
  .FIGLAB <<- "referral-gate-trend-proxy-050"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: FKP02 referral-gate proxy for cancer: outpatient vs inpatient by year. Reads A$ref_gate_lvl. Writes outputs/tables/D_RefGateLevel.csv.
  rgl <- A$ref_gate_lvl |> filter(!is.na(pct_gate)) |>
    mutate(setting=recode(lvl, out="Outpatient (RJTL)", inp="Inpatient (RITL)"))
  xlput("D_RefGateLevel", rgl)
  p <- ggplot(rgl, aes(yr, pct_gate, color=setting, group=setting)) +
    geom_line(linewidth=1) + geom_point(size=2) +
    geom_text(aes(label=paste0(round(pct_gate),"%")), vjust=-0.7, size=2.6, color=NAVY) +
    scale_color_manual(values=c("Outpatient (RJTL)"=BLUE,"Inpatient (RITL)"=RED), name=NULL) +
    yrx() + scale_y_continuous(limits=c(0,max(rgl$pct_gate)*1.25)) +
    labs(title="FKP02 referral-gate proxy for cancer: outpatient vs inpatient by year",
         subtitle="% of episodes with a recorded FKP02 referral link (gatekeeping proxy). Outpatient enters via tiered referral; inpatient mostly direct/emergency admission · Unit: % FKRTL episodes",
         x="Year", y="% episodes with referral link (proxy)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_mf_geo <- function() {   # earlier chunk e-1-care-within-own-area-national-052
  .FIGLAB <<- "e-1-care-within-own-area-national-052"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: FKRTL cancer care in the area of residence (national). Reads A$mf_geo. Writes outputs/tables/E_MFgeo.csv.
  mg <- A$mf_geo
  mgd <- data.frame(Level=c("Within own province","Within own district/city"),
    pct=c(mg$same_prov, mg$same_kab)) |> arrange(pct)
  mgd$Level <- factor(mgd$Level, levels=mgd$Level)
  xlput("E_MFgeo", mgd)
  p <- ggplot(mgd, aes(Level, pct, fill=Level)) +
    geom_col(width=.5) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3.4, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("Within own province"=TEAL,"Within own district/city"=BLUE), guide="none") +
    scale_y_continuous(limits=c(0,105)) +
    labs(title="FKRTL cancer care in the area of residence (national)",
         subtitle="Province vs district/city gap = within-province travel burden · Unit: % of FKRTL visits",
         x=NULL, y="% of visits within own area", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_mf_prov <- function() {   # earlier chunk e-2-cross-province-variation-care-within-053
  .FIGLAB <<- "e-2-cross-province-variation-care-within-053"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer care within own district/city by province of residence. Reads A$mf_geo_prov. Writes its numbers to outputs/tables/ as CSV.
  mp <- A$mf_geo_prov |> filter(!is.na(prov_name), prov_name!="Unknown") |> arrange(pct_same_kab)
  mp$prov_name <- factor(mp$prov_name, levels=mp$prov_name)
  p <- ggplot(mp, aes(prov_name, pct_same_kab, fill=island)) +
    geom_col(width=.78) +
    geom_text(aes(label=paste0(round(pct_same_kab),"%")), hjust=-0.12, size=2.5, color=NAVY) +
    coord_flip() + scale_fill_manual(values=ISLAND_COLS, name=NULL) +
    scale_y_continuous(limits=c(0,max(mp$pct_same_kab)*1.12)) +
    labs(title="Cancer care within own district/city by province of residence",
         subtitle="Provinces with a low % = patients must leave their district/city (limited geographic access) · Unit: % of FKRTL visits",
         x=NULL, y="% of visits within own district/city", caption=CAP) + th() +
    guides(fill=guide_legend(nrow=2))
  print(arc_wrap_labels(p))
}

f_deserts <- function() {   # earlier chunk e-3-oncology-service-deserts-055
  .FIGLAB <<- "e-3-oncology-service-deserts-055"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer service deserts: 12 provinces with the lowest served rate. Reads A$service_deserts. Writes outputs/tables/E_ServiceDeserts.csv.
  ds <- A$service_deserts |> filter(!is.na(prov_name), prov_name!="Unknown", !is.na(per_1000), per_1000>0) |>
    arrange(per_1000) |> head(12)
  ds$prov_name <- factor(ds$prov_name, levels=rev(ds$prov_name))
  xlput("E_ServiceDeserts", A$service_deserts |> filter(!is.na(prov_name), prov_name!="Unknown"))
  p <- ggplot(ds, aes(prov_name, per_1000, fill=island)) +
    geom_col(width=.74) +
    geom_text(aes(label=sprintf("%.1f (%.1fx)", per_1000, ratio_vs_best)), hjust=-0.05, size=2.6, color=NAVY) +
    coord_flip() + scale_fill_manual(values=ISLAND_COLS, name=NULL) +
    scale_y_continuous(limits=c(0,max(ds$per_1000)*1.28)) +
    labs(title="Cancer service deserts: 12 provinces with the lowest served rate",
         subtitle="Cancer patients served per 1,000 provincial JKN members (general-member denominator). Bracket = ratio vs the best province · Unit: patients / provincial JKN members",
         x=NULL, y="Cancer patients served per 1,000 provincial JKN members", caption=CAP) + th() +
    guides(fill=guide_legend(nrow=2))
  print(arc_wrap_labels(p))
}

f_modality_vol <- function() {   # earlier chunk claim-volume-per-modality-057
  .FIGLAB <<- "claim-volume-per-modality-057"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Claim volume by cancer treatment modality (cumulative). Reads A$modality_total. Writes its numbers to outputs/tables/ as CSV.
  md <- A$modality_total |> mutate(wt=as.numeric(wt)) |> filter(modality!="Lainnya") |> mutate(modality=dplyr::recode(modality,"Kemoterapi"="Chemotherapy","Radioterapi"="Radiotherapy","Bedah/Prosedur"="Surgery/Procedure","Diagnostik/Penunjang"="Diagnostic/Support","Perawatan/Ranap"="Care/Inpatient","Konsultasi"="Consultation","Lainnya"="Other")) |> arrange(wt)
  md$modality <- factor(md$modality, levels=md$modality)
  p <- ggplot(md, aes(modality, wt/1000, fill=modality)) +
    geom_col(width=.66) +
    geom_text(aes(label=fmt(wt/1000)), hjust=-0.1, size=2.9, color=NAVY) +
    coord_flip() + scale_fill_manual(values=MOD_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(md$wt/1000)*1.18)) +
    labs(title="Claim volume by cancer treatment modality (cumulative)",
         subtitle="Classified from the INA-CBG description (FKL19A) · Unit: Claims (weighted, thousands)",
         x=NULL, y="Claims (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_modality_pt <- function() {   # earlier chunk patients-ever-receiving-coverage-058
  .FIGLAB <<- "patients-ever-receiving-coverage-058"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Proportion of FKRTL patients ever receiving each modality. Reads A$modality_pt. Writes outputs/tables/F_ModalityPt.csv.
  mpt <- A$modality_pt
  mptd <- data.frame(Modality=c("Surgery/Procedure","Chemotherapy","Radiotherapy"),
    pct=c(mpt$pct_surgery, mpt$pct_chemo, mpt$pct_radio)) |> arrange(pct)
  mptd$Modality <- factor(mptd$Modality, levels=mptd$Modality)
  xlput("F_ModalityPt", mptd)
  p <- ggplot(mptd, aes(Modality, pct, fill=Modality)) +
    geom_col(width=.55) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=3.4, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("Chemotherapy"=PURPLE,"Radiotherapy"=AMBER,"Surgery/Procedure"=NAVY), guide="none") +
    scale_y_continuous(limits=c(0,max(mptd$pct)*1.25)) +
    labs(title="Proportion of FKRTL patients ever receiving each modality",
         subtitle=sprintf("Of %s FKRTL patients (patients may receive >1 modality) · Unit: %% of unique patients", fmt(mpt$n_pts)),
         x=NULL, y="% of FKRTL patients", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_modality_site <- function() {   # earlier chunk f-2-modality-mix-per-cancer-site-060
  .FIGLAB <<- "f-2-modality-mix-per-cancer-site-060"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Treatment modality composition by cancer site. Reads A$modality_site. Writes its numbers to outputs/tables/ as CSV.
  ms <- A$modality_site |> mutate(wt=as.numeric(wt)) |>
    filter(modality %in% c("Kemoterapi","Radioterapi","Bedah/Prosedur","Diagnostik/Penunjang"),
           grp!="Other (other C codes)") |>
    group_by(grp) |> mutate(share=100*wt/sum(wt)) |> ungroup()
  ord <- ms |> filter(modality=="Kemoterapi") |> arrange(share) |> pull(grp)
  ms$grp <- factor(ms$grp, levels=unique(c(ord, setdiff(unique(ms$grp), ord))))
  ms$modality <- factor(dplyr::recode(ms$modality,"Kemoterapi"="Chemotherapy","Radioterapi"="Radiotherapy","Bedah/Prosedur"="Surgery/Procedure","Diagnostik/Penunjang"="Diagnostic/Support"), levels=c("Chemotherapy","Radiotherapy","Surgery/Procedure","Diagnostic/Support"))
  p <- ggplot(ms, aes(grp, share, fill=modality)) +
    geom_col(width=.75) + coord_flip() +
    scale_fill_manual(values=MOD_COLS, name=NULL) +
    scale_y_continuous(limits=c(0,100), expand=expansion(mult=c(0,0.02))) +
    labs(title="Treatment modality composition by cancer site",
         subtitle="Core-modality claim share per site (radiotherapy high in nasopharynx/cervix) · Unit: % of claims per site",
         x=NULL, y="% of claims (core modalities)", caption=CAP) + th() +
    guides(fill=guide_legend(nrow=2))
  print(arc_wrap_labels(p))
}

f_paed_site <- function() {   # earlier chunk childhood-cancer-site-062
  .FIGLAB <<- "childhood-cancer-site-062"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer site in paediatric patients (<18 years). Reads A$paed_sites. Writes its numbers to outputs/tables/ as CSV.
  ps <- A$paed_sites |> filter(grp!="Other (other C codes)") |> arrange(wt_pts)
  ps$grp <- factor(ps$grp, levels=ps$grp)
  p <- ggplot(ps, aes(grp, wt_pts/1000, fill=as.character(grp))) +
    geom_col(width=.72) +
    geom_text(aes(label=paste0(fmt(wt_pts/1000),"k (",pct,"%)")), hjust=-0.06, size=2.8, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(ps$wt_pts/1000)*1.22)) +
    labs(title="Cancer site in paediatric patients (<18 years)",
         subtitle="Dominated by leukaemia & lymphoma (haematological malignancies) · Unit: Unique paediatric patients (weighted, thousands)",
         x=NULL, y="Paediatric patients (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_paed_year <- function() {   # earlier chunk new-paediatric-cases-per-year-063
  .FIGLAB <<- "new-paediatric-cases-per-year-063"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: New paediatric cancer cases served per year (incidence proxy). Reads A$paed_year. Writes its numbers to outputs/tables/ as CSV.
  py <- A$paed_year
  p <- ggplot(py, aes(yr, wt_new/1000)) +
    geom_col(fill=PURPLE, width=.65) +
    geom_text(aes(label=fmt(wt_new/1000)), vjust=-0.4, size=2.9, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,max(py$wt_new/1000)*1.15)) +
    labs(title="New paediatric cancer cases served per year (incidence proxy)",
         subtitle="First year the child appears in JKN · Unit: New paediatric patients (weighted, thousands)",
         x="Year", y="New paediatric cases (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_deaths_year <- function() {   # earlier chunk deaths-per-year-pstv18-066
  .FIGLAB <<- "deaths-per-year-pstv18-066"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer member deaths per year (PSTV18 year of death). Reads A$mort_pstv18. Writes its numbers to outputs/tables/ as CSV.
  mt <- A$mort_pstv18
  p <- ggplot(mt, aes(dyear, wt_deaths/1000)) +
    geom_col(fill=NAVY, width=.65) +
    geom_text(aes(label=fmt(wt_deaths/1000)), vjust=-0.4, size=2.9, color=NAVY) +
    scale_x_continuous(breaks=2017:2024, labels=function(x) paste0("'",substr(x,3,4))) +
    scale_y_continuous(limits=c(0,max(mt$wt_deaths/1000)*1.15)) +
    labs(title="Cancer member deaths per year (PSTV18 year of death)",
         subtitle="Recorded year of death; the rise partly tracks growth of the served cohort · Unit: Deaths (weighted, thousands)",
         x="Year", y="Deaths (thousands, weighted)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_mort_site <- function() {   # earlier chunk mortality-per-site-per-1-000-patients-067
  .FIGLAB <<- "mortality-per-site-per-1-000-patients-067"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Recorded mortality per 1,000 patients by cancer site. Reads A$mort_site. Writes its numbers to outputs/tables/ as CSV.
  mst <- A$mort_site |> filter(grp!="Other (other C codes)") |> arrange(mort_per1k)
  mst$grp <- factor(mst$grp, levels=mst$grp)
  p <- ggplot(mst, aes(grp, mort_per1k, fill=as.character(grp))) +
    geom_col(width=.72) +
    geom_text(aes(label=round(mort_per1k)), hjust=-0.12, size=2.8, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(mst$mort_per1k)*1.15)) +
    labs(title="Recorded mortality per 1,000 patients by cancer site",
         subtitle="Outcome-severity proxy; highest for lung/leukaemia/liver cancer · Unit: Deaths per 1,000 patients (weighted)",
         x=NULL, y="Deaths per 1,000 patients", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_readmit <- function() {   # earlier chunk f-6-30-day-readmission-scheduled-cycle-v-069
  .FIGLAB <<- "f-6-30-day-readmission-scheduled-cycle-v-069"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: 30-day readmission by cancer site (cyclical-treatment proxy). Reads A$readmit, A$readmit_site. Writes outputs/tables/F_Readmit30.csv, F_Readmit30Site.csv.
  rs2 <- A$readmit_site |> filter(!is.na(pct_readmit30)) |> arrange(pct_readmit30)
  rs2$grp <- factor(rs2$grp, levels=rs2$grp)
  xlput("F_Readmit30", A$readmit); xlput("F_Readmit30Site", A$readmit_site)
  p <- ggplot(rs2, aes(grp, pct_readmit30, fill=grp)) +
    geom_col(width=.72) +
    geom_text(aes(label=paste0(pct_readmit30,"%")), hjust=-0.1, size=2.7, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(rs2$pct_readmit30)*1.15)) +
    labs(title="30-day readmission by cancer site (cyclical-treatment proxy)",
         subtitle=sprintf("Cohort: %.1f%% of inpatient stays followed by a re-admission within 30 days. High for cancers with repeated chemo/radio regimens (colorectal, lymphoma, leukaemia); PREDOMINANTLY scheduled cycles, not complications · Unit: index inpatient stays", A$readmit$pct_readmit30),
         x=NULL, y="% inpatient stays with re-admission within 30 days", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_first_inp <- function() {   # earlier chunk first-contact-inpatient-advanced-present-071
  .FIGLAB <<- "first-contact-inpatient-advanced-present-071"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Advanced-presentation proxy: cancer patients whose first FKRTL contact is inpatient. Reads A$late_first_inp. Writes outputs/tables/F_LateFirstInp.csv.
  lfi <- A$late_first_inp
  lfd <- data.frame(
    Pathway=c("First contact outpatient (elective/scheduled)","First contact inpatient (advanced/emergency proxy)"),
    pct=c(round(100-lfi$pct_first_inp_wt,1), lfi$pct_first_inp_wt))
  lfd$Pathway <- factor(lfd$Pathway, levels=rev(lfd$Pathway))
  xlput("F_LateFirstInp", lfd)
  p <- ggplot(lfd, aes(Pathway, pct, fill=Pathway)) +
    geom_col(width=.55) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.05, size=3.2, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("First contact outpatient (elective/scheduled)"=TEAL,"First contact inpatient (advanced/emergency proxy)"=RED), guide="none") +
    scale_y_continuous(limits=c(0,max(lfd$pct)*1.2)) +
    labs(title="Advanced-presentation proxy: cancer patients whose first FKRTL contact is inpatient",
         subtitle=sprintf("%.1f%% of cancer patients enter the FKRTL system via inpatient admission (proxy for symptomatic/advanced presentation, not early detection) · Unit: %% unique patients (weighted)", lfi$pct_first_inp_wt),
         x=NULL, y="% cancer patients", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_severe <- function() {   # earlier chunk severe-casemix-palliative-by-site-072
  .FIGLAB <<- "severe-casemix-palliative-by-site-072"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Severe casemix (INA-CBG severity III) share by cancer site. Reads A$late_severe_site, A$late_severe_year. Writes outputs/tables/F_LateSevereSite.csv, F_LateSevereYear.csv.
  lss <- A$late_severe_site |> filter(!is.na(pct_severe)) |> arrange(pct_severe)
  lss$grp <- factor(lss$grp, levels=lss$grp)
  xlput("F_LateSevereSite", A$late_severe_site); xlput("F_LateSevereYear", A$late_severe_year)
  p <- ggplot(lss, aes(grp, pct_severe, fill=grp)) +
    geom_col(width=.72) +
    geom_text(aes(label=paste0(pct_severe,"%")), hjust=-0.1, size=2.7, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(lss$pct_severe)*1.2)) +
    labs(title="Severe casemix (INA-CBG severity III) share by cancer site",
         subtitle="Per-claim resource-severity proxy (not stage). Severity III is rare in cancer (most cancer codes carry no explicit severity marker) · Unit: % FKRTL claims",
         x=NULL, y="% claims with severity III (proxy)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_comorbid <- function() {   # earlier chunk g-1-main-comorbidities-073
  .FIGLAB <<- "g-1-main-comorbidities-073"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Main comorbidities in JKN cancer patients. Reads A$comorbid. Writes its numbers to outputs/tables/ as CSV.
  cm <- A$comorbid |> arrange(pct)
  cm$komorbid <- factor(cm$komorbid, levels=cm$komorbid)
  p <- ggplot(cm, aes(komorbid, pct, fill=komorbid)) +
    geom_col(width=.72) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.1, size=2.9, color=NAVY) +
    coord_flip() +
    scale_fill_manual(values=colorRampPalette(c(TEAL,BLUE,NAVY,PURPLE,RED))(nrow(cm)), guide="none") +
    scale_y_continuous(limits=c(0,max(cm$pct)*1.15)) +
    labs(title="Main comorbidities in JKN cancer patients",
         subtitle=sprintf("Scanned from primary + secondary diagnoses (FKL15A + SDX) · Unit: %% of the %s cancer patients with a hospital claim", fmt(N_SCAN)),
         x=NULL, y="% of cancer patients", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_comorbid_n <- function() {   # earlier chunk g-2-number-of-comorbidities-per-patient-075
  .FIGLAB <<- "g-2-number-of-comorbidities-per-patient-075"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Number of tracked comorbidities per cancer patient. Reads A$comorbid_count. Writes its numbers to outputs/tables/ as CSV.
  cc <- A$comorbid_count
  cc$n_komorbid <- factor(cc$n_komorbid, levels=c("0","1","2","3+"))
  p <- ggplot(cc, aes(n_komorbid, pct, fill=n_komorbid)) +
    geom_col(width=.6) +
    geom_text(aes(label=paste0(ifelse(bound=="at least","at least ",ifelse(bound=="at most","at most ","")),pct,"%")), vjust=-0.4, size=3, color=NAVY) +
    scale_fill_manual(values=c("0"=GREEN,"1"=TEAL,"2"=AMBER,"3+"=RED), guide="none") +
    scale_y_continuous(limits=c(0,max(cc$pct)*1.15)) +
    labs(title="Number of tracked comorbidities per cancer patient",
         subtitle=sprintf("%s%.0f%% of patients have >=1 tracked comorbidity · Unit: %% of patients with a hospital claim%s", if (RAW_MODE) "" else "At most ", 100-cc$pct[cc$n_komorbid=="0"], if (RAW_MODE) "" else " (patients with an empty diagnosis field are not counted in the 0, 1 and 2 bars and were counted in the 3+ bar before the raw claims are extracted)"),
         x="Number of comorbidities", y="% of patients", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_cost_year <- function() {   # earlier chunk h-1-total-cancer-fkrtl-spending-per-year-077
  .FIGLAB <<- "h-1-total-cancer-fkrtl-spending-per-year-077"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer FKRTL claim spending per year. Reads A$cost_latest_year, A$cost_year. Writes its numbers to outputs/tables/ as CSV.
  cy <- A$cost_year
  p <- ggplot(cy, aes(yr, cost_bil_proj/1000)) +
    geom_col(fill=RED, width=.65) +
    geom_text(aes(label=sprintf("%.1f", cost_bil_proj/1000)), vjust=-0.4, size=2.9, color=NAVY) +
    annotate("rect", xmin=2019.5, xmax=2021.5, ymin=0, ymax=Inf, alpha=.07, fill=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,max(cy$cost_bil_proj/1000)*1.15)) +
    labs(title="Cancer FKRTL claim spending per year",
         subtitle=sprintf("Spending rose sharply after 2021; %d the highest · Unit: Claims (PSTV15-weighted projection), IDR trillion", A$cost_latest_year),
         x="Year", y="Spending (IDR trillion, national projection)", caption=CAP_COST) + th()
  print(arc_wrap_labels(p))
}

f_cost_site <- function() {   # earlier chunk spending-per-site-079
  .FIGLAB <<- "spending-per-site-079"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer FKRTL spending by site (%d). Reads A$cost_latest_year, A$cost_site. Writes its numbers to outputs/tables/ as CSV.
  cs <- A$cost_site |> filter(grp!="Other (other C codes)") |> arrange(total_bil)
  cs$grp <- factor(cs$grp, levels=cs$grp)
  p <- ggplot(cs, aes(grp, total_bil/1000, fill=as.character(grp))) +
    geom_col(width=.72) +
    geom_text(aes(label=sprintf("%.1f T", total_bil/1000)), hjust=-0.08, size=2.8, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SITE_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(cs$total_bil/1000)*1.2)) +
    labs(title=sprintf("Cancer FKRTL spending by site (%d)", A$cost_latest_year),
         subtitle="Breast, cervix, colorectal, leukaemia = the largest cost bearers · Unit: Claims (weighted projection), IDR trillion",
         x=NULL, y="Spending (IDR trillion, national projection)", caption=CAP_COST) + th()
  print(arc_wrap_labels(p))
}

f_cost_setting <- function() {   # earlier chunk spending-per-setting-op-vs-ip-080
  .FIGLAB <<- "spending-per-setting-op-vs-ip-080"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer spending by service setting (%d). Reads A$cost_latest_year, A$cost_setting. Writes its numbers to outputs/tables/ as CSV.
  cse <- A$cost_setting |> arrange(total_bil_idr)
  cse$setting <- factor(cse$setting, levels=cse$setting)
  p <- ggplot(cse, aes(setting, total_bil_idr/1000, fill=setting)) +
    geom_col(width=.5) +
    geom_text(aes(label=sprintf("%.1f T (med Rp %s)", total_bil_idr/1000, fmt(median_cost))), hjust=-0.04, size=2.9, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("Inpatient"=NAVY,"Outpatient"=BLUE), guide="none") +
    scale_y_continuous(limits=c(0,max(cse$total_bil_idr/1000)*1.35)) +
    labs(title=sprintf("Cancer spending by service setting (%d)", A$cost_latest_year),
         subtitle="Inpatient = far higher per-claim spending; outpatient = high volume · Unit: Claims (weighted projection), IDR trillion",
         x=NULL, y="Spending (IDR trillion, national projection)", caption=CAP_COST) + th()
  print(arc_wrap_labels(p))
}

f_cbg <- function() {   # earlier chunk h-3-costliest-ina-cbg-packages-082
  .FIGLAB <<- "h-3-costliest-ina-cbg-packages-082"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: 15 INA-CBG packages with the largest cancer spending (%d). Reads A$cbg_top, A$cost_latest_year. Writes its numbers to outputs/tables/ as CSV.
  cb <- A$cbg_top |> arrange(total_bil_idr) |> tail(15)
  cb$cbg <- factor(stringr::str_to_title(tolower(cb$cbg)), levels=stringr::str_to_title(tolower(cb$cbg)))
  p <- ggplot(cb, aes(cbg, total_bil_idr/1000, fill=total_bil_idr)) +
    geom_col(width=.74) +
    geom_text(aes(label=sprintf("%.1f T", total_bil_idr/1000)), hjust=-0.08, size=2.6, color=NAVY) +
    coord_flip() + scale_fill_gradient(low="#fca5a5", high="#7f1d1d", guide="none") +
    scale_y_continuous(limits=c(0,max(cb$total_bil_idr/1000)*1.18)) +
    labs(title=sprintf("15 INA-CBG packages with the largest cancer spending (%d)", A$cost_latest_year),
         subtitle="Radiotherapy, chemotherapy, and breast procedures dominate · Unit: Claims (weighted projection), IDR trillion",
         x=NULL, y="Spending (IDR trillion, national projection)", caption=CAP_COST) + th()
  print(arc_wrap_labels(p))
}

f_pareto <- function() {   # earlier chunk pareto-curve-084
  .FIGLAB <<- "pareto-curve-084"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer spending concentration: share held by the costliest patients. Reads A$pareto. Writes its numbers to outputs/tables/ as CSV.
  pr <- A$pareto
  prd <- rbind(data.frame(top_pct=0, spend_share=0), pr)
  p <- ggplot(prd, aes(top_pct, spend_share)) +
    geom_area(fill="#fecaca", alpha=.5) +
    geom_line(color=RED, linewidth=1) + geom_point(color=RED, size=2.4) +
    geom_text(data=pr, aes(label=paste0(spend_share,"%")), vjust=-0.9, size=3, color=NAVY) +
    geom_abline(slope=1, intercept=0, linetype="dashed", color=GREY) +
    scale_x_continuous(limits=c(0,22), breaks=c(0,1,5,10,20)) +
    scale_y_continuous(limits=c(0,100)) +
    labs(title="Cancer spending concentration: share held by the costliest patients",
         subtitle="Dashed line = even (egalitarian) distribution; the curve above it = concentration · Unit: Unique patients",
         x="% costliest patients (cumulative)", y="% of total cancer spending", caption=CAP_COST) + th()
  print(arc_wrap_labels(p))
}

f_cancer_share <- function() {   # earlier chunk cancer-share-of-jkn-fkrtl-spending-085
  .FIGLAB <<- "cancer-share-of-jkn-fkrtl-spending-085"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer share of total JKN FKRTL spending (%d). Reads A$cancer_share_fkrtl. Writes outputs/tables/H_CancerShare.csv.
  csf <- A$cancer_share_fkrtl
  shr <- data.frame(grp=c("Cancer spending","Non-cancer FKRTL spending"),
    bil=c(csf$cancer_bil, csf$total_fkrtl_bil-csf$cancer_bil))
  shr$grp <- factor(shr$grp, levels=c("Non-cancer FKRTL spending","Cancer spending"))
  xlput("H_CancerShare", data.frame(metric=c("Cancer spending (billion)","Total FKRTL (billion)","Cancer share (%)"),
    value=c(round(csf$cancer_bil,1), round(csf$total_fkrtl_bil,1), csf$pct)))
  p <- ggplot(shr, aes(x="", y=bil/1000, fill=grp)) +
    geom_col(width=.5) + coord_flip() +
    geom_text(aes(label=ifelse(grp=="Cancer spending", sprintf("Cancer: IDR %.0f T (%.1f%%)", csf$cancer_bil/1000, csf$pct), "")),
              position=position_stack(vjust=.5), size=3.2, color="white", fontface="bold") +
    scale_fill_manual(values=c("Cancer spending"=RED,"Non-cancer FKRTL spending"=GREY), name=NULL) +
    labs(title=sprintf("Cancer share of total JKN FKRTL spending (%d)", csf$year),
         subtitle=sprintf("Cancer absorbs %.1f%% of JKN FKRTL spending · Unit: Claims (weighted projection), IDR trillion", csf$pct),
         x=NULL, y="Spending (IDR trillion, national projection)", caption=CAP_COST) + th()
  print(arc_wrap_labels(p))
}

f_ses_rate <- function() {   # earlier chunk i-1-served-rate-by-membership-segment-087
  .FIGLAB <<- "i-1-served-rate-by-membership-segment-087"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Served cancer rate per 100,000 by membership segment. Reads A$ses_gradient. Writes its numbers to outputs/tables/ as CSV.
  sg <- A$ses_gradient |> arrange(rate_per100k)
  sg$segmen <- factor(sg$segmen, levels=sg$segmen)
  p <- ggplot(sg, aes(segmen, rate_per100k, fill=pbi)) +
    geom_col(width=.66) +
    geom_text(aes(label=fmt(rate_per100k)), hjust=-0.1, size=3, color=NAVY) +
    coord_flip() +
    scale_fill_manual(values=c("Non-PBI"=NAVY,"PBI (subsidised)"=AMBER), name=NULL) +
    scale_y_continuous(limits=c(0,max(sg$rate_per100k)*1.16)) +
    labs(title="Served cancer rate per 100,000 by membership segment",
         subtitle="PBI = subsidised members (poor/vulnerable); a lower rate signals access barriers · Unit: Unique patients (weighted)/100k",
         x=NULL, y="Patients served per 100,000", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_intensity <- function() {   # earlier chunk intensity-visits-inpatient-089
  .FIGLAB <<- "intensity-visits-inpatient-089"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer-service intensity by PBI status. Reads A$equity_segment. Writes its numbers to outputs/tables/ as CSV.
  eq <- A$equity_segment |> filter(pbi!="Missing")
  eqd <- eq |> select(pbi, mean_visits, pct_inp) |> tidyr::pivot_longer(-pbi, names_to="metrik", values_to="val") |>
    mutate(metrik=recode(metrik, mean_visits="Mean visits/patient", pct_inp="% ever inpatient"))
  p <- ggplot(eqd, aes(metrik, val, fill=pbi)) +
    geom_col(position=position_dodge(.7), width=.6) +
    geom_text(aes(label=round(val,1)), position=position_dodge(.7), vjust=-0.4, size=2.9, color=NAVY) +
    scale_fill_manual(values=c("Non-PBI"=NAVY,"PBI (subsidised)"=AMBER), name=NULL) +
    scale_y_continuous(limits=c(0,NA)) +
    labs(title="Cancer-service intensity by PBI status",
         subtitle="Non-PBI tend to have more visits; inpatient similar · Unit: Unique patients / visits",
         x=NULL, y="Value", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_median_cost <- function() {   # earlier chunk median-cost-per-patient-090
  .FIGLAB <<- "median-cost-per-patient-090"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Median cancer cost per patient by PBI status. Reads A$equity_segment. Writes its numbers to outputs/tables/ as CSV.
  ec <- A$equity_segment |> filter(pbi!="Missing", !is.na(median_cost)) |> arrange(median_cost)
  ec$pbi <- factor(ec$pbi, levels=ec$pbi)
  p <- ggplot(ec, aes(pbi, median_cost/1e6, fill=pbi)) +
    geom_col(width=.5) +
    geom_text(aes(label=sprintf("IDR %.1f M", median_cost/1e6)), hjust=-0.08, size=3.2, color=NAVY) +
    coord_flip() + scale_fill_manual(values=c("Non-PBI"=NAVY,"PBI (subsidised)"=AMBER), guide="none") +
    scale_y_continuous(limits=c(0,max(ec$median_cost/1e6)*1.25)) +
    labs(title="Median cancer cost per patient by PBI status",
         subtitle=paste0("Non-PBI cost is higher (greater service intensity/access) · Unit: Unique patients, IDR, ", COST47_LAB),
         x=NULL, y="Median cost/patient (IDR million)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_island_equity <- function() {   # earlier chunk i-3-between-island-inequality-092
  .FIGLAB <<- "i-3-between-island-inequality-092"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer-service intensity by island (mean visits & median cost). Reads A$equity_island. Writes its numbers to outputs/tables/ as CSV.
  ei <- A$equity_island |> arrange(median_cost)
  ei$island <- factor(ei$island, levels=ei$island)
  p <- ggplot(ei, aes(island, mean_visits, fill=island)) +
    geom_col(width=.66) +
    geom_text(aes(label=paste0(round(mean_visits)," visits · med IDR ",round(median_cost/1e6,1),"M")), hjust=-0.04, size=2.7, color=NAVY) +
    coord_flip() + scale_fill_manual(values=ISLAND_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(ei$mean_visits)*1.55)) +
    labs(title="Cancer-service intensity by island (mean visits & median cost)",
         subtitle="Java is more intensive; Eastern Indonesia lower (limited oncology access/capacity) · Unit: Unique patients",
         x=NULL, y="Mean visits per patient", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_conc_index <- function() {   # earlier chunk concentration-index-i6-094
  .FIGLAB <<- "concentration-index-i6-094"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer Concentration Index (SES rank proxy = JKN segment). Reads A$ci_inp, A$ci_visits. Writes outputs/tables/I_ConcIndex.csv.
  cid <- data.frame(
    Measure=c("CI utilisation (visit count)","CI ever inpatient"),
    CI=c(A$ci_visits$CI, A$ci_inp$CI)) |> filter(!is.na(CI)) |> arrange(CI)
  cid$Measure <- factor(cid$Measure, levels=cid$Measure)
  xlput("I_ConcIndex", cid)
  p <- ggplot(cid, aes(Measure, CI, fill=CI>0)) +
    geom_col(width=.55) + geom_hline(yintercept=0, linetype="dashed", color=GREY) +
    geom_text(aes(label=sprintf("%.3f", CI), hjust=ifelse(CI>0,-0.2,1.2)), size=3.2, color=NAVY) +
    coord_flip() +
    scale_fill_manual(values=c("TRUE"=RED,"FALSE"=BLUE), name=NULL,
      labels=c("TRUE"="Pro-better-off (CI>0)","FALSE"="Pro-poor (CI<0)")) +
    scale_y_continuous(expand=expansion(mult=c(.2,.2))) +
    labs(title="Cancer Concentration Index (SES rank proxy = JKN segment)",
         subtitle=sprintf("CI>0 = concentrated among better-off segments (pro-rich); CI<0 = pro-poor. Utilisation CI=%.3f, inpatient CI=%.3f. Small values = weak utilisation inequality AMONG the already-diagnosed · Unit: index [-1,1]", A$ci_visits$CI, A$ci_inp$CI),
         x=NULL, y="Concentration Index (CI)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_ses_test <- function() {   # earlier chunk ses-gradient-test-chi-square-cramer-v-i5-096
  .FIGLAB <<- "ses-gradient-test-chi-square-cramer-v-i5-096"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: SES gradient: % of cancer patients ever inpatient, by segment (I5). Reads A$ses_gradient_inp. Writes outputs/tables/I_SESgradTest.csv.
  sgt <- A$ses_gradient_inp$table |> arrange(pct_pos)
  sgt$seg <- factor(sgt$seg, levels=sgt$seg)
  xlput("I_SESgradTest", A$ses_gradient_inp$table)
  SEG_COLS <- c("Non-worker (BP)"=GREY,"PBI APBN"=AMBER,"PBI APBD"=ORANGE,"PBPU (self-paying)"=BLUE,"PPU"=NAVY)
  p <- ggplot(sgt, aes(seg, pct_pos, fill=seg)) +
    geom_col(width=.66) +
    geom_text(aes(label=paste0(pct_pos,"%")), hjust=-0.08, size=3, color=NAVY) +
    coord_flip() + scale_fill_manual(values=SEG_COLS, guide="none") +
    scale_y_continuous(limits=c(0,max(sgt$pct_pos)*1.15)) +
    labs(title="SES gradient: % of cancer patients ever inpatient, by segment (I5)",
         subtitle=sprintf("Chi-square segment x inpatient: chi2=%s (df=%s), p=%s, Cramer V=%s. Statistically significant but weak effect · Unit: %% unique patients (weighted)",
           formatC(A$ses_gradient_inp$chisq,format="f",digits=0), A$ses_gradient_inp$df,
           format(A$ses_gradient_inp$p_value,scientific=TRUE,digits=2), formatC(A$ses_gradient_inp$cramers_v,format="f",digits=3)),
         x=NULL, y="% patients ever inpatient", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_age_std <- function() {   # earlier chunk age-standardised-burden-ratio-i7-098
  .FIGLAB <<- "age-standardised-burden-ratio-i7-098"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Age-standardised cancer burden ratio by segment (SP2020 standard). Reads A$age_std_seg. Writes outputs/tables/I_AgeStdSeg.csv.
  asg <- A$age_std_seg |> filter(!is.na(std_ratio)) |> arrange(std_ratio)
  asg$group <- factor(asg$group, levels=asg$group)
  xlput("I_AgeStdSeg", A$age_std_seg |> filter(!is.na(std_ratio)))
  p <- ggplot(asg, aes(group, std_ratio, fill=std_ratio>1)) +
    geom_col(width=.66) + geom_hline(yintercept=1, linetype="dashed", color=GREY) +
    geom_text(aes(label=sprintf("%.2f", std_ratio), hjust=ifelse(std_ratio>1,-0.2,1.2)), size=3, color=NAVY) +
    coord_flip() +
    scale_fill_manual(values=c("TRUE"=RED,"FALSE"=BLUE), name=NULL,
      labels=c("TRUE"="Above cohort composition","FALSE"="Below cohort composition")) +
    scale_y_continuous(expand=expansion(mult=c(.05,.16))) +
    labs(title="Age-standardised cancer burden ratio by segment (SP2020 standard)",
         subtitle="Each segment's age composition relative to the whole cohort, standardised to Indonesia's 2020 population age structure. >1 = older/heavier age burden · Unit: ratio (cohort=1)",
         x=NULL, y="Age-standardised ratio (cohort=1)", caption=CAP) + th()
  print(arc_wrap_labels(p))
}

f_riskesdas_nat <- function() {   # earlier chunk j-1-community-vs-served-prevalence-natio-100
  .FIGLAB <<- "j-1-community-vs-served-prevalence-natio-100"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Cancer prevalence: community (Riskesdas) vs JKN served, per 1,000. Reads A$riskesdas_national, A$riskesdas_summary. Writes outputs/tables/J_RiskesdasNat.csv.
  rn <- A$riskesdas_national; rs <- A$riskesdas_summary
  natd <- data.frame(
    Source=c("Community (Riskesdas 2018, self-report, point prevalence)",
             "JKN served 2024 (per year)",
             "JKN served cumulative 2015-2024 (ever-claimed)"),
    permil=c(rs$community_permil, rs$served_2024_per100k/100, rs$served_cumulative_permil))
  natd$Source <- factor(natd$Source, levels=rev(natd$Source))
  xlput("J_RiskesdasNat", natd)
  p <- ggplot(natd, aes(Source, permil, fill=Source)) +
    geom_col(width=.62) +
    geom_text(aes(label=sprintf("%.2f /1000", permil)), hjust=-0.06, size=3, color=NAVY) +
    coord_flip() +
    scale_fill_manual(values=c(TEAL,BLUE,NAVY), guide="none") +
    scale_y_continuous(limits=c(0,max(natd$permil)*1.25)) +
    labs(title="Cancer prevalence: community (Riskesdas) vs JKN served, per 1,000",
         subtitle="Different denominator/year, not directly subtractable; ratio = ascertainment+access signal · Unit: per 1,000 population/members",
         x=NULL, y="Prevalence per 1,000", caption=paste(CAP,"| + Riskesdas 2018 (B10B04, weight_final)")) + th()
  print(arc_wrap_labels(p))
}

f_riskesdas_scatter <- function() {   # earlier chunk served-vs-community-scatter-101
  .FIGLAB <<- "served-vs-community-scatter-101"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: JKN served vs community (Riskesdas) cancer prevalence per province. Reads A$riskesdas_prov. Writes its numbers to outputs/tables/ as CSV.
  rp <- A$riskesdas_prov |> filter(!is.na(comm_permil), prov_name!="Unknown")
  p <- ggplot(rp, aes(comm_permil, served_permil, color=island)) +
    geom_point(size=2.6, alpha=.85) +
    ggrepel::geom_text_repel(aes(label=prov_name), size=2.5, color=NAVY, max.overlaps=14, seg.color=GREY) +
    scale_color_manual(values=ISLAND_COLS, name=NULL) +
    scale_x_continuous(limits=c(0,NA)) + scale_y_continuous(limits=c(0,NA)) +
    labs(title="JKN served vs community (Riskesdas) cancer prevalence per province",
         subtitle="x-axis 2018 self-reported community; y-axis JKN cumulative served · Unit: per 1,000",
         x="Community Riskesdas (per 1,000)", y="JKN cumulative served (per 1,000)", caption=paste(CAP,"| + Riskesdas 2018")) + th() +
    guides(color=guide_legend(nrow=2))
  print(arc_wrap_labels(p))
}

f_gap_ratio <- function() {   # earlier chunk gap-ratio-served-community-102
  .FIGLAB <<- "gap-ratio-served-community-102"   # companion csv of the figure keeps the name of the earlier edition
  # Chart: Ratio of JKN served ÷ community (Riskesdas) prevalence per province. Reads A$riskesdas_prov. Writes its numbers to outputs/tables/ as CSV.
  rg2 <- A$riskesdas_prov |> filter(!is.na(gap_ratio), prov_name!="Unknown") |> arrange(gap_ratio) |> head(20)
  rg2$prov_name <- factor(rg2$prov_name, levels=rg2$prov_name)
  p <- ggplot(rg2, aes(prov_name, gap_ratio, fill=island)) +
    geom_col(width=.76) +
    geom_text(aes(label=paste0(gap_ratio,"x")), hjust=-0.12, size=2.6, color=NAVY) +
    coord_flip() + scale_fill_manual(values=ISLAND_COLS, name=NULL) +
    scale_y_continuous(limits=c(0,max(rg2$gap_ratio)*1.12)) +
    labs(title="Ratio of JKN served ÷ community (Riskesdas) prevalence per province",
         subtitle="A low ratio = served is relatively close to community self-report (potentially limited ascertainment) · Unit: ratio",
         x=NULL, y="Ratio served / community", caption=paste(CAP,"| + Riskesdas 2018")) + th() +
    guides(fill=guide_legend(nrow=2))
  print(arc_wrap_labels(p))
}

# ---- Conceptual framework: no data ----------------------------------------------------------------------------------------------
# The pathway of a person with cancer in JKN and what claims record at each step; reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Cancer in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Diagnosis and treatment: surgery, chemotherapy, radiotherapy", "Outcome, spending and payment")
  seen <- c("Not recorded: only the person who reaches a covered service appears", "Primary-care diagnosis and contact; capitation, so no fee per visit",
            "Referral link and type of the referring facility", "Diagnosis codes and INA-CBG package; no stage and no date of diagnosis", "Length of stay, readmission, recorded death and verified amount")
  hyp  <- c("H1, H2", "H3", "H3", "H4, H5", "H6, H7")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: people with cancer who are never diagnosed, stage and date of diagnosis, histology, survival, care outside the scheme, drugs and out-of-pocket payment")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = 50, y = 7.5, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}
