## ==========================================================================
## NCD-J-01  Riskesdas 2018 community prevalence of cancer, by province (the triangulation of Pillar J)
##
## What it does: reads the individual file of Riskesdas 2018 from the Dataverse (read only) and counts, per province, the
## weighted share of respondents who answered "yes" to "ever diagnosed with cancer by a doctor" (B10B04 = 1), with the
## survey weight weight_final. It writes ONE small file of counts, data/riskesdas2018_b10b04_province.csv, which the report
## reads on every later run, so only the first run needs the Dataverse.
##
## Needs (first run only): the environment variable DATAVERSE = the Dataverse folder, e.g.
##     Sys.setenv(DATAVERSE = <the Dataverse folder on your computer>)
## and the file  <DATAVERSE>/1. Population Based/Riskesdas/Riskesdas 2018/Individu_Riskesdas 2018_Final.sav
## (about 1 GB; only three columns are read: weight_final, B1R1 province code, B10B04).
## Province codes are the BPS codes of the survey (11 to 94); 91 = Papua Barat, 94 = Papua as in the JKN sample.
## Output columns: prov, n_resp (raw respondents), n_yes (raw "yes"), w_total, w_yes (weighted).
## ==========================================================================
riskesdas_counts <- function(out = "data/riskesdas2018_b10b04_province.csv") {
  if (file.exists(out)) return(utils::read.csv(out))
  dv <- Sys.getenv("DATAVERSE")
  sav <- file.path(dv, "1. Population Based", "Riskesdas", "Riskesdas 2018", "Individu_Riskesdas 2018_Final.sav")
  if (!nzchar(dv) || !file.exists(sav))
    stop("data/riskesdas2018_b10b04_province.csv is missing and the Dataverse file is not reachable. ",
         "Set DATAVERSE to the Dataverse folder (read only) and run again; see R/00_riskesdas.R.")
  if (!requireNamespace("haven", quietly = TRUE)) stop("Install first: install.packages('haven')")
  d <- haven::read_sav(sav, col_select = c("weight_final", "B1R1", "B10B04"))
  w   <- as.numeric(d$weight_final)
  yes <- as.numeric(unclass(d$B10B04)) == 1
  prv <- as.integer(unclass(d$B1R1))
  ok  <- !is.na(w) & !is.na(prv)
  w <- w[ok]; yes <- yes[ok] %in% TRUE; prv <- prv[ok]
  r <- do.call(rbind, lapply(split(seq_along(prv), prv), function(i)
    data.frame(prov = prv[i[1]], n_resp = length(i), n_yes = sum(yes[i]), w_total = sum(w[i]), w_yes = sum(w[i][yes[i]]))))
  rownames(r) <- NULL
  utils::write.csv(r, out, row.names = FALSE)
  r
}
