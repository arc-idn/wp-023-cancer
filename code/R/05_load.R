# Step 5. Loads the data of the paper: the 72 aggregate tables of the engine run (list A), the cost bundle on the verified amount, the tables the
# bundle lacks and, from the raw hospital claims of data/raw/, the cost, comorbidity, readmission, late-presentation and referral-gate tables.
# All of that is done by R/01_clean.R (which sources R/02_tables.R, R/00_riskesdas.R and R/03_raw.R). Reads cancer_jkn_aggregates.rds,
# cancer_jkn_cost_fkl48.rds, data/ and R/; writes outputs/tables/raw_vs_published.csv and outputs/tables/revision_raw_vs_frozen.csv.

source("R/01_clean.R")
pt <- A$pt                      # one row per patient: weight, sex, age, segment, province, island and the visit counts
SITE_LAB <- A$meta$rank_lab     # the twelve named cancer sites and the group of all other C codes, in the order of the engine
cf <- A$cohort_flow             # the flow from the sampled members to the analytic cohort

# ---- English labels without a dash: category labels from the engine and the survey carry no en dash or em dash in the text -------------
relab <- function(x) { if (is.factor(x)) x <- as.character(x); if (is.character(x)) x <- gsub("[–—]", "-", x); x }
for (nm in names(A)) { x <- A[[nm]]
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (is.character(c) || is.factor(c)) { lv <- is.factor(c); r <- relab(c); if (lv) factor(r, levels = unique(relab(levels(c)))) else r } else c); A[[nm]] <- x } }

# ---- Diagnosis fields of the raw hospital claims: how many claims of the case patients carry a cancer code in each field, by year -----------------
# (Data section of the paper). Reads data/raw/cancer_fkrtl_claims.csv.gz; writes outputs/tables/fields_by_year.csv.
FIELDS <- local({
  cl <- utils::read.csv("data/raw/cancer_fkrtl_claims.csv.gz", na.strings = "", stringsAsFactors = FALSE,
    colClasses = c(pid = "NULL", year = "integer", w = "NULL", fkl03 = "NULL", fkl04 = "NULL", fkl10 = "NULL", fkl14 = "NULL", fkl15a = "character",
                   fkl16 = "character", fkl17a = "character", fkl18 = "character", fkl19a = "NULL", sdx = "character", fkl47 = "NULL", fkl48 = "NULL", fkp02 = "NULL"))
  is_c <- function(x) grepl("^C[0-9][0-9]", toupper(trimws(substr(x, 1, 3))))
  fl <- data.frame(year = cl$year, a = is_c(cl$fkl15a), b = is_c(cl$fkl16), c = is_c(cl$fkl17a), d = is_c(cl$fkl18),
                   s = grepl("(^|[^A-Z])C[0-9][0-9]", toupper(cl$sdx)))
  fl$any <- fl$a | fl$b | fl$c | fl$d | fl$s
  N_CLAIMS_RAW <<- nrow(cl)
  r <- stats::aggregate(cbind(claims = 1, any, a, b, c, d, s) ~ year, fl, sum)
  names(r) <- c("Year", "Hospital claims of the case patients", "With a cancer code in any field", "FKL15A", "FKL16", "FKL17A", "FKL18", "SDX")
  r })
utils::write.csv(FIELDS, file.path(OUT_DIR, "tables", "fields_by_year.csv"), row.names = FALSE)
