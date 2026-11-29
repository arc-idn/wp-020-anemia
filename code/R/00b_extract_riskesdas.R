## ============================================================================
## NCD-G-01  STEP 0b: EXTRACT measured haemoglobin (Dataverse -> analysis/data/)
##
## Reads the two harmonised survey files from the Dataverse (read-only, through
## the single DATAVERSE variable) and keeps only the columns the community
## anaemia triangulation needs. No threshold or prevalence is decided here;
## that is R/02b_riskesdas.R. Run again only if the survey files change.
##   Rscript analysis/R/00b_extract_riskesdas.R
## Files written: data/ski2023_hb.rds, data/riskesdas2018_hb.rds
## ============================================================================
suppressPackageStartupMessages({ library(haven); library(dplyr) })
DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE)
RK_DIR <- file.path(DATAVERSE, "1. Population Based", "Riskesdas", "2. Data Hasil")

d23 <- readRDS(file.path(RK_DIR, "Data Integrasi Stabil SKI 2023.rds"))
saveRDS(data.frame(
  w = as.numeric(d23$weight_hb),
  hb = suppressWarnings(as.numeric(haven::zap_labels(d23$hemoglobin))),
  age = suppressWarnings(as.numeric(haven::zap_labels(d23$age))),
  gender = as.character(haven::as_factor(d23$gender)),
  prov = as.character(d23$province_gis_name),
  district_type = as.character(haven::as_factor(d23$district_type))
), file.path(DATA, "ski2023_hb.rds"))
rm(d23); invisible(gc())

d18 <- readRDS(file.path(RK_DIR, "Data Integrasi Stabil Riskesdas 2018.rds"))
hb18 <- intersect(c("hemoglobin", "hb"), names(d18))
wv18 <- intersect(c("weight_hb", "weight_final"), names(d18))[1]
if (length(hb18) > 0) {
  saveRDS(data.frame(
    w = as.numeric(d18[[wv18]]),
    hb = suppressWarnings(as.numeric(haven::zap_labels(d18[[hb18[1]]]))),
    age = suppressWarnings(as.numeric(haven::zap_labels(d18$age))),
    gender = as.character(haven::as_factor(if ("gender" %in% names(d18)) d18$gender else d18$sex)),
    prov = as.character(d18$province_gis_name)
  ), file.path(DATA, "riskesdas2018_hb.rds"))
} else saveRDS(NULL, file.path(DATA, "riskesdas2018_hb.rds"))
message("done")
