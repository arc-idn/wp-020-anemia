# Step 10. Checks and sensitivity of five choices of the analysis, computed from the cleaned claims (the environment CL of R/05_load.R). Nothing here changes
# a table of the paper: the tables of list A keep the definitions of the earlier editions, and the figures below size what another definition would change.
# Reads CL (mh, an_claims, pt) and A; writes outputs/tables/check_*.csv. Result: the list CK.
CK <- list()
mh <- CL$mh; an_claims <- CL$an_claims
blank <- function(x) { x <- toupper(trimws(x)); x[x == ""] <- NA; x }
yrs <- 2015:2024

# (1) Empty diagnosis, referral and package fields by year, over all hospital claims of the patients
cl <- an_claims; cl$yr <- as.integer(cl$year)
CK$empty <- do.call(rbind, lapply(yrs, function(y) { d <- cl[cl$yr == y, ]
  data.frame(Year = y, Claims = nrow(d), `Main diagnosis empty (%)` = round(100 * mean(is.na(blank(d$FKL15A))), 1),
             `Referral number empty (%)` = round(100 * mean(is.na(d$FKP02) | trimws(d$FKP02) == ""), 1),
             `INA-CBG text empty (%)` = round(100 * mean(is.na(blank(d$FKL19A))), 1), check.names = FALSE) }))

# (2) The blood-related package marker: what the package text of the flagged claims says
fh <- mh[mh$src == "FKRTL", ]
flag <- fh$transfuse %in% TRUE
strict <- grepl("TRANSFUSI|TRANFUSI", fh$cbg)
rbc <- grepl("SEL DARAH MERAH", fh$cbg)
CK$tf <- list(n_claims = nrow(fh), flagged = sum(flag), strict = sum(strict), rbc = sum(flag & rbc), other = sum(flag & !strict & !rbc),
              strict_pts = length(unique(fh$pid[strict])), hosp_pts = length(unique(fh$pid)), flag_pts = length(unique(fh$pid[flag])))
CK$tf_year <- do.call(rbind, lapply(yrs, function(y) { d <- fh[fh$yr == y, ]; s <- grepl("TRANSFUSI|TRANFUSI", d$cbg); fl <- d$transfuse %in% TRUE
  data.frame(Year = y, `Claims with a blood-related package (weighted)` = round(sum(d$w[fl])), `Claims with a transfusion package (weighted)` = round(sum(d$w[s])),
             `Claims with a transfusion package (sample)` = sum(s), check.names = FALSE) }))

# (3) Main diagnosis by the first filled field (FKL15A, FKL16, FKL17A, FKL18) instead of FKL15A alone
pd <- dplyr::coalesce(blank(cl$FKL15A), blank(cl$FKL16), blank(cl$FKL17A), blank(cl$FKL18))
is_pr <- substr(pd, 1, 3) %in% c("D50", "D64")
is_pr15 <- substr(blank(cl$FKL15A), 1, 3) %in% c("D50", "D64")
py <- function(flag) { d <- cl[flag, ]; d <- d |> dplyr::group_by(PSTV01, yr) |> dplyr::summarise(w = max(PSTV15), .groups = "drop")
  d |> dplyr::group_by(yr) |> dplyr::summarise(n = dplyr::n(), wt = round(sum(w)), .groups = "drop") }
cp <- function(flag) { d <- cl[flag & !is.na(cl$FKL48) & cl$FKL48 > 0, ]
  d |> dplyr::group_by(yr) |> dplyr::summarise(claims = dplyr::n(), bil = round(sum(FKL48 * PSTV15) / 1e9, 2), .groups = "drop") }
a <- py(is_pr15); b <- py(is_pr); ca <- cp(is_pr15); cb <- cp(is_pr)
CK$prim <- data.frame(Year = yrs,
  `Patients, main diagnosis in FKL15A (weighted)` = a$wt[match(yrs, a$yr)], `Patients, main diagnosis by the first filled field (weighted)` = b$wt[match(yrs, b$yr)],
  `Cost, FKL15A (IDR billion)` = ca$bil[match(yrs, ca$yr)], `Cost, first filled field (IDR billion)` = cb$bil[match(yrs, cb$yr)], check.names = FALSE)
CK$prim_pts15 <- length(unique(cl$PSTV01[is_pr15])); CK$prim_pts <- length(unique(cl$PSTV01[is_pr]))
CK$prim_cost15 <- sum(ca$bil); CK$prim_cost <- sum(cb$bil)

# (4) Number of comorbid groups: the earlier tables put a patient with a missing total into the group "3 or more"
cm <- an_claims[an_claims$PSTV01 %in% CL$mhpid, ]
fl <- function(p) as.integer(CL$or3(CL$rx(cm$FKL15A, paste0("^", p)), CL$rx(cm$SDX, paste0("(^|[^A-Z])", p))))
part <- function(p) tapply(fl(p), cm$PSTV01, function(v) if (all(is.na(v))) NA_integer_ else max(v, na.rm = TRUE))
pp <- list(part("N1[789]"), part("C"), part("K(2[0-9]|5[0-9]|6[0-3]|92)"), part("O"), part("E1[0-4]"))
tot <- Reduce(`+`, pp)
na0 <- Reduce(`+`, lapply(pp, function(v) { v[is.na(v)] <- 0L; v }))
CK$h2 <- data.frame(`Number of comorbid groups` = c("0", "1", "2", "3 or more", "Missing total"),
  `Earlier tables (patients, sample)` = c(sum(tot %in% 0), sum(tot %in% 1), sum(tot %in% 2), sum(tot >= 3 | is.na(tot)), NA),
  `Missing counted as none (patients, sample)` = c(sum(na0 == 0), sum(na0 == 1), sum(na0 == 2), sum(na0 >= 3), NA), check.names = FALSE)
CK$h2_na <- sum(is.na(tot)); CK$h2_n <- length(tot)
CK$h2_3_old <- sum(tot >= 3 | is.na(tot)); CK$h2_3_new <- sum(na0 >= 3)
CK$comorb_hosp_den <- length(unique(cm$PSTV01))

# (5) Four-character codes: the main diagnosis field holds three characters; the FKTP field and the secondary list hold four
fk <- blank(readRDS(file.path("data", "fktp_an_claims.rds"))$FKP15); fk <- fk[substr(fk, 1, 3) %in% c("D50", "D64")]
CK$fktp4 <- sort(table(substr(fk, 1, 4)), decreasing = TRUE)
CK$fktp_n <- length(fk); CK$fktp_d649 <- sum(substr(fk, 1, 4) == "D649"); CK$fktp_3char <- sum(nchar(fk) == 3 | grepl("[^0-9A-Z]", substr(fk, 4, 4)))
CK$main_len <- table(nchar(blank(cl$FKL15A)[is_pr15]))

# (6) Province codes outside the lookup and ages outside 0 to 110
CK$prov <- data.frame(code = c(98, 99), patients = sapply(c(98, 99), function(k) sum(pt$prov %in% k)))
CK$prov_na <- sum(is.na(pt$prov)); CK$age_na <- sum(is.na(pt$age))
for (n in c("empty", "tf_year", "prim", "h2")) utils::write.csv(CK[[n]], file.path(OUT_DIR, "tables", paste0("check_", n, ".csv")), row.names = FALSE)

# (7) Case fatality of the inpatient episodes of 2019 to 2024 with the code as the main diagnosis (FKL15A) and with the code in another position
hit <- an_claims[an_claims$an_hit, ]                         # same rows, same order, as the hospital rows of mh
stopifnot(nrow(hit) == sum(mh$src == "FKRTL"))
mf <- mh[mh$src == "FKRTL", ]
mf$is_main <- CL$an_primary(hit) %in% TRUE
inp <- mf[mf$lvl == "fkrtl_inp" & mf$yr >= 2019, ]    # 2019 to 2024: the field of the main diagnosis is filled in every claim of those years
CK$cfr <- list(main_n = sum(inp$is_main), main_d = sum(inp$is_main & inp$fkl14 %in% 3), sec_n = sum(!inp$is_main), sec_d = sum(!inp$is_main & inp$fkl14 %in% 3))

# (8) Scope of the referral figures: all hospital claims of the cohort patients (tables of the paper) against the claims with the code only
via <- !is.na(cl$FKP02) & trimws(cl$FKP02) != ""
CK$ref_scope <- data.frame(Year = yrs,
  `All hospital claims of the patients (%)` = round(100 * tapply(via, cl$yr, mean)[as.character(yrs)], 1),
  `Claims with the code only (%)` = round(100 * tapply(via[cl$an_hit], cl$yr[cl$an_hit], mean)[as.character(yrs)], 1), check.names = FALSE)
CK$ref_claims_all <- nrow(cl); CK$ref_claims_hit <- sum(cl$an_hit)
ih <- cl[cl$an_hit & cl$FKL10 %in% 2, ]; rg <- ih[!is.na(ih$FKL25) & ih$FKL25 != 98, ]
CK$geo_hit <- c(same = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26, na.rm = TRUE), cross = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26, na.rm = TRUE),
                prov = sum(rg$FKL05 != rg$FKL25, na.rm = TRUE), tot = nrow(rg))
rt <- ih[!is.na(ih$FKL28) & ih$FKL28 != 98, ]
CK$refr_hit <- round(100 * prop.table(table(rt$FKL28))[c("2", "1")], 1)
utils::write.csv(CK$ref_scope, file.path(OUT_DIR, "tables", "check_ref_scope.csv"), row.names = FALSE)
