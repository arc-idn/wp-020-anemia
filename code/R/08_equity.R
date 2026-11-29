# Step 8. Equity measures and the arithmetic checks of the tables: served rate by membership segment, inverse care law ratio, concentration index of the
# served rate, chi-square test of admission by segment, and the five consistency checks. Reads A and pt (R/05_load.R) and the equity method of
# R/arc_equity.R; writes nothing. Result: the list EQ and the table QA.
source("R/arc_equity.R")
SEG_EN_ICL <- c("PBPU (Mandiri)"="Informal self-paying (PBPU)","Bukan Pekerja"="Non-worker (BP)",
  "PPU"="Formal-sector employee (PPU)","PBI APBN"="PBI central-subsidised","PBI APBD"="PBI regional-subsidised")
sg_raw <- A$ses_gradient |> mutate(rate1000_raw = an_wt/genpop_wt*1000)
il <- arc_icl(sg_raw$segmen, sg_raw$genpop_wt, sg_raw$rate1000_raw)
ci_served <- arc_ci(sg_raw$segmen, sg_raw$genpop_wt, sg_raw$rate1000_raw/1000, index="kakwani")
SEG_EN_ADM <- SEG_EN_ICL
seg_ord <- c("Non-worker (BP)","PBI regional-subsidised","PBI central-subsidised","Informal self-paying (PBPU)","Formal-sector employee (PPU)")
pseg <- pt |> dplyr::filter(!is.na(seg_lab), seg_lab!="Missing", seg_lab %in% names(SEG_EN_ADM))
seg_inp <- pseg |> group_by(seg_lab) |>
  summarise(n=dplyr::n(), pct_inp=100*sum(w[any_inp])/sum(w), .groups="drop") |>
  mutate(seg_en=factor(relab(seg_lab, SEG_EN_ADM), levels=seg_ord)) |> arrange(seg_en)
tabx <- table(pseg$seg_lab, pseg$any_inp)
chi <- suppressWarnings(chisq.test(tabx, correct=FALSE))
cramv <- sqrt(as.numeric(chi$statistic)/(sum(tabx)*(min(dim(tabx))-1)))

# arithmetic checks over the tables of the analysis (strata sum = cohort, weighted >= raw, Table 1 columns sum to 100, patients >= inpatients, Pareto monotone)
strata_raw_sum <- sum(A$strata_patient$raw)
cohort_n <- A$cohort_flow$analytic_cohort
wge_raw  <- as.integer(all(A$strata_patient$weighted >= A$strata_patient$raw))
t1o <- A$table1; t1o$Overall <- suppressWarnings(as.numeric(t1o$Overall))
t1_sum_min <- min((t1o |> group_by(char) |> summarise(s=sum(Overall,na.rm=TRUE),.groups="drop"))$s)
inp_pts <- sum(pt$any_inp)
pareto_ok <- as.integer(all(A$pareto$spend_share>=0 & A$pareto$spend_share<=100) && all(diff(A$pareto$spend_share)>=0))
qa_tbl <- data.frame(
  Check=c("Sum(strata raw) == cohort N","Weighted >= raw (strata)","Table1 Overall % sums ~100 (per char)",
          "Cohort patients >= inpatient patients","Pareto shares in [0,100] & monotone"),
  Observed=c(as.character(strata_raw_sum), wge_raw, sprintf("%.1f",t1_sum_min), as.character(cohort_n), pareto_ok),
  Expected=c(as.character(cohort_n), 1L, "100", as.character(inp_pts), 1L),
  Status=c(ifelse(strata_raw_sum==cohort_n,"OK","FLAG"), ifelse(wge_raw==1,"OK","FLAG"),
           ifelse(abs(t1_sum_min-100)<1,"OK","FLAG"), ifelse(cohort_n>=inp_pts,"OK","FLAG"),
           ifelse(pareto_ok==1,"OK","FLAG")), check.names=FALSE)
if (any(qa_tbl$Status != "OK")) stop("arithmetic check failed: see qa_tbl")
