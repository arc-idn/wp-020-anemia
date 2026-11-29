# Step 5. Load: cleaning and tables run here from the files in data/ (R/01_clean.R, R/02_tables.R, R/02b_riskesdas.R). Reads data/*.rds; writes
# nothing. Result: A (list of tables), pt (one row per patient), RK (community anaemia from measured haemoglobin) and CL, the environment that holds
# the cleaned claims (mh, an_claims) for the checks of R/11_checks.R.
CL <- new.env()
sys.source("R/01_clean.R", envir = CL)
sys.source("R/02_tables.R", envir = CL)
A <- CL$A
RK <- local({
  source("R/02b_riskesdas.R", local = TRUE)
  RK
})
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(A)
## rule of 10: the claims at facilities of other ownership (fewer than 10) are the difference of the two margins of the
## setting table, so ownership is shown as public against private and other (the row keeps the code "Swasta")
local({
  ow <- A$ownership; j <- ow$owner != "Publik"
  q <- ow[which(ow$owner == "Swasta"), , drop = FALSE]; q$raw <- sum(ow$raw[j]); q$wt <- sum(ow$wt[j])
  A$ownership <<- rbind(ow[!j, , drop = FALSE], q)
})
pt <- A$pt
XL <- list()                                          # numbers behind every exhibit, filled by addXL() while the paper renders
