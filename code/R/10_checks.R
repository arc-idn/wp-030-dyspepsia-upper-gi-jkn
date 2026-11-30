# Step 10. Checks of the data and sizing of the choices of the analysis (Appendix A.1 and the data chapter): the share of hospital claims with an empty or numeric
# field by year, the preventability flag with an undecidable flag counted as no, the order of the diagnosis fields, the other diseases on two denominators and
# the verified amount by the field that carries the code. Reads the raw rows in data/, the objects of R/05_load.R (A, CL, ALT) and R/08_equity.R; writes the csv
# files outputs/tables/check_*.csv. No exhibit of the earlier edition depends on this file, and nothing here changes a table of the analysis.
CK <- list()
ALT <- lapply(ALT, .relab_df)                     # the second run carries the labels of the data: the English labels of R/06_house.R make the groups comparable
blank <- function(x) is.na(x) | trimws(as.character(x)) == ""
cl0 <- as.data.frame(readRDS(file.path("data", "fkrtl_ugi_claims.rds")))
cl0[] <- lapply(cl0, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
cl0 <- cl0[cl0$year >= 2015 & cl0$year <= 2024, ]
dy0 <- as.data.frame(CL$dysprtl)
dy0[] <- lapply(dy0, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)

# ---- fields that are empty or numeric, by year of the claim ----------------------------------------------------------------------------
yrs <- 2015:2024
CK$empty <- data.frame(
  Year = as.character(yrs),
  `Hospital claims (sample)` = as.numeric(table(factor(cl0$year, yrs))),
  `First diagnosis field empty (%)` = vapply(yrs, function(y) 100 * mean(blank(cl0$FKL15A[cl0$year == y])), 0),
  `Third diagnosis field empty (%)` = vapply(yrs, function(y) 100 * mean(blank(cl0$FKL17A[cl0$year == y])), 0),
  `Package text a numeric code (%)` = vapply(yrs, function(y) { p <- trimws(as.character(cl0$FKL19A[cl0$year == y])); 100 * mean(!blank(p) & grepl("^[0-9]+$", p)) }, 0),
  `Referral number empty (%)` = vapply(yrs, function(y) 100 * mean(blank(dy0$FKP02[round(dy0$year) == y])), 0),
  check.names = FALSE)
utils::write.csv(CK$empty, file.path(OUT_DIR, "tables", "check_empty.csv"), row.names = FALSE)

# ---- the claims without an amount ------------------------------------------------------------------------------------------------------
CK$n_nocost <- sum(is.na(cl0$FKL48) | cl0$FKL48 <= 0)

# ---- the preventability flag with an undecidable flag counted as no ----------------------------------------------------------------------
ac <- A$acsc_unknown_check
CK$acsc <- data.frame(Year = as.character(ac$yr), `Inpatient episodes` = ac$inpatient, `Admissions as published` = ac$acsc_published,
                      `Admissions if an undecidable flag counts as no` = ac$acsc_if_unknown_is_no, `Third diagnosis field empty` = ac$fkl17a_null,
                      `Share as published (%)` = round(100 * ac$acsc_published / ac$inpatient, 1),
                      `Share if an undecidable flag counts as no (%)` = round(100 * ac$acsc_if_unknown_is_no / ac$inpatient, 1), check.names = FALSE)
utils::write.csv(CK$acsc, file.path(OUT_DIR, "tables", "check_acsc.csv"), row.names = FALSE)
# the same flag by year from the second run (the option switched): must equal the column above
stopifnot(all(ALT$acsc_year$raw_acsc == ac$acsc_if_unknown_is_no))

# ---- the order of the diagnosis fields ---------------------------------------------------------------------------------------------------
pub <- A$strata_patient; alt <- ALT$strata_patient
o <- merge(data.frame(grp = as.character(pub$grp), pub_raw = pub$raw, pub_pct = pub$pct_w), data.frame(grp = as.character(alt$grp), alt_raw = alt$raw, alt_pct = alt$pct_w), by = "grp")
o <- o[order(-o$pub_raw), ]
CK$order <- data.frame(`Diagnostic group` = dl(o$grp), `Patients, published order (sample)` = o$pub_raw, `Patients, standard order (sample)` = o$alt_raw,
                       `Share, published order (%)` = o$pub_pct, `Share, standard order (%)` = o$alt_pct, check.names = FALSE)
CK$order_moved <- sum(abs(o$alt_raw - o$pub_raw)) / 2           # patients that change group, at least
CK$order_maxshift <- max(abs(o$alt_pct - o$pub_pct))
utils::write.csv(CK$order, file.path(OUT_DIR, "tables", "check_order.csv"), row.names = FALSE)

# ---- the other diseases on two denominators ----------------------------------------------------------------------------------------------
n_hosp <- sum(pt$any_fkrtl)
cmb <- A$comorbid
CK$comorb <- data.frame(Disease = dl(cmb$komorbid), `Patients with the disease (sample)` = cmb$n_pts,
                        `Per cent of all patients` = round(100 * cmb$n_pts / nrow(pt), 1),
                        `Per cent of patients with a hospital claim` = round(100 * cmb$n_pts / n_hosp, 1), check.names = FALSE)
CK$cc_undec <- sum(is.na(CL$cc$ncc))
CK$cc_rows <- nrow(CL$cc)
utils::write.csv(CK$comorb, file.path(OUT_DIR, "tables", "check_comorb.csv"), row.names = FALSE)

# ---- the verified amount by the field that carries the code --------------------------------------------------------------------------------
UG <- CL$UGI_RX; rxf <- CL$rx
first2 <- (rxf(toupper(cl0$FKL15A), UG) %in% TRUE) | (rxf(toupper(cl0$FKL16), UG) %in% TRUE)
amt <- ifelse(!is.na(cl0$FKL48) & cl0$FKL48 > 0, cl0$FKL48, NA_real_) * cl0$PSTV15 / 1e9
if (abs(sum(amt, na.rm = TRUE) - A$cost_total_bil) > 1) stop("the amount of the claims does not equal the total cost of the analysis")
CK$cost <- data.frame(`Diagnosis field that carries the code` = c("First or second diagnosis field (FKL15A, FKL16)", "Third or fourth field or the list of secondary diagnoses only", "All claims"),
                      `Hospital claims (sample)` = c(sum(first2 & !is.na(amt)), sum(!first2 & !is.na(amt)), sum(!is.na(amt))),
                      `Amount (IDR billion, weighted)` = c(sum(amt[first2], na.rm = TRUE), sum(amt[!first2], na.rm = TRUE), sum(amt, na.rm = TRUE)),
                      `Share of the amount (%)` = 100 * c(sum(amt[first2], na.rm = TRUE), sum(amt[!first2], na.rm = TRUE), sum(amt, na.rm = TRUE)) / sum(amt, na.rm = TRUE),
                      check.names = FALSE)
utils::write.csv(CK$cost, file.path(OUT_DIR, "tables", "check_cost.csv"), row.names = FALSE)
rm(cl0, dy0, first2, amt); invisible(gc())
