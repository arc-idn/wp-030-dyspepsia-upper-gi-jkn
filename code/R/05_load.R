# Step 5. Load: cleaning and tables run here from the files in data/ (R/01_clean.R, R/02_tables.R), twice. The first run is the analysis as it was
# published (the decisions of R/01_clean.R section 1): list A and the objects of the run (the cleaned visits mh and patients pt, the claims of the case
# patients) are the basis of every exhibit and number of the paper. The second run switches two options of R/01_clean.R (the order of the diagnosis fields
# that gives the code of a claim, and the handling of an undecidable preventability flag) and exists only to size those two choices in Appendix A.1;
# no exhibit reads it. Reads data/*.rds; writes nothing. Result: A (list of tables), CL (environment of the published run), ALT (list of the tables of
# the second run that Appendix A.1 compares).
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
run_chain <- function(canonical_order = FALSE, unknown_as_no = FALSE) {      # cleaning and tables for one setting of the two options; returns the environment of the run
  old <- options(arc.code_order = if (canonical_order) "canonical" else "published", arc.acsc_unknown_as_no = unknown_as_no); on.exit(options(old))
  e <- new.env()
  sys.source("R/01_clean.R", envir = e)
  sys.source("R/02_tables.R", envir = e)
  e$A <- fix64(e$A)
  e
}
CL <- run_chain()
A <- CL$A
E2 <- run_chain(canonical_order = TRUE, unknown_as_no = TRUE)                  # the two options of R/01_clean.R switched, used by R/10_checks.R only
ALT <- list(strata_patient = E2$A$strata_patient, acsc_year = E2$A$acsc_year, acsc_summary = E2$A$acsc_summary, los = E2$A$los,
            table1 = E2$A$table1, n_pts = nrow(E2$A$pt))
ALT$n_code_diff <- sum(CL$mh$code != E2$mh$code | xor(is.na(CL$mh$code), is.na(E2$mh$code)))         # claims whose code differs between the two orders
rm(E2); invisible(gc())
