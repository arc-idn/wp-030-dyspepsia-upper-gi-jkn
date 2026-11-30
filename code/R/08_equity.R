# Step 8. Equity measures and the arithmetic checks of the tables: the formal measures of the endoscopy rate by membership segment (Kakwani concentration
# index and inverse care law ratios, as in the earlier editions), the same measures for the served rate of upper gastrointestinal disease (new in this
# edition, computed from the unrounded rate), the representation of the segments and the three consistency checks. Reads A (R/05_load.R and R/06_house.R)
# and the equity method of R/arc_equity.R; writes nothing. Result: the objects ci, icl, ci_s, icl_s, icl_round (the ratio on the rounded rate, for Appendix
# A.1), qa and the segment table seg_tab.
source("R/arc_equity.R")
## The equity method needs language-invariant segment labels made from the numeric segment code, never the display label (the English label
## "Non-worker" would not be recognised and the segment would be dropped silently).
seg_map_id <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
sge2 <- A$ses_gradient_egd |> mutate(seg_canon = seg_map_id[as.character(seg)], rate_prop = egd_wt / genpop_wt)
ci  <- arc_ci(sge2$seg_canon, sge2$genpop_wt, sge2$rate_prop, index = "kakwani")             # endoscopy, as published
icl <- arc_icl(sge2$seg_canon, sge2$genpop_wt, sge2$rate_per100k)                             # endoscopy, on the rate rounded to one decimal, as published
icl_round <- arc_icl(sge2$seg_canon, sge2$genpop_wt, sge2$egd_wt / sge2$genpop_wt * 1e5)      # endoscopy, on the unrounded rate (sized in Appendix A.1)

sgs <- A$ses_gradient |> mutate(seg_canon = seg_map_id[as.character(seg)], rate_prop = ugi_wt / genpop_wt)
ci_s  <- arc_ci(sgs$seg_canon, sgs$genpop_wt, sgs$rate_prop, index = "kakwani")              # served rate of upper gastrointestinal disease
icl_s <- arc_icl(sgs$seg_canon, sgs$genpop_wt, sgs$rate_prop * 1000)

# arithmetic checks over the tables of the analysis (strata sum = cohort, weighted >= raw, Table 1 columns sum to about 100)
qsp <- A$strata_patient
qa_c1o <- round(sum(qsp$raw)); qa_c1e <- round(as.numeric(A$cohort_flow$analytic_cohort))
qa_c2  <- as.integer(all(qsp$weighted >= qsp$raw))
qa_t1  <- A$table1 |> group_by(char) |> summarise(s = sum(Overall, na.rm = TRUE), .groups = "drop")
qa_c3o <- round(qa_t1$s[which.max(abs(qa_t1$s - 100))], 1)
qa <- tibble::tibble(
  check = c("The diagnostic groups add up to the cohort of patients", "The weighted count is at least the sample count in each group", "The percentages of each characteristic in @tbl-t1 add up to about 100"),
  observed = c(qa_c1o, qa_c2, qa_c3o),
  expected = c(qa_c1e, 1, 100),
  status = c(ifelse(qa_c1o == qa_c1e, "OK", "FLAG"), ifelse(qa_c2 == 1, "OK", "FLAG"), ifelse(abs(qa_c3o - 100) <= 1.5, "OK", "FLAG")))
if (any(qa$status != "OK")) stop("arithmetic check failed: see qa")
