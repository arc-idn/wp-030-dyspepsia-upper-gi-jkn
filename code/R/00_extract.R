## ============================================================================
## NCD-T-01  STEP 0: EXTRACT (database -> analysis/data/)       the analysis server only
##
## Copies the raw rows this analysis needs out of the BPJS Kesehatan sample database (BPJS_DB_NAME)
## (schema `reguler`, the ~1% household sample of BPJS Kesehatan) into
## analysis/data/. Nothing here decides who is a dyspepsia / upper-GI case, how a
## patient is counted, or how a visit is classified: those decisions live in
## 01_clean.R and 02_tables.R, which run from the files below without the
## database. Run this again only when the source database changes.
##
##   Rscript analysis/R/00_extract.R       (a few minutes)
##   Password: libpq reads ~/.pgpass or the PGPASSWORD variable (never written here).
##
## The selection below is a deliberately WIDE net (any K2x, K3x or K92 text), so
## that the exact case definition (01_clean.R, section 1) can be changed without
## going back to the database.
##
## Files written (raw BPJS column names; person id carried as text):
##   fkrtl_ugi_claims.rds    every FKRTL claim with K21, K25-K29, K30, K31 or K92 anywhere in
##                           FKL15A, FKL16, FKL17A, FKL18 or SDX (all columns the analysis uses)
##   fkrtl_cohort_dx.rds     diagnosis and referral columns of ALL FKRTL claims of the people
##                           above (for comorbidity, alarm features, referral)
##   fktp_ugi_claims.rds     FKTP claims whose diagnosis FKP15 starts with K2, K3 or K92
##   member_geo.rds          member rows (residence vs registered facility) of every person
##                           in the files above
##   reference_counts.rds    people with any FKRTL claim, people in the membership file (whole sample)
##   pop_latest.rds          JKN members (latest record per person), summed weight by
##                           segment x province x sex x class x birth year (general population)
## ============================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })
DATA <- if (dir.exists("analysis/data")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE)
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"),
                 host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")),
                 user = Sys.getenv("BPJS_DB_USER"))   # password: PGPASSWORD / ~/.pgpass
q <- function(sql) dbGetQuery(con, sql)
save_data <- function(x, name) { saveRDS(x, file.path(DATA, name), compress = "xz"); message(sprintf("%-24s %9d rows", name, nrow(x))); invisible(x) }
PID <- "(\"PSTV01\"::bigint)::text"   # the person id is a large integer stored as double: carried as text

# Wide net: any diagnosis text on an FKRTL claim that contains an upper-GI code.
WIDE <- "upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'K(2[15-9]|3[01]|92)'"
dbExecute(con, sprintf("CREATE TEMP TABLE ugi_people AS SELECT DISTINCT %s AS pid FROM reguler.fkrtl WHERE %s", PID, WIDE))
dbExecute(con, "CREATE INDEX ON ugi_people(pid)")

save_data(q(sprintf("
  SELECT %s AS \"PSTV01\", \"PSTV15\", \"PSTV05\", \"PSTV03\", \"PSTV08\", \"PSTV07\", \"PSTV09\", \"PSTV10\", \"PSTV18\", year,
         \"FKL03\", \"FKL04\", \"FKL07\", \"FKL09\", \"FKL10\", \"FKL11\", \"FKL14\", \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\",
         \"FKL19A\", \"FKL48\", \"SDX\"
  FROM reguler.fkrtl WHERE %s", PID, WIDE)), "fkrtl_ugi_claims.rds")

save_data(q(sprintf("
  SELECT %s AS \"PSTV01\", f.year, f.\"FKL15A\", f.\"FKL16\", f.\"SDX\", f.\"FKP02\",
         f.\"FKL05\", f.\"FKL06\", f.\"FKL25\", f.\"FKL26\", f.\"FKL28\"
  FROM reguler.fkrtl f JOIN ugi_people p ON %s = p.pid", gsub("\"PSTV01\"", "f.\"PSTV01\"", PID), gsub("\"PSTV01\"", "f.\"PSTV01\"", PID))),
  "fkrtl_cohort_dx.rds")

# FKTP: the diagnosis column FKP15 exists in every partition (it equals FKP14A where both exist).
fktp_tabs <- q("SELECT table_name FROM information_schema.tables WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
fktp <- do.call(rbind, lapply(fktp_tabs, function(tb) q(sprintf("
  SELECT '%1$s' AS source_table, %2$s AS \"PSTV01\", \"PSTV15\", \"PSTV05\", \"PSTV03\", \"PSTV08\", \"PSTV07\", \"PSTV09\", \"PSTV10\",
         date_kap, \"FKP15\"
  FROM reguler.%1$s WHERE upper(left(trim(\"FKP15\"), 3)) ~ '^K(2|3|92)'", tb, PID))))
save_data(fktp, "fktp_ugi_claims.rds")
dbWriteTable(con, "fktp_people", data.frame(pid = unique(fktp$PSTV01)), temporary = TRUE)
dbExecute(con, "INSERT INTO ugi_people SELECT pid FROM fktp_people WHERE pid NOT IN (SELECT pid FROM ugi_people)")
dbExecute(con, "CREATE INDEX ON fktp_people(pid)")

save_data(q(sprintf("
  SELECT %s AS \"PSTV01\", m.\"PSTV09\", m.\"PSTV10\", m.\"PSTV13\", m.\"PSTV14\"
  FROM reguler.member m JOIN ugi_people p ON %s = p.pid", gsub("\"PSTV01\"", "m.\"PSTV01\"", PID), gsub("\"PSTV01\"", "m.\"PSTV01\"", PID))),
  "member_geo.rds")

# Population reference: one record per person (the latest membership year).
save_data(q("
  SELECT seg, prov, sex, kelas, birth_year, count(*)::int AS n, sum(w) AS w
  FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text)
          \"PSTV08\"::int seg, \"PSTV09\"::int prov, \"PSTV05\"::int sex, \"PSTV07\"::int kelas,
          EXTRACT(YEAR FROM \"PSTV03\"::date)::int birth_year, \"PSTV15\"::numeric w
        FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z
  GROUP BY 1, 2, 3, 4, 5"), "pop_latest.rds")

# Two reference counts over the whole sample (people with any FKRTL claim; people in the membership file).
save_data(q("SELECT (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl)::int AS any_fkrtl_claim,
                    (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member)::int AS member_cohort"),
          "reference_counts.rds")
dbDisconnect(con)
files <- list.files(DATA, "\\.rds$", full.names = TRUE)
writeLines(c(paste("# Extract log,", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
             "| file | rows | MB | md5 |", "|---|---|---|---|",
             sprintf("| %s | %d | %.1f | %s |", basename(files), vapply(files, function(f) nrow(readRDS(f)), 1L),
                     file.size(files) / 1e6, tools::md5sum(files))),
           file.path(DATA, "EXTRACT_LOG.md"))
message("done")
