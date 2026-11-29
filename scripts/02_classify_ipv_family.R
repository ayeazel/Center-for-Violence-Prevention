# Stage 2: classify victims as intimate partner / family / other, and build
# the aggregate tables the dashboard will read.
#
# Usage (from the repo root, after stage 1):
#   Rscript scripts/02_classify_ipv_family.R [year]
#
# Reads:  data/derived/victims_raw_<year>.csv.gz, data-processed/agency_<year>.csv,
#         lookups/*.csv
# Writes: data/derived/victims_classified_<year>.csv.gz   (row-level, gitignored)
#         data-processed/victim_offense_counts_<year>.csv  main count table
#         data-processed/victim_demographics_<year>.csv
#         data-processed/qa_*_<year>.csv                   checks for review
#
# Scope: victims of type I (individual) or L (law enforcement officer) -- the
# only types for which relationship is collected -- connected to an in-scope
# offense (lookups/offense_codes.csv, in_scope = TRUE). All relationship
# classes are kept so shares and "unknown" rates can be computed.

suppressPackageStartupMessages(library(data.table))
source("R/classify.R")

year <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(year)) year <- "2025"
out <- function(dir, name) file.path(dir, sprintf("%s_%s.csv", name, year))

lookups <- load_lookups()
agency <- fread(out("data-processed", "agency"),
                select = c("ori", "state_abbr", "months_reported", "coverage_status"),
                colClasses = c(ori = "character"))

message("Reading row-level victims")
v <- fread(file.path("data/derived", sprintf("victims_raw_%s.csv.gz", year)),
           colClasses = "character", na.strings = NULL)

message("Classifying ", nrow(v), " victims")
cls <- classify_victims(v, lookups)
victims <- cls$victims
victims[agency, on = "ori", `:=`(state_abbr = i.state_abbr, coverage_status = i.coverage_status)]

# ---- QA tables (computed on all victims, before scoping) ----
fwrite(victims[, .N, by = .(ori_in_bh = !is.na(state_abbr))], out("data-processed", "qa_ori_match"))
fwrite(victims[, .N, by = victim_type][order(-N)], out("data-processed", "qa_victim_type"))
fwrite(victims[, .N, by = incident_year][order(incident_year)], out("data-processed", "qa_incident_year"))
fwrite(cls$relationships[, .N, by = .(rel_code, rel_class)][order(-N)],
       out("data-processed", "qa_relationship_codes"))

off <- victim_offenses(v[, c("victim_key", grep("^offense_", names(v), value = TRUE)), with = FALSE],
                       lookups$offense)
fwrite(off[, .N, by = .(offense_code, offense_group, in_scope)][order(-N)],
       out("data-processed", "qa_offense_codes"))
rm(v, cls); invisible(gc())

# ---- Scope: individual / LEO victims x in-scope offenses ----
vo <- off[in_scope == TRUE][victims[victim_type %in% c("I", "L")], on = "victim_key", nomatch = NULL]
victims_in_scope <- victims[victim_key %in% vo$victim_key]
message(nrow(victims_in_scope), " in-scope victims; ", nrow(vo), " victim-offense rows")

fwrite(victims_in_scope[rel_class %in% c("intimate_partner", "family")],
       file.path("data/derived", sprintf("victims_classified_%s.csv.gz", year)))

# Main count table. Unit = victim-offense.
fwrite(vo[, .(n_victim_offenses = .N),
          keyby = .(state_abbr, incident_year, incident_month, coverage_status,
                    ipv_family, rel_class, rel_code, offense_group, offense_code)],
       out("data-processed", "victim_offense_counts"))

# Demographics (no month, to keep the table small). Unit = victim-offense.
fwrite(vo[, .(n_victim_offenses = .N),
          keyby = .(state_abbr, coverage_status, ipv_family, rel_class, rel_code,
                    offense_group, victim_sex, victim_age_group)],
       out("data-processed", "victim_demographics"))

# Data-quality signal per state: share of in-scope victims whose relationship
# is unknown / not reported / victim-was-offender. High values here limit
# what any IPV/family number for that state can mean.
fwrite(victims_in_scope[, .(victims = .N,
                            pct_ipv = mean(rel_class == "intimate_partner"),
                            pct_family = mean(rel_class == "family"),
                            pct_unknown = mean(rel_class == "unknown"),
                            pct_not_reported = mean(rel_class == "not_reported"),
                            pct_victim_was_offender = mean(rel_class == "victim_was_offender")),
                        keyby = state_abbr],
       out("data-processed", "qa_state_relationship_quality"))

message("Done")
