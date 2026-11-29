# Stage 1: parse the NIBRS master file into tidy tables.
#
# Usage (from the repo root):
#   Rscript scripts/01_parse_nibrs.R            # 2025, data/nibrs-2025.txt
#   Rscript scripts/01_parse_nibrs.R 2024       # data/nibrs-2024.txt
#
# Reads:  data/nibrs-<year>.txt (raw, gitignored)
# Writes: data/derived/victims_raw_<year>.csv.gz       (row-level, gitignored)
#         data-processed/agency_<year>.csv              (one row per ORI)
#         data-processed/state_coverage_<year>.csv
#         data-processed/state_month_coverage_<year>.csv
#         data-processed/qa_segment_counts_<year>.csv
#
# Takes a few minutes: three streaming passes over the raw file.

suppressPackageStartupMessages(library(data.table))
source("R/nibrs_layouts.R")
source("R/read_nibrs.R")
source("R/coverage.R")

year <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(year)) year <- "2025"
raw_path <- file.path("data", sprintf("nibrs-%s.txt", year))
dir.create("data/derived", showWarnings = FALSE, recursive = TRUE)
dir.create("data-processed", showWarnings = FALSE)
out <- function(dir, name) file.path(dir, sprintf("%s_%s.csv", name, year))

t0 <- Sys.time()
msg <- function(...) message(sprintf("[%5.1f min] ", as.numeric(Sys.time() - t0, units = "mins")), ...)

msg("Counting segments in ", raw_path)
seg_counts <- count_segments(raw_path)
fwrite(seg_counts, out("data-processed", "qa_segment_counts"))
print(seg_counts)

msg("Parsing BH (batch header / agency) segment")
bh <- read_segment(raw_path, "BH")
stopifnot(nrow(bh) == seg_counts[segment == "BH", n_lines],
          uniqueN(bh$ori) == nrow(bh),
          all(bh$master_file_year == year))
agency <- build_agency_table(bh)
fwrite(agency, out("data-processed", "agency"))
fwrite(state_coverage(agency), out("data-processed", "state_coverage"))
fwrite(state_month_coverage(agency), out("data-processed", "state_month_coverage"))
msg(nrow(agency), " agencies; ", agency[months_reported >= 1, .N], " reported at least one month")

msg("Parsing 04 (victim) segment")
victims <- read_segment(raw_path, "04")
stopifnot(nrow(victims) == seg_counts[segment == "04", n_lines])
fwrite(victims, file.path("data/derived", sprintf("victims_raw_%s.csv.gz", year)))
msg(nrow(victims), " victim records written")

msg("Done")
