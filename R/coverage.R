# Agency reporting coverage from the batch header (BH) segment.
#
# BH has one row per agency in the UCR universe, including agencies that sent
# no NIBRS data that year (months_reported = 00, blank NIBRS flag). That makes
# it the denominator for coverage: share of agencies, and share of the
# population they serve, that actually reported.
#
# A month counts as "reported" if any of its three activity flags is Y
# (zero report, Group A/B submission, or window record). A zero report is a
# real report of no crime, so it counts.

library(data.table)

# UCR state abbreviations that differ from USPS. FS (federal agencies) has no
# USPS equivalent and is kept as-is.
ucr_to_usps <- c(NB = "NE", GM = "GU")

build_agency_table <- function(bh) {
  pop_cols <- grep("^current_pop_", names(bh), value = TRUE)
  act_cols <- grep("^activity_", names(bh), value = TRUE)

  a <- bh[, .(state_code, state_abbr, ori, agency_name = city_name,
              population_group, agency_indicator, core_city,
              covered_by_ori, agency_nibrs_flag,
              date_ori_nibrs = as.IDate(fifelse(nzchar(date_ori_nibrs), date_ori_nibrs, NA_character_),
                                        format = "%Y%m%d"),
              months_reported = as.integer(months_reported),
              master_file_year = as.integer(master_file_year))]
  a[, state_abbr_ucr := state_abbr]
  a[state_abbr %in% names(ucr_to_usps), state_abbr := ucr_to_usps[state_abbr]]
  a[, population := rowSums(bh[, lapply(.SD, as.numeric), .SDcols = pop_cols], na.rm = TRUE)]

  reported <- bh[, lapply(.SD, \(x) grepl("Y", x, fixed = TRUE)), .SDcols = act_cols]
  setnames(reported, sprintf("reported_m%02d", seq_along(act_cols)))
  a <- cbind(a, reported)
  a[, months_active := rowSums(.SD), .SDcols = patterns("^reported_m")]
  a[, coverage_status := fcase(months_reported >= 12L, "Full year (12 months)",
                               months_reported >= 1L,  "Partial year",
                               default = "No NIBRS data")]
  a[]
}

# State-level coverage: agencies and population, full-year vs any reporting.
state_coverage <- function(agency) {
  agency[, .(agencies_total       = .N,
             agencies_full_year   = sum(months_reported >= 12L),
             agencies_any         = sum(months_reported >= 1L),
             population_total     = sum(population),
             population_full_year = sum(population[months_reported >= 12L]),
             population_any       = sum(population[months_reported >= 1L])),
         by = .(state_abbr)][
    , `:=`(pct_pop_full_year = population_full_year / population_total,
           pct_pop_any       = population_any / population_total,
           pct_agencies_full_year = agencies_full_year / agencies_total)][order(state_abbr)]
}

# State x month: share of population served by agencies reporting that month.
state_month_coverage <- function(agency) {
  long <- melt(agency[, c("state_abbr", "ori", "population",
                          grep("^reported_m", names(agency), value = TRUE)), with = FALSE],
               id.vars = c("state_abbr", "ori", "population"),
               variable.name = "month", value.name = "reported", variable.factor = FALSE)
  long[, month := as.integer(sub("reported_m", "", month))]
  long[, .(agencies_reporting = sum(reported),
           population_reporting = sum(population[reported]),
           population_total = sum(population)),
       by = .(state_abbr, month)][
    , pct_pop_reporting := population_reporting / population_total][order(state_abbr, month)]
}
