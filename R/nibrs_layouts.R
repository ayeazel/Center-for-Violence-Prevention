# Fixed-width layouts for the NIBRS flat-file yearly master.
#
# Source: "NIBRS Flatfile Yearly Master Record Descriptions" (data/help/,
# 12/18/95), Section 6 condensed layouts, checked against the 2025 master file.
# Positions are 1-based and inclusive, as printed in that document.
#
# Repeating groups (offense codes, relationship pairs, monthly activity
# indicators, county populations) are expanded into numbered columns here so
# that the reader stays a simple start/end slicer.

layout_tbl <- function(...) {
  x <- rbind(...)
  data.frame(name  = x[, 1],
             start = as.integer(x[, 2]),
             end   = as.integer(x[, 3]),
             stringsAsFactors = FALSE)
}

repeat_field <- function(prefix, first_start, width, times) {
  starts <- first_start + width * (seq_len(times) - 1L)
  cbind(sprintf("%s_%02d", prefix, seq_len(times)), starts, starts + width - 1L)
}

# Level "BH" -- batch header. One per agency (ORI) in the UCR universe,
# including agencies that did not submit NIBRS data that year.
layout_bh <- layout_tbl(
  c("segment",            1,   2),
  c("state_code",         3,   4),
  c("ori",                5,  13),
  c("date_ori_added",    26,  33),
  c("date_ori_nibrs",    34,  41),
  c("city_name",         42,  71),
  c("state_abbr",        72,  73),
  c("population_group",  74,  75),
  c("country_division",  76,  76),
  c("country_region",    77,  77),
  c("agency_indicator",  78,  78),
  c("core_city",         79,  79),
  c("covered_by_ori",    80,  88),
  c("fbi_field_office",  89,  92),
  c("judicial_district", 93,  96),
  c("agency_nibrs_flag", 97,  97),
  c("agency_inactive_date", 98, 105),
  # Five county slots, 24 chars each: current pop (9), UCR county (3),
  # MSA (3), last pop (9). Only current population is needed.
  cbind(sprintf("current_pop_%02d", 1:5), 106 + 24 * (0:4), 114 + 24 * (0:4)),
  c("ind_01_06_12",     226, 227),
  c("months_reported",  228, 229),
  c("master_file_year", 230, 233),
  # 12 months x 3 flags: zero report / Group A-or-B submitted / window record.
  repeat_field("activity", 234, 3, 12)
)

# Level "04" -- victim. One per victim per incident.
layout_victim <- layout_tbl(
  c("segment",          1,   2),
  c("state_code",       3,   4),
  c("ori",              5,  13),
  c("incident_number", 14,  25),
  c("incident_date",   26,  33),
  c("victim_seq",      34,  36),
  repeat_field("offense", 37, 3, 10),        # victim connected to UCR offense(s)
  c("victim_type",     67,  67),
  c("victim_age",      68,  69),
  c("victim_sex",      70,  70),
  c("victim_race",     71,  71),
  c("victim_ethnicity", 72, 72),
  c("victim_resident", 73,  73),
  c("circumstance_01", 74,  75),
  c("circumstance_02", 76,  77),
  c("injury",          79,  83),
  # 10 pairs of (offender number 2 chars, relationship code 2 chars).
  repeat_field("rel_pair", 84, 4, 10)
)

nibrs_layouts <- list(BH = layout_bh, `04` = layout_victim)

# awk statements run on each matching line before slicing, to repair known
# record-length defects.
#
# BH, 2025 file: 94 federal-agency headers (state code 98) are 285 chars,
# not 284. Everything from position 106 on (population, months reported,
# master file year, activity flags) is shifted one place right. The stray
# character sits in the 89-106 region. If position 97 holds the NIBRS flag
# letter, the extra character is at 98 (a blank ahead of the inactive date);
# otherwise the 89-96 field-office/judicial-district zeros run 9 wide and
# the extra character is at 89.
nibrs_fixups <- list(
  BH = paste(
    'if (length($0) == 285) {',
    '  if (substr($0, 97, 1) ~ /[A-Z]/) $0 = substr($0, 1, 97) substr($0, 99);',
    '  else $0 = substr($0, 1, 88) substr($0, 90);',
    '}')
)
