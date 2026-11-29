# Intimate partner / family violence classification of NIBRS victim records.
#
# All definitional choices live in lookups/*.csv so they can be reviewed and
# changed without touching code:
#   lookups/relationship_codes.csv  relationship code -> rel_class + priority
#   lookups/offense_codes.csv       offense code -> offense_group + in_scope
#
# Units:
#   victim          one row per victim segment (ori + incident + victim seq)
#   victim-offense  one row per offense a victim is connected to. This matches
#                   the NIBRS counting rule for Crimes Against Persons (one
#                   offense per victim) and is the main count unit downstream.
#
# A victim can be related to up to 10 offenders. The victim's primary
# relationship is the one with the lowest `priority` (intimate partner first,
# then family, other known, victim-was-offender, stranger, unknown); ties go
# to the pair listed first.

library(data.table)

rel_class_levels <- c("intimate_partner", "family", "other_known",
                      "victim_was_offender", "stranger", "unknown", "not_reported")

load_lookups <- function(dir = "lookups") {
  list(
    relationship = fread(file.path(dir, "relationship_codes.csv"), na.strings = ""),
    offense      = fread(file.path(dir, "offense_codes.csv"), na.strings = "",
                         colClasses = c(code = "character"))
  )
}

add_victim_key <- function(v) {
  v[, victim_key := paste(ori, incident_number, victim_seq, sep = "_")]
}

# Long table of victim-offender relationship pairs; blank pairs dropped.
victim_relationships <- function(v, rel_lookup) {
  pair_cols <- grep("^rel_pair_", names(v), value = TRUE)
  long <- melt(v[, c("victim_key", pair_cols), with = FALSE],
               id.vars = "victim_key", variable.name = "pair_n",
               value.name = "pair", variable.factor = FALSE)
  long <- long[nzchar(pair)]
  long[, `:=`(pair_n       = as.integer(sub("rel_pair_", "", pair_n)),
              offender_num = substr(pair, 1, 2),
              rel_code     = substr(pair, 3, 4),
              pair         = NULL)]
  long[rel_lookup, on = c(rel_code = "code"),
       `:=`(rel_class = i.rel_class, priority = i.priority)]
  # Codes not in the lookup are kept visible for QA rather than dropped.
  long[is.na(rel_class), `:=`(rel_class = "unlisted_code", priority = 99L)]
  long[]
}

# One row per victim: primary relationship plus any-of flags.
summarise_victim_relationships <- function(rel_long) {
  setorder(rel_long, victim_key, priority, pair_n)
  rel_long[, .(rel_code         = rel_code[1],
               rel_class        = rel_class[1],
               n_related_offenders = .N,
               any_intimate_partner = any(rel_class == "intimate_partner"),
               any_family       = any(rel_class == "family"),
               any_vo           = any(rel_class == "victim_was_offender"),
               rel_codes_all    = paste(rel_code, collapse = " ")),
           by = victim_key]
}

# Long table of victim-offense links; blank slots dropped.
victim_offenses <- function(v, off_lookup) {
  off_cols <- grep("^offense_", names(v), value = TRUE)
  long <- melt(v[, c("victim_key", off_cols), with = FALSE],
               id.vars = "victim_key", variable.name = "offense_n",
               value.name = "offense_code", variable.factor = FALSE)
  long <- long[nzchar(offense_code)]
  long[, offense_n := as.integer(sub("offense_", "", offense_n))]
  long[off_lookup, on = c(offense_code = "code"),
       `:=`(offense_group = i.offense_group, crime_against = i.crime_against,
            in_scope = i.in_scope)]
  long[is.na(in_scope), `:=`(offense_group = "Unlisted", in_scope = FALSE)]
  long[]
}

age_group <- function(age_code) {
  age <- suppressWarnings(as.integer(age_code))
  age[age_code %in% c("NN", "NB", "BB")] <- 0L   # under 1 year
  age[age_code %in% c("00", "")] <- NA_integer_  # unknown
  g <- as.character(cut(age, breaks = c(-Inf, 11, 17, 24, 34, 49, 64, Inf),
                        labels = c("0-11", "12-17", "18-24", "25-34", "35-49", "50-64", "65+")))
  g[is.na(g)] <- "Unknown"
  g
}

# Victim-level table with classification attached.
classify_victims <- function(v, lookups) {
  add_victim_key(v)
  rel <- victim_relationships(v, lookups$relationship)
  rel_victim <- summarise_victim_relationships(rel)

  out <- v[, .(victim_key, state_code, ori, incident_number, victim_seq,
               incident_date = as.IDate(incident_date, format = "%Y%m%d"),
               victim_type, victim_age, victim_sex, victim_race,
               victim_ethnicity, n_offenses = rowSums(.SD != ""))
           , .SDcols = patterns("^offense_")]
  out[rel_victim, on = "victim_key",
      `:=`(rel_code = i.rel_code, rel_class = i.rel_class,
           n_related_offenders = i.n_related_offenders,
           any_intimate_partner = i.any_intimate_partner,
           any_family = i.any_family, any_vo = i.any_vo,
           rel_codes_all = i.rel_codes_all)]
  out[is.na(rel_class), `:=`(rel_class = "not_reported", n_related_offenders = 0L,
                             any_intimate_partner = FALSE, any_family = FALSE,
                             any_vo = FALSE)]
  out[, `:=`(ipv_family = fcase(rel_class == "intimate_partner", "Intimate partner",
                                rel_class == "family", "Family (non-intimate)",
                                default = "Other / unknown"),
             victim_age_group = age_group(victim_age),
             incident_year  = year(incident_date),
             incident_month = month(incident_date))]
  list(victims = out[], relationships = rel)
}


