classify_lines <- function(lines) {
  v <- read_segment(write_fixture(lines), "04")
  classify_victims(v, lookups)$victims[order(victim_seq)]
}

test_that("primary relationship follows priority, ties go to first pair", {
  x <- classify_lines(c(
    victim_line("001", pairs = c("01AQ", "02BG")),           # partner beats acquaintance
    victim_line("002", pairs = c("01PA", "02ST")),           # family beats stranger
    victim_line("003", pairs = c("01RU", "02VO")),           # VO beats unknown
    victim_line("004", pairs = c("01CH", "02SB")),           # tie -> first listed
    victim_line("005", offenses = "35A")                     # no relationship
  ))
  expect_equal(x$rel_code, c("BG", "PA", "VO", "CH", NA))
  expect_equal(x$rel_class, c("intimate_partner", "family", "victim_was_offender",
                              "family", "not_reported"))
  expect_equal(x$ipv_family, c("Intimate partner", "Family (non-intimate)",
                               "Other / unknown", "Family (non-intimate)", "Other / unknown"))
  expect_equal(x$n_related_offenders, c(2L, 2L, 2L, 2L, 0L))
  expect_true(x$any_family[2])
})

test_that("unknown relationship codes are surfaced, not dropped", {
  v <- read_segment(write_fixture(victim_line(pairs = "01ZZ")), "04")
  add_victim_key(v)
  rel <- victim_relationships(v, lookups$relationship)
  expect_equal(rel$rel_class, "unlisted_code")
})

test_that("offense links are expanded and scoped by the lookup", {
  v <- read_segment(write_fixture(victim_line(offenses = c("13A", "09C", "23H", "99Z"))), "04")
  add_victim_key(v)
  off <- victim_offenses(v, lookups$offense)
  expect_equal(off$offense_code, c("13A", "09C", "23H", "99Z"))
  expect_equal(off$in_scope, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(off$offense_group[4], "Unlisted")
})

test_that("age codes map to groups", {
  expect_equal(age_group(c("NN", "BB", "00", "", "17", "18", "99", "65")),
               c("0-11", "0-11", "Unknown", "Unknown", "12-17", "18-24", "65+", "65+"))
})

test_that("every lookup code is unique and classes are known", {
  expect_false(anyDuplicated(lookups$relationship$code) > 0)
  expect_false(anyDuplicated(lookups$offense$code) > 0)
  expect_true(all(lookups$relationship$rel_class %in% rel_class_levels))
})
