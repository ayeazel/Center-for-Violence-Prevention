test_that("read_segment keeps only the requested segment and slices fields", {
  bh <- make_line(layout_bh, segment = "BH", state_code = "50", ori = "XX0000100",
                  city_name = "TESTVILLE", state_abbr = "XX", agency_nibrs_flag = "A",
                  current_pop_01 = "000012345", months_reported = "12",
                  master_file_year = "2025", activity_01 = "NYN")
  path <- write_fixture(c(bh, victim_line(pairs = "01SE"), "0250XX0000100 junk"))

  b <- read_segment(path, "BH")
  expect_equal(nrow(b), 1)
  expect_equal(b$city_name, "TESTVILLE")
  expect_equal(b$current_pop_01, "000012345")
  expect_equal(b$activity_01, "NYN")

  v <- read_segment(path, "04")
  expect_equal(nrow(v), 1)
  expect_equal(v$offense_01, "13B")
  expect_equal(v$rel_pair_01, "01SE")
  expect_equal(v$rel_pair_02, "")

  expect_equal(count_segments(path)$n_lines, c(1, 1, 1))
})

test_that("285-char federal BH records are realigned", {
  good <- make_line(layout_bh, segment = "BH", state_code = "98", ori = "XX0000100",
                    agency_nibrs_flag = "A", current_pop_01 = "000000000",
                    months_reported = "12", master_file_year = "2025")
  good <- formatC(good, width = -284)
  # extra blank after the flag (flag letter at 97)
  shifted_98 <- paste0(substr(good, 1, 97), " ", substr(good, 98, 284))
  # extra zero in the field-office zone (flag shifted to 98)
  zeros <- paste0(substr(good, 1, 88), "000000000", substr(good, 97, 284))
  b <- read_segment(write_fixture(c(shifted_98, zeros)), "BH")
  expect_equal(b$master_file_year, c("2025", "2025"))
  expect_equal(b$months_reported, c("12", "12"))
  expect_equal(b$agency_nibrs_flag, c("A", "A"))
})

test_that("layouts have no overlapping or zero-width fields", {
  for (l in nibrs_layouts) {
    expect_true(all(l$end >= l$start))
    o <- l[order(l$start), ]
    expect_true(all(head(o$end, -1) < tail(o$start, -1)))
  }
})

test_that("agency table sums county populations and counts active months", {
  bh <- make_line(layout_bh, segment = "BH", ori = "XX0000100", state_abbr = "XX",
                  current_pop_01 = "000001000", current_pop_02 = "000000500",
                  months_reported = "02", master_file_year = "2025",
                  activity_01 = "YNN", activity_02 = "NYN", activity_03 = "NNN")
  a <- build_agency_table(read_segment(write_fixture(bh), "BH"))
  expect_equal(a$population, 1500)
  expect_equal(a$months_active, 2)        # zero report counts as reporting
  expect_equal(a$coverage_status, "Partial year")
})
