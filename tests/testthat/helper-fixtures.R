root <- normalizePath(file.path("..", ".."))
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
lookups <- load_lookups(file.path(root, "lookups"))

# Build one fixed-width line from named field values using a layout.
make_line <- function(layout, ...) {
  vals <- list(...)
  width <- max(layout$end)
  chars <- rep(" ", width)
  for (nm in names(vals)) {
    row <- layout[layout$name == nm, ]
    stopifnot(nrow(row) == 1)
    v <- strsplit(formatC(vals[[nm]], width = -(row$end - row$start + 1)), "")[[1]]
    chars[row$start:row$end] <- v
  }
  paste(chars, collapse = "")
}

victim_line <- function(seq = "001", offenses = "13B", pairs = character(), ...) {
  off <- setNames(as.list(offenses), sprintf("offense_%02d", seq_along(offenses)))
  rel <- setNames(as.list(pairs), sprintf("rel_pair_%02d", seq_along(pairs)))
  do.call(make_line, c(list(layout_victim, segment = "04", state_code = "50",
                            ori = "XX0000100", incident_number = "INC000000001",
                            incident_date = "20250315", victim_seq = seq,
                            victim_type = "I", victim_age = "30", victim_sex = "F"),
                       off, rel, list(...)))
}

write_fixture <- function(lines) {
  path <- tempfile(fileext = ".txt")
  writeLines(lines, path)
  path
}
