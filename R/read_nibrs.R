# Read one segment type out of the NIBRS master file.
#
# The 2025 master file is ~5.9 GB of mixed segment types, so it is never
# loaded whole. awk streams the file once, keeps only lines for `segment`,
# slices the fixed-width fields and emits pipe-delimited rows that
# data.table::fread reads straight from the pipe. All columns come back as
# trimmed character; typing happens in the build scripts.

library(data.table)

awk_program <- function(segment, layout, fixup = "") {
  slices <- sprintf("substr($0,%d,%d)", layout$start, layout$end - layout$start + 1L)
  sprintf("substr($0,1,2)==\"%s\" { %s print %s }", segment, fixup,
          paste(slices, collapse = " \"|\" "))
}

read_segment <- function(path, segment, layout = nibrs_layouts[[segment]],
                         fixup = nibrs_fixups[[segment]]) {
  stopifnot(file.exists(path), !is.null(layout))
  if (is.null(fixup)) fixup <- ""
  cmd <- sprintf("LC_ALL=C awk %s %s",
                 shQuote(awk_program(segment, layout, fixup)), shQuote(path))
  dt <- fread(cmd = cmd, sep = "|", header = FALSE, quote = "",
              colClasses = "character", strip.white = TRUE,
              na.strings = NULL, col.names = layout$name)
  # fread can't tell an all-blank trailing column from a missing one; make sure
  # every layout column exists.
  stopifnot(identical(names(dt), layout$name))
  dt[]
}

# Count lines per segment type in one pass (QA: compare against parsed rows).
count_segments <- function(path) {
  cmd <- sprintf("LC_ALL=C awk '{ n[substr($0,1,2)]++ } END { for (s in n) print s \"|\" n[s] }' %s",
                 shQuote(path))
  fread(cmd = cmd, sep = "|", header = FALSE, col.names = c("segment", "n_lines"),
        colClasses = c("character", "numeric"))[order(segment)]
}
