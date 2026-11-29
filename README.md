# Center-for-Violence-Prevention
Setting up R Shiny dashboard

**Start here:** [`simple_dashboard/`](simple_dashboard/README.md) is a focused first dashboard: intimate partner violence by state in 2025, with a plain-language write-up. The larger pipeline below is earlier exploratory work.

## NIBRS intimate partner & family violence pipeline

The raw data isn't in git (`data/` is gitignored). To rebuild it, download the NIBRS master file for a year from the
[FBI Crime Data Explorer](https://cde.ucr.cjis.gov/) and unzip it to `data/nibrs-<year>.txt`.

```bash
Rscript scripts/01_parse_nibrs.R 2025          # stage 1: parse agencies (BH) + victims (04)
Rscript scripts/02_classify_ipv_family.R 2025  # stage 2: classify + aggregate
Rscript -e 'testthat::test_dir("tests/testthat")'
quarto render review/stage1-2-review.qmd       # review report
```

Run the draft dashboard (after both stages):

```r
shiny::runApp("ipv_dashboard")
```

`ipv_dashboard/DESIGN.md` explains what each control and chart is for, and the app shows it on its About tab. The original `App.R` is a separate starter app.

| Path | What |
|---|---|
| `ipv_dashboard/` | Draft Shiny dashboard (`app.R`) and its design notes (`DESIGN.md`) |
| `R/nibrs_layouts.R` | Fixed-width positions (from `data/help/NIBRS Record Description.pdf`) |
| `R/read_nibrs.R` | Streams one segment type out of the raw file (awk → data.table) |
| `R/coverage.R` | Agency and population reporting coverage from BH records |
| `R/classify.R` | Victim relationship classification and offense scoping |
| `lookups/*.csv` | **All definitional choices**: which relationship codes count as IPV or family, and which offenses are in scope |
| `data-processed/` | Small aggregate tables the dashboard reads |
| `data/derived/` | Row-level intermediates (gitignored) |
