# NIBRS 2025 intimate partner & family violence dashboard (draft).
#
# Run from the repo root:  shiny::runApp("ipv_dashboard")
#
# Reads only the aggregate tables in data-processed/ (built by
# scripts/01_parse_nibrs.R and scripts/02_classify_ipv_family.R) and the
# definitions in lookups/. Why each control and chart exists is documented in
# ipv_dashboard/DESIGN.md, which is also shown on the "About" tab. Comments
# tagged [D#] below point at the matching entry in that file.

library(shiny)
library(bslib)
library(data.table)
library(plotly)
library(DT)

# ---- Data -------------------------------------------------------------------

root <- if (dir.exists("data-processed")) "." else ".."
yr <- 2025
dp <- function(name, ...) fread(file.path(root, "data-processed", sprintf("%s_%s.csv", name, yr)), ...)

vo        <- dp("victim_offense_counts")
demo      <- dp("victim_demographics")
st_cov    <- dp("state_coverage")[population_total > 0]           # drops federal (FS)
month_cov <- dp("state_month_coverage")[population_total > 0]
agency    <- dp("agency", select = c("state_abbr", "ori", "agency_name", "population",
                                     "months_reported", "coverage_status", "agency_nibrs_flag"))
qa_state  <- dp("qa_state_relationship_quality")
rel_lk    <- fread(file.path(root, "lookups", "relationship_codes.csv"))

# Victims with no relationship reported get a pseudo-code so they can be
# selected like any other relationship.
vo[is.na(rel_code) | rel_code == "", rel_code := "NR"]
demo[is.na(rel_code) | rel_code == "", rel_code := "NR"]
rel_lk <- rbind(rel_lk[code %in% unique(vo$rel_code)],
                data.table(code = "NR", label = "Relationship not reported",
                           rel_class = "not_reported", priority = 7L),
                fill = TRUE)

full_year <- "Full year (12 months)"
states <- sort(intersect(st_cov$state_abbr, unique(vo$state_abbr)))

class_labels <- c(intimate_partner = "Intimate partner", family = "Family (non-intimate)",
                  other_known = "Other known", victim_was_offender = "Victim was offender",
                  stranger = "Stranger", unknown = "Unknown", not_reported = "Not reported")
class_colors <- c("Intimate partner" = "#c44536", "Family (non-intimate)" = "#e9a03b",
                  "Other known" = "#6a994e", "Victim was offender" = "#8e7cc3",
                  "Stranger" = "#457b9d", "Unknown" = "#9e9e9e", "Not reported" = "#cfcfcf")
rel_lk[, class_label := class_labels[rel_class]]
rel_lk[, choice_label := sprintf("%s: %s", code, sub("^Victim (was|is) ", "", label))]
code_class <- setNames(rel_lk$class_label, rel_lk$code)

# Grouped choices for the relationship picker [D2].
rel_choices <- lapply(split(rel_lk, factor(rel_lk$class_label, levels = class_labels)),
                      \(d) setNames(d$code, d$choice_label))
rel_choices <- rel_choices[lengths(rel_choices) > 0]

# Draft definitions from lookups/relationship_codes.csv [D1].
presets <- list(
  ipv        = rel_lk[rel_class == "intimate_partner", code],
  family     = rel_lk[rel_class == "family", code],
  ipv_family = rel_lk[rel_class %in% c("intimate_partner", "family"), code],
  all        = rel_lk$code
)

offense_groups <- c("Simple assault", "Aggravated assault", "Intimidation", "Sex offense",
                    "Homicide", "Kidnapping", "Robbery", "Human trafficking")
offense_groups <- intersect(offense_groups, unique(vo$offense_group))

measure_labels <- c(rate = "Rate per 100,000 covered population",
                    count = "Victim–offenses (count)",
                    share = "Share of all in-scope victim–offenses")

fmt_n   <- function(x) format(round(x), big.mark = ",", trim = TRUE)
fmt_pct <- function(x, d = 0) sprintf(paste0("%.", d, "f%%"), 100 * x)
fmt_measure <- function(x, m) switch(m, rate = sprintf("%.1f", x), count = fmt_n(x), share = fmt_pct(x, 1))

# ---- UI ---------------------------------------------------------------------

controls <- sidebar(
  width = 320,
  # [D1] One-click starting points that match the draft definitions.
  radioButtons("preset", "Relationship definition",
               choices = c("Intimate partner (draft)" = "ipv", "Family, non-intimate (draft)" = "family",
                           "Intimate partner + family" = "ipv_family", "All relationships" = "all",
                           "Custom" = "custom"),
               selected = "ipv_family"),
  # [D2] Code-level control to test the open definitional questions (CF, CO, VO).
  selectizeInput("rel_codes", "Relationship codes included", choices = rel_choices,
                 selected = presets$ipv_family, multiple = TRUE,
                 options = list(plugins = list("remove_button"))),
  # [D3] Offense scope (robbery, negligent manslaughter, etc. are open decisions).
  checkboxGroupInput("offenses", "Offense types", choices = offense_groups, selected = offense_groups),
  # [D4] Partial-year agencies undercount; full-year only is the comparable default.
  radioButtons("agencies", "Agencies included",
               choices = c("Full-year reporters only" = "full", "All agencies that reported" = "any"),
               selected = "full"),
  # [D5] Counts, rates and shares answer different questions.
  radioButtons("measure", "Measure", choices = setNames(names(measure_labels), measure_labels),
               selected = "rate"),
  # [D6] Interpretability threshold (placeholder 50%, open decision).
  sliderInput("threshold", "Minimum population coverage to interpret a state",
              min = 0, max = 100, value = 50, step = 5, post = "%"),
  # [D7] Grey out or remove states below the threshold.
  input_switch("hide_low", "Hide states below the threshold", value = FALSE),
  div(class = "small text-muted",
      "NIBRS 2025 only. Counts describe reporting agencies, not all residents.")
)

ui <- page_navbar(
  title = "NIBRS 2025 · IPV & family violence (draft)",
  window_title = "NIBRS 2025: Intimate partner & family violence (draft)",
  theme = bs_theme(version = 5, primary = "#2a6f97", "navbar-bg" = "#1d3557"),
  sidebar = controls,
  fillable = FALSE,

  # [D8] Overview: headline numbers always paired with coverage.
  nav_panel("Overview",
    layout_columns(
      fill = FALSE, col_widths = c(3, 3, 3, 3),
      value_box("Selected victim–offenses", textOutput("vb_count"), theme = "primary"),
      value_box("Share of in-scope victim–offenses", textOutput("vb_share"), theme = "secondary"),
      value_box("Population covered", textOutput("vb_cov"), theme = "info"),
      value_box("States below coverage threshold", textOutput("vb_low"), theme = "warning")
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Selected victim–offenses by relationship"),       # [D9]
           plotlyOutput("p_rel_codes", height = "420px")),
      card(card_header("Relationship mix within each offense type"),       # [D10]
           plotlyOutput("p_offense_mix", height = "420px"))
    )
  ),

  # [D11] State comparison with coverage on every mark.
  nav_panel("States",
    card(class = "border-warning",
         card_body("Coverage-adjusted rates still mix real differences with differences in reporting ",
                   "practice (e.g. how often agencies record 'relationship unknown' or 'victim was offender'). ",
                   "Check the Data quality tab before ranking states.")),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Map"), plotlyOutput("p_map", height = "460px")),
      card(card_header(div(class = "d-flex justify-content-between align-items-center",
                           "Ranking",
                           # [D12] Sorting by coverage makes coverage-driven ranks visible.
                           selectInput("sort_by", NULL, width = "200px",
                                       choices = c("Sort by measure" = "measure",
                                                   "Sort by coverage" = "coverage",
                                                   "Sort alphabetically" = "alpha")))),
           plotlyOutput("p_rank", height = "900px"))
    )
  ),

  # [D13] Breakdowns by offense, sex and age, with a state drill-down.
  nav_panel("Breakdowns",
    layout_columns(
      fill = FALSE, col_widths = c(4, 4, 4),
      selectInput("bd_state", "State", choices = c("All states" = "ALL", states)),
      selectInput("bd_by", "Break down by",
                  choices = c("Offense type" = "offense_group", "Victim sex" = "victim_sex",
                              "Victim age group" = "victim_age_group")),
      radioButtons("bd_scale", "Show as", inline = TRUE,
                   choices = c("Percent within relationship" = "pct", "Count" = "count"))
    ),
    card(card_header(textOutput("bd_title")), plotlyOutput("p_breakdown", height = "520px"))
  ),

  # [D14] Months within 2025, with the monthly coverage underneath.
  nav_panel("Months (2025)",
    layout_columns(
      fill = FALSE, col_widths = c(6, 6),
      selectizeInput("m_states", "Compare up to 5 states (empty = national)", choices = states,
                     multiple = TRUE, options = list(maxItems = 5)),
      sliderInput("m_range", "Months", min = 1, max = 12, value = c(1, 12), step = 1, ticks = FALSE)
    ),
    card(card_header("Monthly rate per 100,000 covered population, with the population coverage that month"),
         plotlyOutput("p_months", height = "560px"),
         card_footer("One year only: month-to-month movement is mostly seasonality and noise, ",
                     "not a trend. Multi-year trends come in stage 4."))
  ),

  # [D15] Who is and isn't reporting.
  nav_panel("Coverage",
    layout_columns(
      col_widths = c(5, 7),
      card(card_header("Population covered by state"), plotlyOutput("p_cov", height = "900px")),
      card(card_header("Agencies"),
           layout_columns(
             fill = FALSE, col_widths = c(6, 6),
             selectInput("cov_state", "State", choices = c("All states" = "ALL", states)),
             checkboxGroupInput("cov_status", "Reporting status", inline = TRUE,
                                choices = c("No NIBRS data", "Partial year", full_year),
                                selected = c("No NIBRS data", "Partial year"))
           ),
           DTOutput("t_agency"))
    )
  ),

  # [D16] Relationship data quality as a second source of artifacts.
  nav_panel("Data quality",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Unknown / missing relationship vs. intimate partner share"),
           plotlyOutput("p_quality", height = "480px"),
           card_footer("If states with more missing relationships show less IPV, part of the ",
                       "state-to-state difference is recording, not violence.")),
      card(card_header("Relationship recording by state"), DTOutput("t_quality"))
    )
  ),

  nav_panel("About", card(card_body(uiOutput("about"))))
)

# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {

  # Keep the preset radio and the code picker in sync [D1, D2].
  observeEvent(input$preset, {
    if (input$preset != "custom") {
      freezeReactiveValue(input, "rel_codes")
      updateSelectizeInput(session, "rel_codes", selected = presets[[input$preset]])
    }
  }, ignoreInit = TRUE)
  observeEvent(input$rel_codes, {
    match <- names(Filter(\(p) setequal(p, input$rel_codes), presets))
    target <- if (length(match)) match[1] else "custom"
    if (target != input$preset) {
      freezeReactiveValue(input, "preset")
      updateRadioButtons(session, "preset", selected = target)
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  codes <- reactive(input$rel_codes %||% character())

  # In-scope rows for the chosen offenses and agency set (all relationships).
  scoped <- reactive({
    d <- vo[offense_group %in% input$offenses]
    if (input$agencies == "full") d <- d[coverage_status == full_year]
    d
  })
  selected <- reactive(scoped()[rel_code %in% codes()])

  coverage <- reactive({
    p <- if (input$agencies == "full") "population_full_year" else "population_any"
    st_cov[, .(state_abbr, population_total, pop_covered = get(p),
               pct_covered = get(p) / population_total)][
      , meets := pct_covered >= input$threshold / 100]
  })

  state_tbl <- reactive({
    n_sel <- selected()[, .(n = sum(n_victim_offenses)), by = state_abbr]
    n_all <- scoped()[, .(n_scope = sum(n_victim_offenses)), by = state_abbr]
    d <- Reduce(\(a, b) merge(a, b, by = "state_abbr", all.x = TRUE), list(coverage(), n_sel, n_all))
    d[is.na(n), n := 0][is.na(n_scope), n_scope := 0]
    d[, value := switch(input$measure,
                        rate  = fifelse(pop_covered > 0, 1e5 * n / pop_covered, NA_real_),
                        count = n,
                        share = fifelse(n_scope > 0, n / n_scope, NA_real_))]
    d[, label := fmt_measure(value, input$measure), by = state_abbr]
    d[]
  })

  # ---- Overview ----
  output$vb_count <- renderText(fmt_n(sum(selected()$n_victim_offenses)))
  output$vb_share <- renderText({
    tot <- sum(scoped()$n_victim_offenses)
    if (tot == 0) "–" else fmt_pct(sum(selected()$n_victim_offenses) / tot, 1)
  })
  output$vb_cov <- renderText(fmt_pct(coverage()[, sum(pop_covered) / sum(population_total)], 1))
  output$vb_low <- renderText(sprintf("%d of %d", coverage()[meets == FALSE, .N], nrow(coverage())))

  output$p_rel_codes <- renderPlotly({
    d <- selected()[, .(n = sum(n_victim_offenses)), by = rel_code]
    validate(need(nrow(d) > 0, "No victim–offenses match the current filters."))
    d[rel_lk, on = c(rel_code = "code"), `:=`(lab = i.choice_label, cls = i.class_label)]
    d <- d[order(n)]
    plot_ly(d, x = ~n, y = ~factor(lab, levels = lab), color = ~cls, colors = class_colors,
            type = "bar", orientation = "h",
            hovertemplate = "%{y}<br>%{x:,} victim–offenses<extra></extra>") |>
      layout(xaxis = list(title = "Victim–offenses"), yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.15))
  })

  output$p_offense_mix <- renderPlotly({
    d <- scoped()[, .(n = sum(n_victim_offenses)), by = .(offense_group, rel_code)]
    validate(need(nrow(d) > 0, "No offenses selected."))
    d[, cls := fifelse(rel_code %in% codes(), code_class[rel_code], "Not selected")]
    d <- d[, .(n = sum(n)), by = .(offense_group, cls)][, share := n / sum(n), by = offense_group]
    plot_ly(d, x = ~share, y = ~offense_group, color = ~cls,
            colors = c(class_colors, "Not selected" = "#ececec"), type = "bar", orientation = "h",
            customdata = ~n,
            hovertemplate = "%{y}: %{x:.1%} (%{customdata:,})<extra></extra>") |>
      layout(barmode = "stack", xaxis = list(title = "Share of victim–offenses", tickformat = ".0%"),
             yaxis = list(title = ""), legend = list(orientation = "h", y = -0.15))
  })

  # ---- States ----
  visible_states <- reactive({
    d <- state_tbl()
    if (isTRUE(input$hide_low)) d <- d[meets == TRUE]
    d
  })

  output$p_map <- renderPlotly({
    d <- visible_states()
    hover <- ~sprintf("%s<br>%s: %s<br>Coverage: %s", state_abbr, measure_labels[input$measure], # nolint: line_length_linter.
                      label, fmt_pct(pct_covered))
    g <- list(scope = "usa", projection = list(type = "albers usa"), showlakes = FALSE)
    p <- plot_geo(locationmode = "USA-states") |>
      add_trace(data = d[meets == TRUE], type = "choropleth", locations = ~state_abbr, z = ~value,
                colorscale = "Reds", text = hover, hoverinfo = "text",
                colorbar = list(title = list(text = c(rate = "Per 100k", count = "Count",
                                                      share = "Share")[input$measure]),
                                orientation = "h", x = 0.5, xanchor = "center", y = -0.02,
                                len = 0.6, thickness = 12,
                                tickformat = if (input$measure == "share") ".0%" else ""),
                marker = list(line = list(color = "white", width = 0.5)))
    if (d[meets == FALSE, .N] > 0)
      p <- p |> add_trace(data = d[meets == FALSE], type = "choropleth", locations = ~state_abbr,
                          z = 1, colorscale = list(c(0, "#d0d0d0"), c(1, "#d0d0d0")),
                          showscale = FALSE, text = hover, hoverinfo = "text",
                          marker = list(line = list(color = "white", width = 0.5)))
    p |> layout(geo = g, margin = list(l = 0, r = 0, t = 10, b = 10), annotations = list(list(
      x = 0, y = 1, xref = "paper", yref = "paper", showarrow = FALSE, xanchor = "left",
      text = sprintf("Grey: below %d%% population coverage", input$threshold))))
  })

  output$p_rank <- renderPlotly({
    d <- visible_states()[!is.na(value)]
    validate(need(nrow(d) > 0, "No states to show."))
    ord <- switch(input$sort_by,
                  measure  = d[order(value), state_abbr],
                  coverage = d[order(pct_covered), state_abbr],
                  alpha    = rev(sort(d$state_abbr)))
    d[, state_abbr := factor(state_abbr, levels = ord)]
    d[, status := fifelse(meets, "Meets coverage threshold", "Below threshold")]
    plot_ly(d, x = ~value, y = ~state_abbr, color = ~status, type = "bar", orientation = "h",
            colors = c("Meets coverage threshold" = "#c44536", "Below threshold" = "#c8c8c8"),
            text = ~sprintf("%s: %s<br>Coverage %s", state_abbr, label, fmt_pct(pct_covered)),
            hoverinfo = "text", textposition = "none") |>
      layout(xaxis = list(title = measure_labels[input$measure],
                          tickformat = if (input$measure == "share") ".0%" else ""),
             yaxis = list(title = "", tickfont = list(size = 10)),
             legend = list(orientation = "h", y = 1.02))
  })

  # ---- Breakdowns ----
  output$bd_title <- renderText({
    sprintf("Selected relationships by %s, %s",
            c(offense_group = "offense type", victim_sex = "victim sex",
              victim_age_group = "victim age group")[input$bd_by],
            if (input$bd_state == "ALL") "all states" else input$bd_state)
  })

  output$p_breakdown <- renderPlotly({
    d <- demo[offense_group %in% input$offenses & rel_code %in% codes()]
    if (input$agencies == "full") d <- d[coverage_status == full_year]
    if (input$bd_state != "ALL") d <- d[state_abbr == input$bd_state]
    validate(need(nrow(d) > 0, "No victim–offenses match the current filters."))
    by <- input$bd_by
    d <- d[, .(n = sum(n_victim_offenses)), by = c("rel_code", by)]
    setnames(d, by, "grp")
    if (by == "victim_sex") d[, grp := c(F = "Female", M = "Male", U = "Unknown")[grp]]
    d[, share := n / sum(n), by = rel_code]
    d[rel_lk, on = c(rel_code = "code"), lab := i.choice_label]
    ord <- d[, .(t = sum(n)), by = lab][order(t), lab]
    d[, lab := factor(lab, levels = ord)]
    x <- if (input$bd_scale == "pct") ~share else ~n
    plot_ly(d, x = x, y = ~lab, color = ~grp, type = "bar", orientation = "h",
            customdata = ~n,
            hovertemplate = "%{y}<br>%{fullData.name}: %{customdata:,}<extra></extra>") |>
      layout(barmode = "stack", yaxis = list(title = ""),
             xaxis = list(title = if (input$bd_scale == "pct") "Percent within relationship" else "Victim–offenses",
                          tickformat = if (input$bd_scale == "pct") ".0%" else ""),
             legend = list(orientation = "h", y = -0.12))
  })

  # ---- Months ----
  output$p_months <- renderPlotly({
    sts <- input$m_states
    d <- selected()
    mc <- copy(month_cov)
    if (input$agencies == "full") {
      # Full-year agencies cover the same population every month.
      mc <- st_cov[, .(state_abbr, pop = population_full_year, population_total)][
        CJ(state_abbr = state_abbr, month = 1:12, unique = TRUE), on = "state_abbr"]
    } else {
      mc[, pop := population_reporting]
    }
    grp <- if (length(sts)) "state_abbr" else NULL
    if (length(sts)) { d <- d[state_abbr %in% sts]; mc <- mc[state_abbr %in% sts] }
    n <- d[, .(n = sum(n_victim_offenses)), by = c(grp, "incident_month")]
    den <- mc[, .(pop = sum(pop), population_total = sum(population_total)), by = c(grp, "month")]
    m <- merge(den, n, by.x = c(grp, "month"), by.y = c(grp, "incident_month"), all.x = TRUE)
    m[is.na(n), n := 0]
    m[, `:=`(rate = fifelse(pop > 0, 1e5 * n / pop, NA_real_), cov = pop / population_total)]
    m <- m[month >= input$m_range[1] & month <= input$m_range[2]]
    m[, who := if (length(sts)) state_abbr else "National"]
    m[, low := cov < input$threshold / 100]
    validate(need(nrow(m) > 0, "No data for the current filters."))

    top <- plot_ly(m, x = ~month, y = ~rate, color = ~who, type = "scatter", mode = "lines+markers",
                   legendgroup = ~who,
                   text = ~sprintf("%s, month %d<br>%.1f per 100k<br>%s victim–offenses<br>Coverage %s",
                                   who, month, rate, fmt_n(n), fmt_pct(cov)),
                   hoverinfo = "text",
                   marker = list(symbol = ~ifelse(low, "circle-open", "circle"), size = 8))
    bottom <- plot_ly(m, x = ~month, y = ~cov, color = ~who, type = "bar", legendgroup = ~who,
                      showlegend = FALSE,
                      hovertemplate = "Month %{x}: %{y:.0%} covered<extra></extra>")
    subplot(top, bottom, nrows = 2, heights = c(0.7, 0.3), shareX = TRUE, titleY = TRUE) |>
      layout(yaxis = list(title = "Rate per 100k", rangemode = "tozero"),
             yaxis2 = list(title = "Coverage", tickformat = ".0%", range = c(0, 1)),
             xaxis = list(title = "", dtick = 1),
             xaxis2 = list(title = "Month of 2025", dtick = 1),
             shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, yref = "y2",
                                y0 = input$threshold / 100, y1 = input$threshold / 100,
                                line = list(dash = "dash", color = "#666"))),
             legend = list(orientation = "h", y = 1.08))
  })

  # ---- Coverage ----
  output$p_cov <- renderPlotly({
    d <- st_cov[, .(state_abbr, full = pct_pop_full_year, partial = pct_pop_any - pct_pop_full_year)]
    d[, state_abbr := factor(state_abbr, levels = d[order(full), state_abbr])]
    plot_ly(d, y = ~state_abbr, x = ~full, type = "bar", orientation = "h", name = "Full year",
            marker = list(color = "#2a6f97"),
            hovertemplate = "%{y}: %{x:.0%} full year<extra></extra>") |>
      add_trace(x = ~partial, name = "Partial year", marker = list(color = "#a9d6e5"),
                hovertemplate = "%{y}: +%{x:.0%} partial year<extra></extra>") |>
      layout(barmode = "stack",
             xaxis = list(title = "Share of agency-served population", tickformat = ".0%", range = c(0, 1)),
             yaxis = list(title = "", tickfont = list(size = 10)),
             shapes = list(list(type = "line", x0 = input$threshold / 100, x1 = input$threshold / 100,
                                yref = "paper", y0 = 0, y1 = 1,
                                line = list(dash = "dash", color = "#c44536"))),
             legend = list(orientation = "h", y = 1.02))
  })

  output$t_agency <- renderDT({
    d <- agency[coverage_status %in% input$cov_status]
    if (input$cov_state != "ALL") d <- d[state_abbr == input$cov_state]
    d <- d[order(-population), .(State = state_abbr, Agency = agency_name, ORI = ori,
                                 Population = population, `Months reported` = months_reported,
                                 Status = coverage_status)]
    datatable(d, rownames = FALSE, filter = "top",
              options = list(pageLength = 15, scrollX = TRUE)) |>
      formatRound("Population", digits = 0)
  })

  # ---- Data quality ----
  quality <- reactive({
    q <- merge(qa_state, coverage()[, .(state_abbr, pct_covered, meets)], by = "state_abbr")
    q[, missing := pct_unknown + pct_not_reported]
    q
  })

  output$p_quality <- renderPlotly({
    q <- quality()
    plot_ly(q, x = ~missing, y = ~pct_ipv, type = "scatter", mode = "markers+text",
            text = ~state_abbr, textposition = "top center", textfont = list(size = 9),
            color = ~ifelse(meets, "Meets coverage threshold", "Below threshold"),
            colors = c("Meets coverage threshold" = "#c44536", "Below threshold" = "#b0b0b0"),
            hovertext = ~sprintf("%s<br>Unknown/missing: %s<br>Intimate partner: %s<br>Coverage: %s",
                                 state_abbr, fmt_pct(missing), fmt_pct(pct_ipv), fmt_pct(pct_covered)),
            hoverinfo = "text", marker = list(size = 9)) |>
      layout(xaxis = list(title = "Share of in-scope victims: relationship unknown or not reported",
                          tickformat = ".0%"),
             yaxis = list(title = "Share of in-scope victims: intimate partner", tickformat = ".0%"),
             legend = list(orientation = "h", y = -0.2))
  })

  output$t_quality <- renderDT({
    q <- quality()[order(-missing), .(State = state_abbr, Victims = victims,
                                      `Intimate partner` = pct_ipv, Family = pct_family,
                                      Unknown = pct_unknown, `Not reported` = pct_not_reported,
                                      `Victim was offender` = pct_victim_was_offender)]
    datatable(q, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) |>
      formatRound("Victims", digits = 0) |>
      formatPercentage(c("Intimate partner", "Family", "Unknown", "Not reported",
                         "Victim was offender"), digits = 1) |>
      formatStyle(c("Unknown", "Not reported"),
                  background = styleColorBar(c(0, 1), "#f4d6d2"),
                  backgroundSize = "98% 70%", backgroundRepeat = "no-repeat",
                  backgroundPosition = "center")
  })

  # ---- About ----
  output$about <- renderUI({
    md <- readLines(file.path(root, "ipv_dashboard", "DESIGN.md"), warn = FALSE)
    HTML(commonmark::markdown_html(paste(md, collapse = "\n"), extensions = TRUE))
  })
}

shinyApp(ui, server)
