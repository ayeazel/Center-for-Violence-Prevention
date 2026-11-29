# About this dashboard

**Status:** a draft for internal review. It covers NIBRS 2025 data only.
**Run it:** `shiny::runApp("ipv_dashboard")` from the repo root. The original `App.R` is unchanged.

**The design rule.** NIBRS only describes agencies that report to it, and that set of agencies changes from state to state and from year to year. For that reason, every number on this dashboard sits next to its coverage, and the default views compare like with like:

- full-year reporters only,
- rates per 100,000 *covered* population,
- low-coverage states greyed out.

The tags **[D1]–[D16]** match comments in `app.R`.

## Controls in the sidebar (they apply to every tab)

| # | Control | Why it's here |
|---|---|---|
| D1 | **Relationship definition** (radio buttons) | Gives one-click access to the draft definitions in `lookups/relationship_codes.csv` (intimate partner, family, both, all), so the default view always matches the agreed definitions. It switches to "Custom" automatically when you edit the codes. |
| D2 | **Relationship codes included** (grouped multi-select) | Several decisions are still open: whether `CF` (child of boyfriend/girlfriend) and `CO` (cohabitant) count, and how to treat `VO` (victim was offender). This control lets a reviewer add or remove one code and see the effect immediately, without editing the lookup files. Codes are grouped by class so the draft definition stays visible. "NR" is a pseudo-code for victims with no relationship reported. |
| D3 | **Offense types** (checkboxes) | Offense scope is also open: robbery is a property crime but relationship is mandatory for it, and negligent manslaughter is in scope for now. Checkboxes suit a short list of fewer than ten items where several are usually selected. |
| D4 | **Agencies included** (radio buttons) | An agency that reported for 3 months looks like a low-violence agency. *Full-year reporters only* is the default because its counts and denominators line up. *All agencies* is there to show how much partial reporting adds. |
| D5 | **Measure** (radio buttons) | Each measure answers a different question. **Rate** (the default) compares places of different size, using only the covered population. **Count** shows absolute volume and workload. **Share** (selected relationships as a share of all in-scope victim–offenses) needs no population at all, so it's the measure least affected by the denominator, though it is still affected by how relationships are recorded. |
| D6 | **Coverage threshold** (slider, 0–100%) | The threshold for calling a state "interpretable" is an open decision, and 50% is a placeholder. A slider lets reviewers see how many states drop out at 50%, 70% or 80% before we choose one. It drives the grey shading, the value box and the dashed reference lines. |
| D7 | **Hide states below threshold** (switch) | Grey is the honest default because it shows the gap without ranking it. Hiding those states gives a clean ranking for presentations, and the switch makes that a deliberate choice rather than the default. |

## Tabs

| # | Element | Why it's here |
|---|---|---|
| D8 | **Overview value boxes** | These are the four numbers to read first. The volume and share of the selected relationships always appear next to *population covered* and *states below threshold*, so no headline number appears without its coverage. |
| D9 | **Victim–offenses by relationship** (bar chart) | Shows which codes drive the total, for example that boyfriend/girlfriend dominates intimate partner violence. Bars are colored by class so the definition stays visible. |
| D10 | **Relationship mix within each offense type** (100% stacked bars) | Answers the question "what share of aggravated assaults are intimate partner violence?" Proportions avoid the denominator problem entirely. Unselected relationships are drawn in light grey rather than dropped, so the share is always out of all in-scope victims. |
| D11 | **States: map + ranking** | The map shows geographic patterns, and the ranked bars allow exact comparison. Both use the threshold grey. A warning card notes that recording practice differs between states as well as coverage. Hover text always includes coverage. |
| D12 | **Ranking sort** (dropdown) | Sorting *by coverage* is a quick artifact check: if the ranking by measure looks a lot like the ranking by coverage, the differences may be about reporting. |
| D13 | **Breakdowns** (state dropdown, breakdown dropdown, count/percent toggle) | Lets you drill from national figures to a single state and split by offense type, victim sex or age group, with one chart instead of many. *Percent within relationship* compares relationships of very different sizes, and *count* shows volume. |
| D14 | **Months (2025)** (state multi-select, max 5; month range slider) | Shows seasonality and reporting gaps within the year. Up to five states keeps the lines readable, and an empty selection gives the national line. The coverage bars underneath share the x-axis, so a dip caused by agencies not reporting that month is visible right below the line. Open markers mean the month fell below the threshold. The footer says plainly that one year is not a trend. |
| D15 | **Coverage** (stacked bar + agency table) | Shows the reasons behind the coverage numbers. The bar splits full-year from partial-year coverage, with the threshold drawn in. The searchable table lists the agencies in a state that are missing or partial, sorted by population, so it's clear *who* is missing (for example, Anchorage in Alaska). By default it shows only non-reporting and partial agencies, because those are the ones that matter. |
| D16 | **Data quality** (scatter plot + table) | This is a second source of artifacts besides coverage. States where many victims have relationship *unknown* or *not reported* will undercount intimate partner and family violence. The scatter plot shows whether intimate partner share falls as missing relationships rise. The table has bar-shaded columns so the worst states stand out. |

## Definitions and caveats

- **Count unit:** victim–offense. One victim with two in-scope offenses counts twice, which follows the NIBRS rule of one offense per victim for crimes against persons.
- **Primary relationship:** a victim related to several offenders is assigned the closest one, in this order: intimate partner, family, other known, victim was offender, stranger, unknown.
- **Covered population:** the population served by the agencies included (full-year or any), taken from the NIBRS batch header. It is not the Census population. BH populations add up to slightly more than the US total, which suggests some overlap.
- **Victims in scope:** individuals and law enforcement officers only, since those are the only victim types for which relationship is collected.
- **Not shown yet:** multi-year trends (stage 4) and a Census denominator. The definitional decisions above are still open.
