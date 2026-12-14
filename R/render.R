# Present saved results only; calculation modules are never sourced here.
report_scalar <- function(value) {
  if (is.null(value)) return("")
  if (is.numeric(value) && length(value) == 1L) {
    return(format(signif(value, 4), trim = TRUE, scientific = abs(value) > 0 && abs(value) < 0.001))
  }
  if (length(value) == 1L && !is.list(value)) return(as.character(value))
  as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", digits = NA))
}

report_table <- function(rows, columns = NULL, limit = NULL) {
  cat("\n\n")
  if (!length(rows)) { cat("No saved rows are available.\n\n"); return(invisible(NULL)) }
  if (is.null(columns)) {
    fields <- unique(unlist(lapply(rows, names)))
    columns <- setNames(gsub("_", " ", fields), fields)
  }
  if (!is.null(limit)) rows <- head(rows, limit)
  columns_values <- lapply(names(columns), function(field) report_column(lapply(rows, `[[`, field)))
  values <- lapply(columns_values, `[[`, "text")
  align <- vapply(columns_values, function(column) if (column$numeric) "r" else "l", character(1))
  frame <- as.data.frame(setNames(values, unname(columns)), check.names = FALSE,
                         stringsAsFactors = FALSE)
  cat(as.character(knitr::kable(frame, format = if (knitr::is_html_output()) "html" else "pipe",
                                row.names = FALSE, align = align)), sep = "\n")
  cat("\n\n")
}

# One table column as text. Numbers share one number of decimals (about three
# significant figures for the largest value) and are right-aligned.
report_column <- function(values) {
  number <- vapply(values, function(value) is.numeric(value) && length(value) == 1L && is.finite(value), logical(1))
  empty <- vapply(values, is.null, logical(1))
  text <- vapply(values, report_scalar, character(1))
  plain <- grepl("^-?[0-9]+(\\.[0-9]+)?$", text)
  if (any(!empty) && all(plain | empty)) {
    # Numbers saved as plain text (no thousands separators) are formatted as numbers.
    values[plain] <- as.list(as.numeric(text[plain])); number <- plain
  }
  if (!any(number) || !all(number | empty)) {
    numeric_text <- all(grepl("^-?[0-9][0-9,]*(\\.[0-9]+)?%?$", text[!empty])) && any(!empty)
    return(list(text = text, numeric = numeric_text))
  }
  x <- unlist(values[number])
  if (all(x == round(x)) && max(abs(x)) < 1e15) {
    digits <- 0L
  } else {
    largest <- max(abs(x))
    digits <- if (largest == 0) 0L else as.integer(min(4, max(0, 2 - floor(log10(largest)))))
  }
  # Drop decimals that are zero in every row (0.250, 0.300 -> 0.25, 0.30).
  while (digits > 0L && all(abs(x * 10^(digits - 1L) - round(x * 10^(digits - 1L))) < 1e-9)) digits <- digits - 1L
  big <- if (digits == 0L && any(abs(x) >= 10000)) "," else ""
  text[number] <- formatC(x, format = "f", digits = digits, big.mark = big)
  list(text = text, numeric = TRUE)
}

report_fields <- function(value, fields) {
  present <- intersect(names(fields), names(value))
  if (!length(present)) return(invisible(NULL))
  report_table(lapply(present, function(field) list(item = fields[[field]], value = value[[field]])),
               c(item = "Item", value = "Value"))
}

report_has <- function(rows, field) {
  length(rows) > 0L && all(vapply(rows, function(row) {
    value <- row[[field]]
    is.numeric(value) && length(value) == 1L && is.finite(value)
  }, logical(1)))
}

report_years <- function(rows) {
  if (!report_has(rows, "year")) return("")
  years <- range(vapply(rows, function(row) row$year, numeric(1)))
  if (diff(years) == 0) as.character(years[1]) else paste(years, collapse = "–")
}

# Base R before 4.4 has no null-default operator.
if (!exists("%||%", mode = "function")) `%||%` <- function(x, y) if (is.null(x)) y else x

# Four kinds of page, so a reader can tell at a glance what a PDF is:
# data steps, analysis notes (working documents), comparison notes and
# stage reports handed to the next team.
report_watermark <- "DEMONSTRATION – not for management use"
report_kinds <- list(
  data = list(label = "DATA STEP", accent = "#2f6b4f", tint = "#eef5f0"),
  analysis = list(label = "ANALYSIS NOTE · WORKING DOCUMENT", accent = "#17688a", tint = "#eef4f7"),
  summary = list(label = "COMPARISON NOTE", accent = "#6b4f8a", tint = "#f3f0f7"),
  report = list(label = "STAGE REPORT", accent = "#1f3a5f", tint = "#eef2f7"))

report_kind <- function(job) {
  if (job %in% c("submission", "qc", "database", "extract")) return("data")
  if (job %in% c("cpue_summary", "assessment_summary", "mse_summary")) return("summary")
  if (job %in% c("cpue_report", "assessment_report", "mse_report")) return("report")
  "analysis"
}

report_is_html <- function() isTRUE(knitr::is_html_output())

# The PDF watermark is drawn by R's SVG device, which writes glyph outlines rather than
# text, so it stays out of the extracted PDF text. HTML uses a CSS layer instead.
report_watermark_file <- function(path = "report-watermark.svg") {
  grDevices::svg(path, width = 8.27, height = 11.69, bg = "transparent")
  on.exit(grDevices::dev.off())
  old <- graphics::par(mar = c(0, 0, 0, 0))
  on.exit(graphics::par(old), add = TRUE, after = FALSE)
  graphics::plot.new()
  graphics::text(0.5, 0.5, report_watermark, srt = 55, font = 2, cex = 2.3,
                 col = grDevices::rgb(166, 68, 46, 40, maxColorValue = 255))
  grDevices::dev.off()
  on.exit()
  # One decimal (0.1 pt) is ample for the glyph outlines and keeps every PDF smaller.
  svg <- readLines(path, warn = FALSE)
  writeLines(gsub("(-?[0-9]+\\.[0-9])[0-9]+", "\\1", svg), path)
  invisible(path)
}

report_raw <- function(html = NULL, typst = NULL) {
  value <- if (report_is_html()) html else typst
  if (!is.null(value)) cat("\n```{=", if (report_is_html()) "html" else "typst", "}\n", value, "\n```\n\n", sep = "")
}

report_escape_html <- function(text) {
  for (pair in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c('"', "&quot;"))) {
    text <- gsub(pair[1], pair[2], text, fixed = TRUE)
  }
  text
}

report_typst_string <- function(text) {
  paste0('"', gsub('"', '\\"', gsub("\\", "\\\\", text, fixed = TRUE), fixed = TRUE), '"')
}

report_number <- function(value, digits = 4) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) return(report_scalar(value))
  if (value == round(value) && abs(value) < 1e15) return(format(value, big.mark = ",", scientific = FALSE, trim = TRUE))
  format(signif(value, digits), big.mark = ",", trim = TRUE, scientific = abs(value) > 0 && abs(value) < 0.001)
}

# Display rounding for prose only; saved values are never changed.
report_fixed <- function(value, digits = 2) formatC(value, format = "f", digits = digits, big.mark = ",")
report_tonnes <- function(value) paste0(format(signif(value, 3), big.mark = ",", scientific = FALSE, trim = TRUE), " t")
report_words <- function(n) if (n >= 1 && n <= 10 && n == round(n)) c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")[n] else format(n, big.mark = ",")
report_count <- function(n, one, many = paste0(one, "s")) paste(report_words(n), if (n == 1) one else many)
report_upper_first <- function(text) paste0(toupper(substr(text, 1, 1)), substr(text, 2, nchar(text)))
report_lower_first <- function(text) {
  if (grepl("^[A-Z][a-z]", text)) paste0(tolower(substr(text, 1, 1)), substr(text, 2, nchar(text))) else text
}
report_list <- function(items) {
  items <- items[nzchar(items)]
  if (length(items) <= 1L) return(paste(items, collapse = ""))
  paste(paste(head(items, -1L), collapse = ", "), "and", tail(items, 1L))
}
report_date <- function(record) {
  stamp <- record$execution$calculation$finished_at
  if (!is.character(stamp) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", stamp)) return(NULL)
  date <- as.Date(substr(stamp, 1, 10))
  paste(as.integer(format(date, "%d")), month.name[as.integer(format(date, "%m"))], format(date, "%Y"))
}

report_p <- function(...) {
  text <- paste0(...)
  if (length(text) && nzchar(text)) cat(text, "\n\n", sep = "")
}
report_section <- function(title) cat("\n## ", title, "\n\n", sep = "")

# Title block. Each kind has its own label, colour and layout.
report_header <- function(kind, title, record, rows = NULL, subtitle = NULL, years_label = "Data") {
  style <- report_kinds[[kind]]
  years <- report_years(rows)
  data <- if (nzchar(years)) paste(years_label, years) else if (!is.null(record$snapshot)) paste("Data to", record$snapshot) else NULL
  if (kind == "report") return(report_title_block(style, title, record, data, subtitle))
  line <- paste(c(record$owner, record$run_id, data), collapse = " · ")
  html <- paste0('<p class="demo-strip">', report_escape_html(report_watermark), "</p>",
    '<header class="report-head kind-', kind, '"><p class="kind">', report_escape_html(style$label), "</p>",
    "<h1>", report_escape_html(title), "</h1>",
    if (nzchar(line)) paste0('<p class="meta">', report_escape_html(line), "</p>"), "</header>")
  label <- paste0('#text(size: 7.5pt, weight: "bold", tracking: 0.9pt, fill: rgb("', style$accent, '"), ',
                  report_typst_string(style$label), ")")
  heading <- paste0('#text(size: 15pt, weight: "bold", ', report_typst_string(title), ")")
  meta <- if (nzchar(line)) paste0(' \\ #text(size: 8.5pt, fill: rgb("#5d6b78"), ', report_typst_string(line), ")") else ""
  typst <- switch(kind,
    data = paste0("#block(width: 100%, below: 12pt)[", label, " \\ ", heading, meta,
                  '\n#v(-3pt)\n#line(length: 100%, stroke: 1.4pt + rgb("', style$accent, '"))]'),
    analysis = paste0('#block(width: 100%, below: 12pt, inset: (left: 9pt, y: 4pt), stroke: (left: 3pt + rgb("',
                      style$accent, '")))[', label, " \\ ", heading, meta, "]"),
    summary = paste0('#block(width: 100%, below: 12pt, inset: (x: 10pt, y: 8pt), radius: 3pt, fill: rgb("',
                     style$tint, '"))[', label, " \\ ", heading, meta, "]"))
  report_raw(html = html, typst = paste0(report_heading_style(style), "\n", typst))
}

report_heading_style <- function(style) {
  paste0('#show heading: it => block(above: 10pt, below: 5pt, text(size: 10.5pt, weight: "bold", fill: rgb("',
         style$accent, '"), it.body))')
}

report_title_block <- function(style, title, record, data, subtitle) {
  cells <- list("Prepared by" = record$owner, "Job" = record$title, "Run" = record$run_id, "Data" = sub("^Data ", "", data %||% ""), "Date" = report_date(record))
  cells <- cells[vapply(cells, function(value) !is.null(value) && nzchar(value), logical(1))]
  html <- paste0('<p class="demo-strip">', report_escape_html(report_watermark), "</p>",
    '<header class="report-head kind-report"><p class="kind">', report_escape_html(style$label), "</p>",
    "<h1>", report_escape_html(title), "</h1>",
    if (!is.null(subtitle)) paste0('<p class="subtitle">', report_escape_html(subtitle), "</p>"),
    '<dl class="report-meta">', paste0("<div><dt>", names(cells), "</dt><dd>", report_escape_html(unlist(cells)), "</dd></div>", collapse = ""),
    "</dl></header>")
  grid <- paste0("[", '#text(size: 7.5pt, fill: rgb("#5d6b78"), ', report_typst_string(names(cells)), ') \\ #text(size: 9pt, ',
                 vapply(unlist(cells), report_typst_string, character(1)), ")]", collapse = ", ")
  typst <- paste0(
    '#align(center)[#text(size: 7.5pt, weight: "bold", tracking: 1.2pt, fill: rgb("', style$accent, '"), ', report_typst_string(style$label), ")]\n",
    '#v(2pt)\n#align(center)[#text(size: 17pt, weight: "bold", ', report_typst_string(title), ")]\n",
    if (!is.null(subtitle)) paste0('#align(center)[#text(size: 10pt, fill: rgb("#5d6b78"), ', report_typst_string(subtitle), ")]\n") else "",
    '#v(4pt)\n#line(length: 100%, stroke: 1.5pt + rgb("', style$accent, '"))\n#v(-4pt)\n',
    "#grid(columns: (", paste(rep("1fr", length(cells)), collapse = ", "), "), column-gutter: 8pt, ", grid, ")\n",
    '#v(-4pt)\n#line(length: 100%, stroke: 0.5pt + rgb("', style$accent, '"))\n#v(4pt)')
  report_raw(html = html, typst = paste0(report_heading_style(style), "\n", typst))
}

# A shaded box for key results or an outlined box for the handover statement.
report_box <- function(heading, items, numbered = FALSE, outline = FALSE) {
  style <- report_kinds$report
  items <- items[nzchar(items)]
  tag <- if (numbered) "ol" else "ul"
  html <- paste0('<div class="report-box', if (outline) " outline", '"><p class="box-title">', report_escape_html(heading), "</p><",
                 tag, ">", paste0("<li>", report_escape_html(items), "</li>", collapse = ""), "</", tag, "></div>")
  frame <- if (outline) paste0('stroke: 1pt + rgb("', style$accent, '")') else paste0('fill: rgb("', style$tint, '")')
  typst <- paste0("#block(width: 100%, breakable: false, inset: (x: 10pt, y: 8pt), radius: 2pt, below: 10pt, ", frame, ')[#text(weight: "bold", ',
                  report_typst_string(heading), ")\n", paste0(if (numbered) "+ " else "- ", "#text(", vapply(items, report_typst_string, character(1)), ")", collapse = "\n"), "\n]")
  report_raw(html = html, typst = typst)
}

# A one-row table of the few numbers a reader needs; labels carry the units.
report_key <- function(values) {
  values <- values[!vapply(values, function(value) is.null(value) || identical(value, ""), logical(1))]
  if (!length(values)) return(invisible(NULL))
  fields <- paste0("k", seq_along(values))
  report_table(list(setNames(lapply(values, function(value) if (is.numeric(value)) report_number(value) else value), fields)),
               setNames(names(values), fields))
}

report_finished <- function(record) {
  calculation <- record$execution$calculation
  is.list(calculation) && isTRUE(calculation$exit_code == 0)
}

report_checks <- function(record, items = character()) {
  parts <- c(items[nzchar(items)], if (report_finished(record)) "the calculation finished without errors")
  if (!length(parts)) return(invisible(NULL))
  report_section("Checks")
  report_p(report_upper_first(paste(parts, collapse = "; ")), ".")
}

report_inputs <- function(record) {
  inputs <- record$inputs
  if (!length(inputs)) return(invisible(NULL))
  items <- vapply(names(inputs), function(key) {
    input <- inputs[[key]]
    title <- if (is.null(input$title)) gsub("_", " ", key) else input$title
    detail <- c(input$owner, input$run_id)
    if (length(detail)) paste0(title, " (", paste(detail, collapse = ", "), ")") else title
  }, character(1))
  report_p("*Inputs:* ", paste(items, collapse = "; "), ".")
}

report_next <- function(text) {
  report_section("Next step")
  report_p(text)
}

report_series_rows <- function(result) {
  rows <- if (!is.null(result$sets)) result$sets else if (!is.null(result$rows) && is.list(result$rows)) result$rows else result$annual
  if (is.null(rows) && !is.null(result$series)) rows <- if (report_has(result$series, "year")) result$series else result$series[[1]]
  rows
}

report_scope_text <- function(record) {
  scope <- record$data_source$cpue_scope
  if (is.null(scope)) return(NULL)
  # Source coverage can extend beyond this run's saved annual series.
  sub("[[:space:]]*[,;]?[[:space:]]*[0-9]{4}[[:space:]]*[–—-][[:space:]]*[0-9]{4}[[:space:]]*$", "", scope)
}

report_cpue_scope <- function(record, rows) {
  scope <- report_scope_text(record)
  if (is.null(scope)) return(invisible(NULL))
  years <- report_years(rows)
  report_p("Data used: ", paste(c(scope, years)[nzchar(c(scope, years))], collapse = ", "),
           ". These are aggregated public records, so the model has no vessel effects, and no confidence intervals are given.")
}

report_public <- function(record, result) {
  !is.null(record$data_source) && (!is.null(record$data_source$cpue_scope) || identical(result$data_kind, "public-wcpfc"))
}

# ---- Data steps -------------------------------------------------------------

report_data_view <- function(job, result, record) {
  if (job %in% c("submission", "extract")) {
    sets <- result$sets
    annual <- report_annual(sets)
    hooks <- if (length(annual)) sum(vapply(annual, function(row) row$hooks, numeric(1))) / 1e6 else NULL
    strata <- if (length(sets) && !is.null(sets[[1]]$stratum)) length(unique(unlist(lapply(sets, `[[`, "stratum")))) else NULL
    metadata <- result$metadata
    report_section("Purpose")
    if (job == "submission") {
      report_p("The data provider sends longline catch and effort records, with annual catch totals, for checking before they are stored.")
      if (any(grepl("resubmit", unlist(record$log), ignore.case = TRUE)))
        report_p("This is the corrected copy. The quality check returned one record with zero hooks, and the provider sent the records again with that effort corrected.")
    } else {
      report_p("Select, with saved SQL, the records used to estimate CPUE and the annual catches used by the assessment.")
    }
    report_section("Data")
    scope <- if (job == "extract") report_scope_text(record) else NULL
    report_p(report_upper_first(report_count(length(sets), "record")), if (nzchar(report_years(sets))) paste0(", ", report_years(sets)) else "",
      if (!is.null(scope)) paste0(" (", scope, ")") else "", ". ",
      "Each record gives the hooks set and the albacore caught (number of fish) for one fleet, 5-degree cell and quarter. ",
      if (length(result$catch)) paste0("Annual catches are in tonnes",
        if (!is.null(metadata$catch_scope)) paste0(" (source: ", metadata$catch_scope, ")") else "", ".") else "")
    report_data_plot(sets, if (job == "extract") result$catch else NULL, field = "hooks")
    report_key(list(Records = length(sets), Years = report_years(sets), "Effort (million hooks)" = hooks,
      Strata = strata, "Catch years" = if (length(result$catch)) report_years(result$catch) else NULL))
    report_checks(record)
    report_next(if (job == "submission") "The records go to the data curator for quality checks." else
      "CPUE analyses A and B use the records. Assessment input steps A and B use the annual catches. The SQL is kept with the saved results.")
  } else if (job == "qc") {
    report_section("Purpose")
    report_p("Check the submitted records before they are stored. Any record that fails goes back to the provider for correction.")
    report_section("Checks applied")
    report_table(result$checks, c(check = "Check", result = "Result"))
    returned <- unlist(result$returned)
    passed <- length(result$checks) && all(vapply(result$checks, function(row) identical(row$result, "Pass"), logical(1)))
    report_p(if (length(returned)) paste0(report_upper_first(report_count(length(returned), "record")), " failed on first submission and went back to the provider (",
        paste(returned, collapse = ", "), "). ") else "No record was returned. ",
      if (passed) "The corrected submission passed every check. " else "Some checks did not pass; see the table. ",
      report_upper_first(report_count(result$rows, "record")), " were accepted.")
    report_p("Zero catches that were reported stay in the data as real observations. Missing or suppressed values are not treated as zero catch.")
    report_key(list("Accepted records" = result$rows, "Returned for correction" = length(returned)))
    report_checks(record)
    report_next("The accepted records are loaded into the database snapshot.")
  } else {
    report_section("Purpose")
    report_p("Load the accepted records and the annual catches into a fixed database snapshot, so every later step reads exactly the same data.")
    report_section("Data")
    fleets <- unlist(result$fleets)
    report_p("The snapshot holds ", report_count(result$rows, "record"),
      if (!is.null(result$first_year)) paste0(" for ", result$first_year, "–", result$last_year) else "",
      if (length(fleets)) paste0(" (fleet ", paste(fleets, collapse = ", "), ")") else "",
      " and the annual catch series in tonnes.")
    report_panels({
      report_plot(list(Records = result$annual), "observations", "Records per year")
      report_plot(list(Catch = result$annual), "catch_t", "Catch (t/y)")
    })
    report_key(list(Records = result$rows, "First year" = result$first_year, "Last year" = result$last_year,
      Strata = if (length(result$strata)) length(result$strata) else NULL))
    report_checks(record)
    report_next("The data analyst selects the CPUE records from this snapshot with saved SQL.")
  }
}

# ---- Analysis notes ---------------------------------------------------------

report_cpue_method <- function(analyses) {
  first <- analyses[[1]]
  methods <- unique(unlist(lapply(analyses, `[[`, "method")))
  strata <- length(first$weights)
  reference <- first$normalisation$reference_year
  plain <- vapply(methods, report_method_words, character(1))
  report_p(if (length(analyses) > 1L && length(methods) == length(analyses)) paste0(paste0("Index ", sub("CPUE analysis ", "", names(analyses), fixed = TRUE), ": ", plain, ".", collapse = " "), " Both use log(hooks) as an offset. ")
           else if (length(methods)) paste0(paste(plain, collapse = "; "), ", with log(hooks) as an offset. ") else "",
    "The index for each year is the average predicted catch per 1,000 hooks over the ",
    if (strata > 0) paste(report_words(strata), "fixed strata") else "fixed strata", ", each given equal weight. ",
    "Nominal CPUE is shown for comparison (nominal = 1,000 × annual fish / annual hooks). ",
    "The relative index passed to assessment equals 1 in its first year", if (!is.null(reference)) paste0(" (", reference, ")") else "", ".")
  thresholds <- vapply(analyses, function(x) if (is.null(x$min_hooks)) 0 else x$min_hooks, numeric(1))
  if (any(thresholds > 0)) {
    report_p("Effort filter: records with fewer than ", report_number(max(thresholds)), " hooks were dropped",
             if (length(analyses) > 1L) paste0(" (", paste(names(analyses)[thresholds > 0], collapse = ", "), ")") else "", ".")
  } else report_p("No effort filter was applied.")
}

# "Quasipoisson GLM: year + quarter" reads as "Quasipoisson GLM with year and quarter effects".
report_method_words <- function(method) {
  if (!grepl(": ", method, fixed = TRUE)) return(method)
  paste0(sub(": .*$", "", method), " with ", gsub(" + ", " and ", sub("^[^:]*: ", "", method), fixed = TRUE), " effects")
}

report_cpue_diagnostics <- function(analyses) {
  converged <- unlist(lapply(analyses, `[[`, "converged"))
  scores <- unlist(lapply(analyses, `[[`, "score_residual"))
  c(if (length(converged)) {
      if (!all(converged)) "Review: a CPUE model did not converge" else if (length(analyses) > 1L) "both models converged" else "the model converged"
    },
    if (length(scores)) paste("largest score residual", report_scalar(max(abs(scores))), "(should be near zero)"))
}

report_trend <- function(rows, field = "index") {
  if (!report_has(rows, field) || !report_has(rows, "year") || length(rows) < 2L) return("")
  first <- rows[[1]]; last <- tail(rows, 1)[[1]]
  verb <- if (last[[field]] < first[[field]]) "falls" else "rises"
  paste0("The standardised index ", verb, " from ", report_fixed(first[[field]]), " in ", first$year, " to ",
         report_fixed(last[[field]]), " in ", last$year, ".")
}

report_dispersion <- function(values) {
  values <- unlist(values)
  if (!length(values)) return("")
  paste0("Dispersion (Pearson statistic divided by residual degrees of freedom) is ",
    paste(vapply(values, report_number, character(1)), collapse = " and "),
    ". Values far above 1 mean much more variation than a Poisson model assumes; the quasipoisson fit allows for this.")
}

report_cpue_view <- function(job, result, record) {
  letter <- toupper(sub("cpue_", "", job))
  analyses <- setNames(list(result), letter)
  report_section("Purpose")
  report_p(if (letter == "A") "Estimate an annual index of albacore catch rate from the extracted longline records, for use in the assessment." else
    "Estimate an alternative catch-rate index with a simpler model, to show how much the index depends on the model choice.")
  report_section("Method")
  report_cpue_method(analyses)
  report_section("Results")
  report_rate_plot(result$series)
  final <- if (report_has(result$series, "index")) tail(result$series, 1)[[1]] else NULL
  report_key(setNames(list(result$sets_used, result$sets_excluded, final$index, result$dispersion),
    c("Records used", "Records dropped", if (is.null(final$year)) "Final-year index" else paste0("Index ", final$year, " (first year = 1)"), "Dispersion")))
  report_p(report_trend(result$series), " ", report_dispersion(result$dispersion))
  report_checks(record, report_cpue_diagnostics(analyses))
  if (identical(result$converged, FALSE)) report_p("**Review:** the CPUE model did not converge.")
  report_cpue_scope(record, result$series)
  report_next(paste0("Index ", letter, " goes to the assessment team (Prepare inputs ", letter, ") and to the CPUE comparison."))
}

report_prepare_view <- function(job, result, record) {
  letter <- toupper(sub("prepare_", "", job))
  rows <- if (!is.null(result$rows)) result$rows else result$series
  report_section("Purpose")
  report_p("Join CPUE index ", letter, " to the annual catches, year by year, to make the input file for assessments ",
           letter, "1 and ", letter, "2.")
  report_section("Results")
  report_panels({
    report_plot(list(Index = rows), "index", "Relative CPUE")
    report_plot(list(Catch = rows), "catch_t", "Catch (t/y)")
  })
  final <- if (length(rows)) tail(rows, 1)[[1]] else NULL
  report_key(list("Years paired" = length(rows), Years = report_years(rows),
    "Final-year index" = final$index, "Final-year catch (t)" = final$catch_t))
  if (report_public(record, result)) report_p("Catch rates from one selected fleet are paired with stock-wide catches only to illustrate the workflow.")
  report_checks(record, report_pairs_check(rows))
  report_next(paste0("Assessments ", letter, "1 and ", letter, "2 read this file."))
}

report_fit_checks <- function(row) {
  status <- report_fit_status(row)
  if (identical(status, "Pass")) "the fit converged and the numerical checks passed" else status
}

report_assessment_view <- function(job, result, record) {
  letter <- toupper(substr(sub("assessment_", "", job), 1, 1))
  rows <- result$series
  first_year <- if (report_has(rows, "year")) rows[[1]]$year else NULL
  report_section("Purpose")
  report_p("Fit a surplus-production model to CPUE index ", letter, " and the annual catches, with the intrinsic growth rate r fixed at ",
           report_number(result$r), " per year.")
  report_section("Method")
  report_p("Schaefer model with annual steps. Biomass starts at carrying capacity K", if (!is.null(first_year)) paste0(" in ", first_year) else "",
           ". Only K is estimated, by least squares on the log index; catchability q follows directly from K. Catches are in tonnes.")
  report_section("Results")
  fit <- lapply(c("observed_index", "fitted_index"), function(field) {
    lapply(rows, function(row) list(year = row$year, index = row[[field]]))
  })
  names(fit) <- c("Observed CPUE", "Fitted CPUE")
  report_panels({
    report_plot(fit, "index", "Relative CPUE", points = "Observed CPUE")
    report_plot(list(Biomass = rows), "B_over_K", "Start-of-year B/K", upper = 1)
  })
  final <- if (length(rows)) tail(rows, 1)[[1]] else NULL
  report_key(setNames(list(result$r, result$K, result$q, final$B_over_K),
    c("Fixed r (/y)", "Capacity K (t)", "Catchability q",
      if (is.null(final$year)) "Final B/K" else paste0("B/K ", final$year))))
  if (is.numeric(result$K) && !is.null(final$B_over_K))
    report_p("Estimated K is about ", report_tonnes(result$K), ". Biomass is ", report_fixed(final$B_over_K),
             " of K at the start of ", final$year, ".")
  details <- report_fit_checks(result)
  if (!is.null(result$balance_residual_t)) details <- c(details, paste0("catch balance residual ", report_scalar(result$balance_residual_t), " t",
    if (!is.null(result$balance_tolerance_t)) paste0(" (limit ", report_scalar(result$balance_tolerance_t), " t)") else ""))
  if (!is.null(result$projected_gradient_logK)) details <- c(details, paste0("projected gradient ", report_scalar(result$projected_gradient_logK),
    if (!is.null(result$gradient_tolerance)) paste0(" (limit ", report_scalar(result$gradient_tolerance), ")") else ""))
  if (!is.null(result$active_bound) && !identical(result$active_bound, "none")) details <- c(details, paste0("active bound: ", result$active_bound))
  report_checks(record, details)
  report_p("This is a teaching model: no confidence intervals are given, and stock-wide catches are paired with one fleet's CPUE only to illustrate the workflow.")
  report_next("This fit goes to the assessment comparison and to the management trials.")
}

report_mse_prepare_view <- function(result, record) {
  assumptions <- result$assumptions
  models <- lapply(result$operating_models, function(model) {
    list(name = model$name, first_year = model$first_year, starting_depletion = report_number(model$B / model$K),
         reference_catch_t = report_number(model$reference_catch_t))
  })
  scenarios <- vapply(assumptions$scenarios, function(row) as.character(row$name %||% row$key %||% ""), character(1))
  report_section("Purpose")
  report_p("Set up the management trials. The four fitted assessment cases become simulated stocks, and the random errors are fixed so every harvest rule faces the same futures.")
  report_section("Trial design")
  report_table(models, c(name = "Case", first_year = "First future year", starting_depletion = "Starting B/K", reference_catch_t = "Reference catch (t/y)"))
  total <- length(models) * length(scenarios) * (assumptions$replicates %||% 0)
  report_p("Each rule is tested on ", length(models), " cases × ", length(scenarios), " growth scenarios",
    if (any(nzchar(scenarios))) paste0(" (", report_list(scenarios), ")") else "", " × ", assumptions$replicates, " trials = ",
    total, " trials, over ", assumptions$years, " future years. ",
    if (!is.null(assumptions$growth_cv)) paste0("Growth error CV ", assumptions$growth_cv, "; index observation error CV ", assumptions$observation_cv, ". ") else "",
    if (!is.null(assumptions$seed)) paste0("Random seed ", assumptions$seed, ".") else "")
  streams <- length(result$error_streams)
  report_checks(record, c(if (streams == total) paste0(streams, " saved error streams match the trial design") else
      paste0("Review: ", streams, " saved error streams for ", total, " planned trials"),
    if (any(vapply(result$operating_models, function(model) isTRUE(model$boundary_fit), logical(1))))
      "Review: one or more fitted cases are on an assessment search boundary"))
  report_next("The constant catch, index and buffered rules run on these same trials.")
}

report_mse_metrics <- function(metrics, assumptions = list()) {
  threshold <- if (is.null(assumptions$depletion_threshold)) "threshold" else report_scalar(assumptions$depletion_threshold)
  metrics <- lapply(metrics, function(row) lapply(row, function(value) if (is.numeric(value)) report_number(value) else value))
  report_table(metrics, c(name = "Rule", mean_catch_t = "Mean catch (t/y)", final_B_over_K = "Final B/K",
    below_threshold_percent = paste0("Below ", threshold, " (%)"),
    catch_change_percent = "Catch change (%)", shortfall_trials = "Capped trials"))
}

report_mse_reading <- function(assumptions) {
  threshold <- report_scalar(assumptions$depletion_threshold %||% "the threshold")
  report_p("*Reading the table:* final B/K is the median over trials in the last year. Below ", threshold,
    " is the share of trials with B/K under ", threshold, " in any year. Catch change is the total year-to-year change in catch as a percentage of total catch. ",
    "Capped trials are those where the catch asked for by the rule was cut by the ",
    if (!is.null(assumptions$maximum_harvest_rate)) paste0(100 * assumptions$maximum_harvest_rate, "% ") else "", "harvest-rate cap.")
}

report_mse_plots <- function(result, series) {
  catches <- unlist(lapply(result$operating_models, `[[`, "reference_catch_t"))
  catch_upper <- if (length(catches) && !is.null(result$assumptions$maximum_catch_multiple)) {
    max(catches) * result$assumptions$maximum_catch_multiple
  } else NULL
  report_panels({
    report_plot(series, "B_over_K", "Median end-year B/K", upper = 1, reference = result$assumptions$depletion_threshold)
    report_plot(series, "catch_t", "Median catch (t/y)", upper = catch_upper)
  })
}

report_mse_boundary <- function(result) {
  if (length(result$boundary_cases)) paste0("Review: assessment cases on search boundaries: ", paste(unlist(result$boundary_cases), collapse = ", ")) else character()
}

report_mse_rule_view <- function(result, record) {
  assumptions <- result$assumptions
  metrics <- c(list(name = result$name), result$metrics)
  report_section("Purpose")
  report_p("Test the ", tolower(result$name %||% "rule"), if (!is.null(result$description)) paste0(": ", report_lower_first(result$description)) else ".")
  report_section("Method")
  report_p(if (!is.null(result$metrics$trials)) paste0(result$metrics$trials, " trials") else "Trials", if (!is.null(assumptions$years)) paste0(" over ", assumptions$years, " years") else "",
    ", using the same saved errors and cases from Prepare MSE. ",
    if (!is.null(assumptions$maximum_harvest_rate)) paste0("Each year's catch is capped at ", 100 * assumptions$maximum_harvest_rate, "% of starting biomass. ") else "",
    "No assessment is refitted during the trials.")
  report_section("Results")
  report_mse_plots(result, setNames(list(result$series), result$name))
  report_mse_metrics(list(metrics), assumptions)
  m <- result$metrics
  if (!is.null(m$final_B_over_K)) report_p("Median B/K in the final year is ", report_fixed(m$final_B_over_K), ". ",
    report_number(m$below_threshold_percent), "% of trials fall below B/K = ", report_scalar(assumptions$depletion_threshold),
    " in at least one year. Mean catch is ", report_tonnes(m$mean_catch_t), " per year.")
  report_mse_reading(assumptions)
  report_checks(record, report_mse_boundary(result))
  report_p("These are illustrative trials with simplified cases and errors; the trial fractions are not calibrated management risks.")
  report_next("The results go to the MSE summary, which compares the three rules.")
}

# ---- Comparison notes -------------------------------------------------------

report_cpue_table <- function(analyses, series = NULL) {
  rows <- lapply(seq_along(analyses), function(i) {
    x <- analyses[[i]]
    values <- if (!is.null(series) && length(series) >= i) series[[i]] else x$series
    row <- list(analysis = sub("CPUE analysis ", "", names(analyses)[i], fixed = TRUE),
      used = x$sets_used, excluded = x$sets_excluded, dispersion = x$dispersion,
      final_index = if (report_has(values, "index")) tail(values, 1)[[1]]$index else NULL)
    lapply(row, function(value) if (is.numeric(value)) report_number(value) else value)
  })
  columns <- c(analysis = "Index", used = "Records used", excluded = "Records dropped",
               dispersion = "Dispersion", final_index = "Final-year index")
  columns <- columns[vapply(names(columns), function(field) any(vapply(rows, function(row) !is.null(row[[field]]), logical(1))), logical(1))]
  report_table(rows, columns)
}

report_cpue_compare <- function(series) {
  if (length(series) < 2L || !all(vapply(series, report_has, logical(1), "index"))) return("")
  a <- series[[1]]; b <- series[[2]]
  years <- intersect(vapply(a, `[[`, numeric(1), "year"), vapply(b, `[[`, numeric(1), "year"))
  if (!length(years)) return("")
  value <- function(rows, year) Filter(function(row) row$year == year, rows)[[1]]$index
  gaps <- vapply(years, function(year) abs(value(a, year) - value(b, year)), numeric(1))
  last <- max(years); widest <- years[which.max(gaps)]
  paste0("Both indices equal 1 in their first year. In ", last, " index A is ", report_fixed(value(a, last)), " and index B is ",
         report_fixed(value(b, last)), ". The largest difference in any year is ", report_fixed(max(gaps)), " (", widest, ").")
}

report_assessment_rows <- function(result) {
  lapply(result$diagnostics, function(row) {
    series <- result$series[[row$case]]
    list(case = row$case, r = row$r, K = signif(row$K, 4),
         final_B_over_K = if (length(series)) tail(series, 1)[[1]]$B_over_K else NULL)
  })
}

report_assessment_range <- function(result) {
  K <- unlist(lapply(result$diagnostics, `[[`, "K"))
  final <- unlist(lapply(result$series, function(rows) if (length(rows)) tail(rows, 1)[[1]]$B_over_K))
  year <- unlist(lapply(result$series, function(rows) if (length(rows)) tail(rows, 1)[[1]]$year))
  if (!length(K) || !length(final)) return("")
  paste0("Estimated K ranges from ", report_tonnes(min(K)), " to ", report_tonnes(max(K)), ". Biomass at the start of ",
         if (length(year)) max(year) else "the final year", " is between ", report_fixed(min(final)), " and ", report_fixed(max(final)), " of K.")
}

report_assessment_checks <- function(result) {
  statuses <- vapply(result$diagnostics, report_fit_status, character(1))
  cases <- vapply(result$diagnostics, function(row) as.character(row$case), character(1))
  if (length(statuses) && all(statuses == "Pass")) "all fits converged and passed the numerical checks" else
    paste0(cases, ": ", vapply(result$diagnostics, report_fit_checks, character(1)))
}

report_mse_tradeoff <- function(metrics) {
  if (length(metrics) < 2L) return("")
  value <- function(field) vapply(metrics, function(row) as.numeric(row[[field]] %||% NA), numeric(1))
  names <- vapply(metrics, function(row) as.character(row$name), character(1))
  catch <- value("mean_catch_t"); status <- value("final_B_over_K"); low <- value("below_threshold_percent")
  if (anyNA(c(catch, status))) return("")
  paste0(names[which.max(catch)], " gives the highest mean catch (", report_tonnes(max(catch)), " per year). ",
         names[which.max(status)], " leaves the stock highest (median final B/K ", report_fixed(max(status)), "). ",
         if (!anyNA(low) && max(low) > 0) paste0(names[which.max(low)], " has the most trials below the threshold (", report_number(max(low)), "%).") else
           "No rule has trials below the threshold.")
}

report_summary_view <- function(job, result, record) {
  if (job == "cpue_summary") {
    report_section("Purpose")
    report_p("Compare CPUE indices A and B before they go to the assessment.")
    report_section("Results")
    report_plot(result$series, "index", "CPUE relative to first year")
    report_cpue_table(result$analyses, result$series)
    report_p(report_cpue_compare(result$series))
    report_checks(record, report_cpue_diagnostics(result$analyses))
    report_cpue_scope(record, result$series[[1]])
    report_next("Both indices go to the assessment team. The CPUE report sets out the methods and results.")
  } else if (job == "assessment_summary") {
    report_section("Purpose")
    report_p("Compare the four assessment fits: two CPUE indices (A and B), each with two fixed growth rates.")
    report_section("Results")
    report_plot(result$series, "B_over_K", "Start-of-year B/K", upper = 1)
    report_table(report_assessment_rows(result), c(case = "Case", r = "Fixed r (/y)", K = "Capacity K (t)", final_B_over_K = "Final B/K"))
    report_p(report_assessment_range(result))
    report_checks(record, report_assessment_checks(result))
    report_next("All four fits go to the management trials. The assessment report sets out the methods and results.")
  } else {
    metrics <- result$metrics
    series <- result$series
    rule_names <- vapply(metrics, function(row) row$name, character(1))
    if (all(rule_names %in% names(series))) series <- series[rule_names]
    report_section("Purpose")
    report_p("Compare the three harvest rules on the same simulated futures.")
    report_section("Results")
    report_mse_plots(result, series)
    report_mse_metrics(metrics, result$assumptions)
    report_p(report_mse_tradeoff(metrics))
    report_mse_reading(result$assumptions)
    report_checks(record, report_mse_boundary(result))
    report_next("The MSE report sets out these results for discussion.")
  }
}

report_result_view <- function(job, result, record) {
  titles <- c(submission = "Submitted data", qc = "Data checks", database = "Database snapshot",
    extract = "Extracted analysis data", cpue_a = "CPUE analysis A", cpue_b = "CPUE analysis B", cpue_summary = "CPUE comparison",
    prepare_a = "Assessment inputs A", prepare_b = "Assessment inputs B", assessment_a1 = "Assessment A1",
    assessment_a2 = "Assessment A2", assessment_b1 = "Assessment B1", assessment_b2 = "Assessment B2",
    assessment_summary = "Assessment comparison", mse_prepare = "Management trial inputs",
    mse_constant = "Constant catch", mse_index = "Index rule", mse_buffered = "Buffered rule", mse_summary = "Management comparison")
  if (!job %in% names(titles)) stop("No saved-result presentation for job: ", job)
  kind <- report_kind(job)
  report_header(kind, if (is.null(record$title)) titles[[job]] else record$title, record, report_series_rows(result),
                years_label = if (job %in% c("mse_constant", "mse_index", "mse_buffered", "mse_summary")) "Trial years" else "Data")
  if (kind == "data") report_data_view(job, result, record)
  else if (kind == "summary") report_summary_view(job, result, record)
  else if (job %in% c("cpue_a", "cpue_b")) report_cpue_view(job, result, record)
  else if (job %in% c("prepare_a", "prepare_b")) report_prepare_view(job, result, record)
  else if (grepl("^assessment_", job)) report_assessment_view(job, result, record)
  else if (job == "mse_prepare") report_mse_prepare_view(result, record)
  else report_mse_rule_view(result, record)
  report_inputs(record)
  report_record(record)
}

# ---- Stage reports ----------------------------------------------------------

report_full_view <- function(job, result, record) {
  if (!job %in% c("cpue_report", "assessment_report", "mse_report")) stop("No formal saved-result presentation for job: ", job)
  style <- report_kinds$report
  if (job == "cpue_report") {
    first <- if (length(result$series)) result$series[[1]] else NULL
    years <- report_years(first)
    analyses <- result$analyses
    style$label <- "STAGE REPORT · CPUE TEAM TO ASSESSMENT TEAM"
    report_title_block(style, paste0("Albacore longline CPUE indices", if (nzchar(years)) paste0(", ", years) else ""), record,
                       if (nzchar(years)) years else NULL, "A short report for the assessment team")
    used <- unlist(lapply(analyses, `[[`, "sets_used"))
    checks <- report_cpue_diagnostics(analyses)
    report_box("Key results", c(
      paste0("Two standardised CPUE indices (A and B) were estimated", if (length(used)) paste0(" from ", report_number(max(used)), " aggregated longline records") else "", "."),
      report_cpue_compare(result$series),
      if (!any(grepl("^Review", checks))) "Both models converged and passed the numerical checks." else "One or more models need review; see Checks."), numbered = TRUE)
    report_section("1 Data")
    scope <- report_scope_text(record)
    report_p(if (!is.null(scope)) paste0("Public aggregated longline records: ", scope, if (nzchar(years)) paste0(", ", years) else "", ". ") else "",
      "Catch is the number of albacore caught; effort is the number of hooks set.")
    report_section("2 Methods")
    report_cpue_method(analyses)
    report_section("3 Results")
    rates <- unlist(lapply(result$series, function(rows) unlist(lapply(rows, function(row) c(row$nominal_cpue, row$standardised_cpue)))))
    upper <- if (length(rates)) max(rates) else NULL
    if (length(result$series) >= 2L) report_panels({
      report_rate_plot(result$series[[1]], "Analysis A", upper)
      report_rate_plot(result$series[[2]], "Analysis B", upper)
    }) else report_rate_plot(result$series[[1]])
    report_cpue_table(analyses, result$series)
    report_p(report_dispersion(lapply(analyses, `[[`, "dispersion")))
    report_checks(record, checks)
    report_section("4 Limitations")
    report_p("The index covers one fleet in a few fixed areas, not the whole stock. The records are aggregated, so vessel effects cannot be estimated. No confidence intervals are given.",
             if (!is.null(scope)) paste0(" Data used: ", scope, if (nzchar(years)) paste0(", ", years) else "", ".") else "")
    report_section("5 Handover to the assessment team")
    report_box("Handover", c("Indices A and B are handed over in this run's saved results, each scaled to 1 in its first year.",
      "The assessment fits each index with two fixed growth rates.",
      "Checksums of every input and output are in the run record.",
      "Demonstration only: not for management use."), outline = TRUE)
  } else if (job == "assessment_report") {
    first <- if (length(result$series)) result$series[[1]] else NULL
    years <- report_years(first)
    rates <- unique(unlist(lapply(result$diagnostics, `[[`, "r")))
    style$label <- "STAGE REPORT · ASSESSMENT TEAM TO MSE TEAM"
    report_title_block(style, "Albacore stock assessment with a teaching model", record, if (nzchar(years)) years else NULL, "A short report for the management trials team")
    check <- report_assessment_checks(result)
    report_box("Key results", c(
      paste0(report_upper_first(report_words(length(result$diagnostics))), " cases were fitted: CPUE index A or B, with r fixed at ",
             report_list(vapply(sort(rates), report_number, character(1))), " per year."),
      report_assessment_range(result),
      if (length(check) == 1L && !grepl("^Review|: ", check)) "All fits converged and passed the numerical checks." else "One or more fits need review; see Checks."), numbered = TRUE)
    report_section("1 Data")
    report_p("Each case uses one CPUE index from the CPUE report and the annual catch series", if (nzchar(years)) paste0(" (", years, ")") else "",
             ", in tonnes. Selected-fleet CPUE and stock-wide catches are combined only to illustrate the workflow.")
    report_section("2 Methods")
    report_p("Schaefer surplus-production model with annual steps. Biomass starts at carrying capacity K. Only K is estimated, by least squares on the log index; catchability q follows directly from K. The intrinsic growth rate r is fixed in each case.")
    report_section("3 Results")
    report_plot(result$series, "B_over_K", "Start-of-year B/K", upper = 1)
    report_table(report_assessment_rows(result), c(case = "Case", r = "Fixed r (/y)", K = "Capacity K (t)", final_B_over_K = "Final B/K"))
    report_checks(record, check)
    report_section("4 Limitations")
    report_p("This is a teaching model. Growth is fixed rather than estimated, there are no confidence intervals, and the fits have not been checked against a real stock assessment.")
    report_section("5 Handover to the MSE team")
    report_box("Handover", c("All four fitted cases (r, K, q and current biomass) are handed over in this run's saved results.",
      "The MSE team uses them as simulated stocks, with equal weight.",
      "Checksums of every input and output are in the run record.",
      "Demonstration only: not for management use."), outline = TRUE)
  } else {
    metrics <- result$metrics
    series <- result$series
    rule_names <- vapply(metrics, function(row) row$name, character(1))
    if (all(rule_names %in% names(series))) series <- series[rule_names]
    assumptions <- result$assumptions
    style$label <- "STAGE REPORT · MSE TEAM TO MANAGERS"
    report_title_block(style, "Management trials of three harvest rules", record, NULL, "A short report for managers, for discussion")
    trials <- unique(unlist(lapply(metrics, `[[`, "trials")))
    report_box("Key results", c(
      paste0("Three harvest rules were tested on the same ", if (length(trials) == 1L) paste0(trials, " ") else "", "simulated futures",
             if (!is.null(assumptions$years)) paste0(" of ", assumptions$years, " years") else "", "."),
      report_mse_tradeoff(metrics),
      "The trials show the trade-off between catch and stock status; they are not advice."), numbered = TRUE)
    report_section("1 Trials")
    report_p("Each rule starts from the four fitted assessment cases", if (length(assumptions$scenarios)) paste0(", under ", report_words(length(assumptions$scenarios)), " growth scenarios") else "",
      ". All rules use the same saved errors and cases, so differences come from the rules alone. ",
      if (!is.null(assumptions$maximum_harvest_rate)) paste0("Each year's catch is capped at ", 100 * assumptions$maximum_harvest_rate, "% of starting biomass. ") else "",
      "No assessment is refitted during the trials.")
    report_section("2 Harvest rules")
    rules <- result$rules
    if (length(rules)) report_p(paste0(vapply(rules[order(match(vapply(rules, `[[`, character(1), "name"), rule_names))], function(rule)
      paste0(rule$name, ": ", report_lower_first(sub("\\.$", "", rule$description)), "."), character(1)), collapse = " "))
    else report_p("Constant catch holds the reference catch; the index rule follows recent observed CPUE; the buffered rule adds its step, buffer and limit on annual change.")
    report_section("3 Results")
    report_mse_plots(result, series)
    report_mse_metrics(metrics, assumptions)
    report_mse_reading(assumptions)
    report_checks(record, report_mse_boundary(result))
    report_section("4 Limitations")
    report_p("The trials use a simple teaching model with made-up error levels. The four cases are not weighted by how likely they are, and the trial fractions are not calibrated management risks.")
    report_section("5 Handover")
    report_box("Handover", c("These results are for discussing how harvest rules can be compared.",
      "Checksums of every input and output are in the run record.",
      "Demonstration only: not for management use."), outline = TRUE)
  }
  if (report_public(record, result)) report_p("Data: public aggregated WCPFC/SPC statistics; see the record below for sources.")
  report_inputs(record)
  report_record(record)
}

report_plot <- function(series, field, label, points = character(), upper = NULL, reference = NULL) {
  panel_title <- attr(series, "panel_title")
  valid <- vapply(series, function(rows) report_has(rows, "year") && report_has(rows, field), logical(1))
  series <- series[valid]
  if (!length(series)) { cat("No saved values are available for this plot.\n\n"); return(invisible(NULL)) }
  years <- unlist(lapply(series, function(rows) vapply(rows, function(row) row$year, numeric(1))))
  values <- unlist(lapply(series, function(rows) vapply(rows, function(row) row[[field]], numeric(1))))
  scale <- if (field %in% c("catch_t", "catch_n") && max(abs(c(values, upper))) >= 10000) 1000 else 1
  if (scale == 1000) label <- sub("(fish)", "(1,000 fish)", sub("t/y", "1,000 t/y", label, fixed = TRUE), fixed = TRUE)
  values <- values / scale
  if (!is.null(upper)) upper <- upper / scale
  palette <- c("#17688a", "#b56536", "#786093", "#328363", "#a7526d", "#93761e")
  fixed <- c("Constant catch" = "#17688a", "Index rule" = "#b56536", "Buffered rule" = "#786093")
  colours <- rep(palette, length.out = length(series))
  named <- names(series) %in% names(fixed)
  colours[named] <- fixed[names(series)[named]]
  line_types <- ifelse(grepl("Nominal", names(series), fixed = TRUE), 2, 1)
  symbols <- ifelse(grepl("Nominal", names(series), fixed = TRUE), 1, 16)
  old <- par(mar = c(3.7, 4.4, if (is.null(panel_title)) 2.7 else 3.5, 0.9),
             mgp = c(2.8, 0.7, 0), las = 1, cex = 0.88,
             col.axis = "#354655", col.lab = "#243649", fg = "#8e9ba5", bty = "l")
  on.exit(par(old))
  bounds <- range(c(0, values, upper), finite = TRUE)
  if (diff(bounds) == 0) bounds <- bounds + c(0, 1)
  years <- range(years)
  if (diff(years) == 0) years <- years + c(-0.5, 0.5)
  plot(years, bounds, type = "n", xlab = "Year", ylab = label, xaxt = "n")
  ticks <- pretty(years, n = 4)
  ticks <- ticks[ticks >= years[1] & ticks <= years[2] & ticks == floor(ticks)]
  axis(1, at = ticks, labels = ticks)
  abline(h = axTicks(2), col = "#e7ebee", lwd = 0.8)
  if (!is.null(reference)) abline(h = reference / scale, col = "#89949d", lty = 3)
  for (i in seq_along(series)) {
    rows <- series[[i]]
    lines(vapply(rows, function(row) row$year, numeric(1)),
          vapply(rows, function(row) row[[field]], numeric(1)) / scale,
          type = if (names(series)[i] %in% points) "p" else "o",
          pch = symbols[i], cex = 0.5, col = colours[i], lty = line_types[i], lwd = 1.8)
  }
  if (!is.null(panel_title)) mtext(panel_title, side = 3, line = 2.6, cex = 0.95, font = 2)
  legend("top", names(series), col = colours, lty = ifelse(names(series) %in% points, NA, line_types),
         pch = symbols, lwd = 1.8, ncol = min(2, length(series)), inset = c(0, -0.20),
         bty = "n", xpd = NA, cex = 0.80)
}

report_panels <- function(code) {
  old <- par(mfrow = c(1, 2))
  on.exit(par(old))
  eval(substitute(code), parent.frame())
}

report_annual <- function(rows) {
  if (!report_has(rows, "year")) return(list())
  years <- sort(unique(vapply(rows, function(row) row$year, numeric(1))))
  lapply(years, function(year) {
    selected <- Filter(function(row) row$year == year, rows)
    list(year = year, observations = length(selected),
         hooks = sum(vapply(selected, function(row) row$hooks, numeric(1))),
         catch_n = sum(vapply(selected, function(row) row$catch_n, numeric(1))))
  })
}

report_data_plot <- function(rows, catch = NULL, field = "hooks") {
  annual <- report_annual(rows)
  if (field == "hooks") {
    annual <- lapply(annual, function(row) { row$effort <- row$hooks / 1e6; row })
    first <- list(Effort = annual)
    label <- "Effort (million hooks)"
    field <- "effort"
  } else {
    first <- list(Records = annual)
    label <- "Released records"
  }
  report_panels({
    report_plot(first, field, label)
    if (length(catch)) report_plot(list(Catch = catch), "catch_t", "Catch (t/y)") else {
      report_plot(list(Fish = annual), "catch_n", "Catch (fish)")
    }
  })
}


report_pairs_check <- function(rows) {
  years <- if (report_has(rows, "year")) vapply(rows, function(row) row$year, numeric(1)) else numeric()
  unique_years <- length(years) > 0L && !anyDuplicated(years)
  consecutive <- length(years) > 0L && all(diff(years) == 1)
  positive <- report_has(rows, "index") && all(vapply(rows, function(row) row$index > 0, logical(1)))
  catch <- report_has(rows, "catch_t") && all(vapply(rows, function(row) row$catch_t >= 0, logical(1)))
  c(if (unique_years && consecutive) "years unique and consecutive" else "Review: annual join",
    if (positive) "index values positive" else "Review: index values",
    if (catch) "catches non-negative" else "Review: catch values")
}

report_rate_series <- function(rows) {
  rates <- lapply(c("standardised_cpue", "nominal_cpue"), function(field) {
    lapply(rows, function(row) list(year = row$year, cpue = row[[field]]))
  })
  setNames(rates, c("Standardised", "Nominal"))
}

report_rate_plot <- function(rows, label = NULL, upper = NULL) {
  if (report_has(rows, "standardised_cpue") && report_has(rows, "nominal_cpue")) {
    rates <- report_rate_series(rows)
    if (!is.null(label)) attr(rates, "panel_title") <- label
    report_plot(rates, "cpue", "Fish per 1,000 hooks", upper = upper)
  } else {
    report_plot(setNames(list(rows), if (is.null(label)) "Saved index" else label), "index", "Relative CPUE")
  }
}

report_fit_status <- function(row) {
  required <- c("balance_check", "feasibility_check", "gradient_check", "convergence", "boundary_fit")
  recorded <- vapply(required, function(field) !is.null(row[[field]]), logical(1))
  if (!any(recorded)) return("Not recorded")
  flags <- character()
  for (field in c("balance_check", "feasibility_check", "gradient_check", "catch_check")) {
    if (!is.null(row[[field]]) && row[[field]] != "Pass") flags <- c(flags, paste(gsub("_check$", "", field), row[[field]]))
  }
  if (isTRUE(row$boundary_fit)) flags <- c(flags, "search boundary")
  if (!is.null(row$convergence) && row$convergence != 0) flags <- c(flags, paste("convergence", row$convergence))
  if (length(flags)) paste("Review:", paste(flags, collapse = "; ")) else if (all(recorded)) "Pass" else "Partial record"
}

report_record <- function(record) {
  report_raw(html = '<footer class="report-record">',
             typst = '#block(above: 12pt, width: 100%, stroke: (top: 0.5pt + rgb("#dce3e8")), inset: (top: 5pt))[\n#set text(size: 7.5pt, fill: rgb("#7a8794"))')
  links <- if (report_is_html()) {
    c("[Saved results](report-data.json)", "[Run record](record.json)")
  } else "Saved files: report-data.json · record.json"
  for (field in c("analysis_source", "source")) {
    source <- record[[field]]
    if (!is.null(source$repository) && !is.null(source$commit)) {
      label <- if (field == "analysis_source") "Code" else "Workflow"
      links <- c(links, paste0("[", label, " ", substr(source$commit, 1, 8), "](",
        sub("/$", "", source$repository), "/commit/", source$commit, ")"))
    }
  }
  image <- record$software$container
  if (is.null(image)) image <- record$software$image
  image_url <- record$software$container_url
  if (is.null(image_url)) image_url <- record$software$package_url
  if (!is.null(image)) {
    digest <- sub(".*(?:@sha256:|^sha256:)", "", image, perl = TRUE)
    label <- paste0("Image ", substr(digest, 1, 12))
    links <- c(links, if (!is.null(image_url)) paste0("[", label, "](", image_url, ")") else label)
  }
  cat(paste(links, collapse = " · "), ".\n\n", sep = "")
  sources <- record$data_source$sources
  if (length(sources)) {
    urls <- unique(unlist(lapply(sources, `[[`, "url")))
    provider <- record$data_source$provider
    if (is.null(provider) && any(grepl("wcpfc.int", urls, fixed = TRUE))) provider <- "WCPFC/SPC public statistics"
    if (!is.null(provider)) cat("Data: ", provider, ". ", sep = "")
    if (length(urls)) cat(paste(vapply(seq_along(urls), function(i) paste0("[Source ", i, "](", urls[i], ")"), character(1)), collapse = " · "), ".", sep = "")
    cat("\n\n")
  } else if (!is.null(record$data_source$provider)) cat("Data: ", record$data_source$provider, ".\n\n", sep = "")
  report_raw(html = "</footer>", typst = "]")
}

render_saved_report <- function(root, job, folder) {
  if (!grepl("^[a-z][a-z0-9_]*$", job)) stop("Invalid job key")
  # A failed rerender must not leave an earlier success receipt in place.
  unlink(file.path(folder, "rendering.json"))
  require_container()
  for (package in c("jsonlite", "knitr", "rmarkdown")) {
    if (!requireNamespace(package, quietly = TRUE)) stop("Rendering requires R package: ", package)
  }
  declared <- unlist(jsonlite::fromJSON(file.path(root, "SOURCE.json"), simplifyVector = FALSE)$jobs,
                     use.names = FALSE)
  if (!job %in% declared) stop("JOB must name a job declared in SOURCE.json")
  timeout <- suppressWarnings(as.numeric(Sys.getenv("TIMEOUT", "300")))
  if (length(timeout) != 1L || !is.finite(timeout) || timeout <= 0) stop("TIMEOUT must be a positive number of seconds")
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) stop("Quarto is required to render saved results")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  folder <- normalizePath(folder, mustWork = TRUE)
  data_path <- file.path(folder, "report-data.json")
  if (!file.exists(data_path)) {
    input_paths <- file.path(folder, c("result.json", "record.json"))
    if (!all(file.exists(input_paths))) stop("Provide report-data.json with exactly result and record")
    json <- vapply(input_paths, function(path) paste(readLines(path, warn = FALSE), collapse = "\n"), character(1))
    writeLines(paste0('{"result":', json[[1]], ',"record":', json[[2]], '}'), data_path, useBytes = TRUE)
  }
  payload <- jsonlite::fromJSON(data_path, simplifyVector = FALSE)
  if (!is.list(payload) || length(payload) != 2L || !setequal(names(payload), c("result", "record")) ||
      !is.list(payload$result) || !is.list(payload$record)) {
    stop("report-data.json must contain exactly the object members result and record")
  }
  sha256 <- function(path) {
    output <- system2("sha256sum", c("--", shQuote(path)), stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(output, "status")) || !length(output) || !grepl("^[a-f0-9]{64} ", output[[1]])) {
      stop("Cannot calculate SHA256 for ", path)
    }
    substr(output[[1]], 1L, 64L)
  }
  original_data_hash <- sha256(data_path)
  formal <- job %in% c("cpue_report", "assessment_report", "mse_report")
  source_relative <- if (formal) file.path("jobs", job, "report.qmd") else "reports/results.qmd"
  source_path <- file.path(root, source_relative)
  if (!file.exists(source_path)) stop("Missing presentation source: ", source_relative)
  copy_source <- function(from, to) {
    if (!identical(normalizePath(from, mustWork = TRUE), normalizePath(to, mustWork = FALSE)) &&
        !file.copy(from, to, overwrite = TRUE)) stop("Cannot preserve rendering source: ", from)
  }
  copy_source(source_path, file.path(folder, "report.qmd"))
  copy_source(file.path(root, "R/render.R"), file.path(folder, "report-view.R"))
  if (!formal) {
    writeLines(job, file.path(folder, "report-job.txt"))
  }
  temporary <- tempfile("saved-result-quarto-")
  dir.create(temporary)
  variables <- c("XDG_CACHE_HOME", "XDG_DATA_HOME", "XDG_CONFIG_HOME")
  previous <- Sys.getenv(variables, unset = NA_character_)
  on.exit({
    for (name in variables) {
      if (is.na(previous[[name]])) Sys.unsetenv(name) else do.call(Sys.setenv, setNames(list(previous[[name]]), name))
    }
    unlink(temporary, recursive = TRUE)
  }, add = TRUE)
  for (i in seq_along(variables)) do.call(Sys.setenv, setNames(list(file.path(temporary, as.character(i))), variables[i]))
  previous_directory <- setwd(folder)
  on.exit(setwd(previous_directory), add = TRUE)
  command <- function(arguments, log = NULL) {
    output <- system2(quarto, shQuote(arguments), stdout = TRUE, stderr = TRUE, timeout = timeout)
    if (!is.null(log)) writeLines(output, log, useBytes = TRUE)
    if (!is.null(attr(output, "status")) && attr(output, "status") != 0L) {
      stop("Quarto failed: ", paste(tail(output, 30L), collapse = "\n"))
    }
    paste(output, collapse = "\n")
  }
  version <- command("--version")
  typst_version <- command(c("typst", "--version"))
  if (!grepl("typst [0-9]+\\.[0-9]+\\.[0-9]+", typst_version, ignore.case = TRUE)) stop("Cannot verify Typst version")
  command(c("render", "report.qmd", "--to", "html", "--output", "report.html", "--no-clean"), "report-html.log")
  command(c("render", "report.qmd", "--to", "typst", "--output", "report.pdf", "--no-clean"), "report-typst.log")
  required <- c("report.html", "report.pdf", "report.qmd", "report-data.json", "report.typ")
  if (!all(file.exists(required))) stop("Quarto omitted required artifacts: ", paste(required[!file.exists(required)], collapse = ", "))
  connection <- file("report.pdf", "rb")
  signature <- readBin(connection, "raw", n = 5L)
  close(connection)
  if (!identical(rawToChar(signature), "%PDF-")) stop("Quarto did not produce a PDF document")
  if (!identical(sha256("report-data.json"), original_data_hash)) stop("Rendering changed the saved input envelope")
  markdown <- list.files(pattern = "^report.*\\.md$")
  if (!length(markdown)) stop("Quarto did not preserve generated Markdown")
  figures <- list.files("report_files", recursive = TRUE, full.names = TRUE, all.files = TRUE, no.. = TRUE)
  figures <- figures[!dir.exists(figures)]
  typst <- paste(readLines("report.typ", warn = FALSE), collapse = "\n")
  images <- regmatches(typst, gregexpr('image\\("[^"]+"', typst))[[1]]
  if (length(images) && !identical(images, character())) {
    images <- sub('^image\\("', "", sub('"$', "", images))
    if (!all(file.exists(images))) stop("Typst source references a missing retained figure")
  }
  artifacts <- unique(c(required, markdown, figures, "report-html.log", "report-typst.log",
                        "report-view.R", if (!formal) "report-job.txt",
                        if (file.exists("report-watermark.svg")) "report-watermark.svg"))
  hashes <- setNames(lapply(artifacts, sha256), artifacts)
  receipt <- list(engine = "Quarto", version = version, calculation = "R", quarto_executed = TRUE,
    source = source_relative, presentation_source = source_relative, execution_engine = "knitr",
    plot_generator = "R from saved results", models_refitted = FALSE, simulations_repeated = FALSE,
    formats = list("html", "typst"), view = "report.pdf", pdf_engine = "Typst", pdf_engine_version = typst_version,
    job = job, timeout_seconds = timeout, input_sha256 = list("report-data.json" = original_data_hash),
    presentation_source_sha256 = sha256(source_path),
    software = list(R = R.version.string, Quarto = version, Typst = typst_version,
      jsonlite = as.character(utils::packageVersion("jsonlite")), knitr = as.character(utils::packageVersion("knitr")),
      rmarkdown = as.character(utils::packageVersion("rmarkdown")), image = Sys.getenv("PAPER_RUNTIME_IMAGE")),
    commands = list("quarto render report.qmd --to html --output report.html --no-clean",
                    "quarto render report.qmd --to typst --output report.pdf --no-clean"),
    artifacts = unname(as.list(artifacts)), artifact_sha256 = hashes)
  jsonlite::write_json(receipt, "rendering.json", auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)
  invisible(receipt)
}
