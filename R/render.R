# Present saved results only; calculation modules are never sourced here.
report_scalar <- function(value) {
  if (is.null(value)) return("")
  if (is.numeric(value) && length(value) == 1L) {
    return(format(signif(value, 4), trim = TRUE, scientific = abs(value) > 0 && abs(value) < 0.001))
  }
  if (length(value) == 1L && !is.list(value)) return(as.character(value))
  as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", digits = NA))
}

# formatted = TRUE keeps text values exactly as given (already rounded for display).
report_table <- function(rows, columns = NULL, limit = NULL, formatted = FALSE) {
  cat("\n\n")
  if (!length(rows)) { cat("No saved rows are available.\n\n"); return(invisible(NULL)) }
  if (is.null(columns)) {
    fields <- unique(unlist(lapply(rows, names)))
    columns <- setNames(gsub("_", " ", fields), fields)
  }
  if (!is.null(limit)) rows <- head(rows, limit)
  columns_values <- lapply(names(columns), function(field) report_column(lapply(rows, `[[`, field), formatted))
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
report_column <- function(values, formatted = FALSE) {
  number <- vapply(values, function(value) is.numeric(value) && length(value) == 1L && is.finite(value), logical(1))
  empty <- vapply(values, is.null, logical(1))
  text <- vapply(values, report_scalar, character(1))
  plain <- grepl("^-?[0-9]+(\\.[0-9]+)?$", text)
  if (!formatted && any(!empty) && all(plain | empty)) {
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
report_notice <- "Teaching example with public data; not management advice"
report_kinds <- list(
  data = list(label = "Data step", accent = "#2f6b4f", tint = "#eef5f0"),
  analysis = list(label = "Analysis note", accent = "#17688a", tint = "#eef4f7"),
  summary = list(label = "Comparison note", accent = "#6b4f8a", tint = "#f3f0f7"),
  report = list(label = "Stage report", accent = "#1f3a5f", tint = "#eef2f7"))

report_kind <- function(job) {
  if (job %in% c("submission", "qc", "database", "extract")) return("data")
  if (job %in% c("cpue_summary", "assessment_summary", "mse_summary")) return("summary")
  if (job %in% c("cpue_report", "assessment_report", "mse_report")) return("report")
  "analysis"
}

report_is_html <- function() isTRUE(knitr::is_html_output())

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
# Round-off quantities (gradients, balance errors) need one significant figure only.
report_small <- function(value) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) return(report_scalar(value))
  format(signif(value, 1), trim = TRUE, scientific = abs(value) > 0 && abs(value) < 0.001)
}
report_words <- function(n) if (n >= 1 && n <= 10 && n == round(n)) c("one", "two", "three", "four", "five", "six",
  "seven", "eight", "nine", "ten")[n] else format(n, big.mark = ",")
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
  data <- if (nzchar(years)) paste(years_label, years) else
    if (!is.null(record$snapshot)) paste("Data to", record$snapshot) else NULL
  if (kind == "report") return(report_title_block(style, title, record, data, subtitle))
  line <- paste(c(record$owner, record$run_id, data), collapse = " · ")
  html <- paste0(report_notice_html(),
    '<header class="report-head kind-', kind, '"><p class="kind">', report_escape_html(style$label), "</p>",
    "<h1>", report_escape_html(title), "</h1>",
    if (nzchar(line)) paste0('<p class="meta">', report_escape_html(line), "</p>"), "</header>")
  label <- paste0('#text(size: 8pt, weight: "bold", fill: rgb("', style$accent, '"), ',
                  report_typst_string(style$label), ")")
  heading <- paste0('#text(size: 15pt, weight: "bold", ', report_typst_string(title), ")")
  meta <-
    if (nzchar(line)) paste0(' \\ #text(size: 8.5pt, fill: rgb("#5d6b78"), ', report_typst_string(line), ")") else ""
  typst <- switch(kind,
    data = paste0("#block(width: 100%, below: 12pt)[", label, " \\ ", heading, meta,
                  '\n#v(-3pt)\n#line(length: 100%, stroke: 1.4pt + rgb("', style$accent, '"))]'),
    analysis = paste0('#block(width: 100%, below: 12pt, inset: (left: 9pt, y: 4pt), stroke: (left: 3pt + rgb("',
                      style$accent, '")))[', label, " \\ ", heading, meta, "]"),
    summary = paste0('#block(width: 100%, below: 12pt, inset: (x: 10pt, y: 8pt), radius: 3pt, fill: rgb("',
                     style$tint, '"))[', label, " \\ ", heading, meta, "]"))
  report_raw(html = html, typst = paste0(report_typst_setup(style, title, record), "\n", typst))
}

# The one statement of what these pages are: a quiet line at the top of every page.
report_notice_html <- function() paste0('<p class="demo-strip">', report_escape_html(report_notice), "</p>")

# PDF title and author, running page header and heading style.
report_typst_setup <- function(style, title, record) {
  paste0("#set document(title: ", report_typst_string(title),
    if (!is.null(record$owner)) paste0(", author: ", report_typst_string(record$owner)), ")\n",
    '#set page(header: align(right, text(size: 7pt, fill: rgb("#7a8794"), ',
    report_typst_string(report_notice), ")))\n",
    "#set par(justify: false)\n",
    '#show heading: it => block(above: 10pt, below: 5pt, text(size: 10.5pt, weight: "bold", fill: rgb("',
    style$accent, '"), it.body))')
}

report_title_block <- function(style, title, record, data, audience) {
  cells <- list("Prepared by" = record$owner, "Job" = record$title, "Run" = record$run_id,
                "Data" = sub("^Data ", "", data %||% ""), "Date" = report_date(record))
  cells <- cells[vapply(cells, function(value) !is.null(value) && nzchar(value), logical(1))]
  html <- paste0(report_notice_html(),
    '<header class="report-head kind-report">',
    "<h1>", report_escape_html(title), "</h1>",
    if (!is.null(audience)) paste0('<p class="subtitle">', report_escape_html(audience), "</p>"),
    '<dl class="report-meta">',
    paste0("<div><dt>", names(cells), "</dt><dd>", report_escape_html(unlist(cells)), "</dd></div>", collapse = ""),
    "</dl></header>")
  grid <- paste0("[", '#text(size: 7.5pt, fill: rgb("#5d6b78"), ', report_typst_string(names(cells)),
                 ') \\ #text(size: 9pt, ',
                 vapply(unlist(cells), report_typst_string, character(1)), ")]", collapse = ", ")
  typst <- paste0(
    '#text(size: 16pt, weight: "bold", ', report_typst_string(title), ")\n",
    if (!is.null(audience)) paste0('\\ #text(size: 10pt, fill: rgb("#5d6b78"), ',
                                   report_typst_string(audience), ")\n") else "",
    '#v(2pt)\n#line(length: 100%, stroke: 1.2pt + rgb("', style$accent, '"))\n#v(-4pt)\n',
    "#grid(columns: (", paste(rep("1fr", length(cells)), collapse = ", "), "), column-gutter: 8pt, ", grid, ")\n",
    '#v(-4pt)\n#line(length: 100%, stroke: 0.5pt + rgb("', style$accent, '"))\n#v(4pt)')
  report_raw(html = html, typst = paste0(report_typst_setup(style, title, record), "\n", typst))
}

# Numbered findings at the top of a stage report.
report_summary <- function(items) {
  items <- items[nzchar(items)]
  if (!length(items)) return(invisible(NULL))
  report_section("Summary")
  cat(paste0(seq_along(items), ". ", items, collapse = "\n"), "\n\n", sep = "")
}

# Short caption under a figure or table, in smaller type.
report_caption <- function(text) {
  if (!length(text) || !nzchar(text)) return(invisible(NULL))
  report_raw(html = paste0('<p class="caption">', report_escape_html(text), "</p>"),
             typst = paste0('#block(above: 2pt, below: 8pt, text(size: 8pt, fill: rgb("#4d5b68"), ',
                            report_typst_string(text), "))"))
}

# The workflow sets the hooks of the first submitted record to zero to show the
# return step; this copy holds the released values again.
report_resubmission <- function(sets, record) {
  row <- if (length(sets)) sets[[1]] else NULL
  if (is.null(row) || !is.numeric(row$hooks)) {
    return("This is the second submission. In the first, one record had zero hooks; quality checking returned it and the provider resent the published values.")
  }
  strata <- unlist(record$data_source$reference_strata)
  where <- if (!length(strata) || is.null(row$stratum)) "" else if (row$stratum %in% strata)
    " The record is in one of the strata used for CPUE." else
    paste0(" The record is outside the ", report_words(length(strata)),
           " strata used for CPUE, so the indices do not depend on it.")
  paste0("This is the second submission. In the first, the record",
    if (!is.null(row$stratum) && !is.null(row$year)) paste0(" for ", row$stratum, ", ", row$year) else "",
    " had zero hooks (set for this example); quality checking returned it and the provider resent the published value, ",
    report_number(round(row$hooks)), " hooks.", where)
}

# A one-row table of the few numbers a reader needs; labels carry the units.
# Numbers are formatted one by one; text is shown as given.
report_key <- function(values) {
  values <- values[!vapply(values, function(value) is.null(value) || identical(value, ""), logical(1))]
  if (!length(values)) return(invisible(NULL))
  fields <- paste0("k", seq_along(values))
  report_table(list(setNames(lapply(values, function(value) {
    if (!is.numeric(value)) return(value)
    if (abs(value) > 0 && abs(value) < 0.001) report_number(value, 3) else
      report_column(list(value), formatted = TRUE)$text
  }), fields)),
               setNames(names(values), fields), formatted = TRUE)
}

# Checks that the saved results support. A run that failed has no report, so its
# exit status is left to the run record.
report_checks <- function(record, items = character()) {
  parts <- items[nzchar(items)]
  if (!length(parts)) return(invisible(NULL))
  report_section("Checks")
  report_p(report_upper_first(paste(parts, collapse = "; ")), ".")
}

# "Run 09 (round 1)" reads as "Run 09"; later rounds stay visible.
report_run_label <- function(run_id) if (is.null(run_id)) NULL else sub("\\s*\\(round 1\\)$", "", run_id)

report_inputs <- function(record) {
  inputs <- record$inputs
  if (!length(inputs)) return(invisible(NULL))
  items <- vapply(names(inputs), function(key) {
    input <- inputs[[key]]
    title <- if (is.null(input$title)) gsub("_", " ", key) else input$title
    # Inside the brackets "Run 09 (round 2)" reads as "Run 09, round 2".
    run <- if (is.null(input$run_id)) NULL else
      sub("^(.*\\S)\\s*\\(([^()]*)\\)$", "\\1, \\2", report_run_label(input$run_id))
    detail <- c(input$owner, run)
    if (length(detail)) paste0(title, " (", paste(detail, collapse = ", "), ")") else title
  }, character(1))
  report_p("*Inputs:* ", paste(items, collapse = "; "), ".")
}

report_next <- function(text) {
  report_section("Next step")
  report_p(text)
}

report_series_rows <- function(result) {
  rows <- if (!is.null(result$sets)) result$sets else
    if (!is.null(result$rows) && is.list(result$rows)) result$rows else result$annual
  if (is.null(rows) && !is.null(result$series)) rows <-
    if (report_has(result$series, "year")) result$series else result$series[[1]]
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
  report_p("Data: ", paste(c(scope, years)[nzchar(c(scope, years))], collapse = ", "),
           ". The public records are aggregated by fleet, cell and quarter, so there are no vessel effects.")
}

report_public <- function(record, result) {
  !is.null(record$data_source) &&
    (!is.null(record$data_source$cpue_scope) || identical(result$data_kind, "public-wcpfc"))
}

# ---- Data steps -------------------------------------------------------------

# Plain names for the saved quality-check labels; unknown labels are shown as saved.
report_check_label <- function(label) {
  plain <- c("Non-negative released catch" = "Catch not negative",
             "Unique aggregate source-row IDs" = "No duplicate records",
             "Unique observation IDs" = "No duplicate records")
  if (is.character(label) && length(label) == 1L && label %in% names(plain)) plain[[label]] else label
}

report_data_view <- function(job, result, record) {
  if (job %in% c("submission", "extract")) {
    sets <- result$sets
    annual <- report_annual(sets)
    hooks <- if (length(annual)) sum(vapply(annual, function(row) row$hooks, numeric(1))) / 1e6 else NULL
    strata <- if (length(sets) && !is.null(sets[[1]]$stratum))
      length(unique(unlist(lapply(sets, `[[`, "stratum")))) else NULL
    metadata <- result$metadata
    report_section("Purpose")
    if (job == "submission") {
      report_p("The data provider sends longline catch and effort records, with annual catch totals, for checking before they are stored.")
      if (any(grepl("resubmit", unlist(record$log), ignore.case = TRUE))) report_p(report_resubmission(sets, record))
    } else {
      report_p("Select, with saved SQL, the records used to estimate CPUE and the annual catches used by the assessment.")
    }
    report_section("Data")
    scope <- if (job == "extract") report_scope_text(record) else NULL
    report_p(report_upper_first(report_count(length(sets), "record")),
             if (nzchar(report_years(sets))) paste0(", ", report_years(sets)) else "",
      if (!is.null(scope)) paste0(" (", scope, ")") else "", ". ",
      "Each record gives the hooks set and the albacore caught (number of fish) for one fleet, 5-degree cell and quarter. ",
      if (length(result$catch)) paste0("Annual catches are in tonnes",
        if (!is.null(metadata$catch_scope)) paste0(" (source: ", metadata$catch_scope, ")") else "", ".") else "")
    if (job == "extract") report_p(report_extract_strata(sets))
    report_data_plot(sets, if (job == "extract") result$catch else NULL, field = "hooks")
    report_key(list(Records = length(sets), Years = report_years(sets), "Total hooks (million)" = hooks,
      Strata = strata, "Catch years" = if (length(result$catch)) report_years(result$catch) else NULL))
    report_next(if (job == "submission") "The data curator checks the records." else
      "CPUE analyses A and B use the records; the assessment input steps use the annual catches.")
  } else if (job == "qc") {
    report_section("Purpose")
    report_p("Check the submitted records before they are stored. Any record that fails goes back to the provider for correction.")
    report_section("Checks applied")
    report_table(lapply(result$checks, function(row) { row$check <- report_check_label(row$check); row }),
                 c(check = "Check", result = "Result"))
    returned <- unlist(result$returned)
    passed <- length(result$checks) &&
      all(vapply(result$checks, function(row) identical(row$result, "Pass"), logical(1)))
    report_p(if (length(returned)) paste0(report_upper_first(report_count(length(returned), "record")),
                                          " failed on first submission (zero hooks, set for this example) and went back to the provider (",
        paste(returned, collapse = ", "), "). ")
        else "No record was returned. ",
      if (passed) "The resubmitted data passed every check. " else "Some checks did not pass; see the table. ",
      report_upper_first(report_count(result$rows, "record")), " were accepted. ",
      "Reported zero catches are kept; suppressed cells are not treated as zero catch.")
    report_key(list("Accepted records" = result$rows, "Returned for correction" = length(returned)))
    report_next("The accepted records go into the database snapshot.")
  } else {
    report_section("Purpose")
    report_p("Load the accepted records and the annual catches into a fixed database snapshot, so every later step reads exactly the same data.")
    report_section("Data")
    fleets <- unlist(result$fleets)
    years <- if (!is.null(result$first_year) && !is.null(result$last_year)) paste0(result$first_year, "–",
      result$last_year) else NULL
    report_p("The snapshot holds ", report_count(result$rows, "record"),
      if (!is.null(years)) paste0(" for ", years) else "",
      if (length(fleets)) paste0(" (flag ", paste(fleets, collapse = ", "), ")") else "",
      " and the annual catch series in tonnes.", report_strata_by_year(result$annual))
    report_panels({
      report_plot(list(Records = result$annual), "observations", "Records")
      report_plot(list(Catch = result$annual), "catch_t", "Stock-wide catch (t)")
    })
    report_key(list(Records = result$rows, Years = years,
      Strata = if (length(result$strata)) length(result$strata) else NULL))
    report_next("The data analyst extracts the CPUE records with saved SQL.")
  }
}

# Strata fished per year, from the saved per-stratum record counts: the spread of
# fishing is the context for any fixed-strata CPUE.
report_strata_by_year <- function(annual) {
  if (!length(annual) || is.null(annual[[1]]$strata)) return("")
  fished <- vapply(annual, function(row) sum(unlist(row$strata) > 0), numeric(1))
  years <- vapply(annual, function(row) row$year, numeric(1))
  peak <- which.max(fished); n <- length(fished)
  paste0(" The number of cell–quarter strata fished was ", fished[1], " in ", years[1],
         if (peak > 1L && peak < n) paste0(", ", fished[peak], " at its peak in ", years[peak], ",") else "",
         " and ", fished[n], " in ", years[n], ".")
}

# The extract keeps a fixed set of strata; say which, and whether each has records in every year.
report_extract_strata <- function(sets) {
  if (!length(sets) || is.null(sets[[1]]$stratum)) return("")
  strata <- sort(unique(unlist(lapply(sets, `[[`, "stratum"))))
  years <- unique(unlist(lapply(sets, `[[`, "year")))
  every <- all(vapply(strata, function(stratum) {
    setequal(years, unlist(lapply(Filter(function(row) row$stratum == stratum, sets), `[[`, "year")))
  }, logical(1)))
  paste0("The saved SQL keeps ", report_words(length(strata)), " cell–quarter strata",
         if (every) ", each with records in every year" else "", ": ",
         paste(gsub("_", " ", strata, fixed = TRUE), collapse = ", "), ".")
}

# ---- Analysis notes ---------------------------------------------------------

report_cpue_method <- function(analyses) {
  first <- analyses[[1]]
  methods <- unique(unlist(lapply(analyses, `[[`, "method")))
  strata <- length(first$weights)
  reference <- first$normalisation$reference_year
  plain <- vapply(methods, report_method_words, character(1))
  report_p(if (length(analyses) > 1L && length(methods) == length(analyses))
    paste0(paste0("Index ", sub("CPUE analysis ", "", names(analyses), fixed = TRUE), ": ", plain, ".", collapse = " "),
           " Both use log(hooks) as an offset. ")
           else if (length(methods)) paste0(paste(plain, collapse = "; "), ", with log(hooks) as an offset. ") else "",
    "The index for each year is the average predicted catch per 1,000 hooks over the ",
    if (strata > 0) paste(report_words(strata), "fixed strata") else "fixed strata", ", each given equal weight. ",
    "Nominal CPUE is shown for comparison (nominal = 1,000 × annual fish / annual hooks). ",
    "The relative index passed to assessment equals 1 in its first year",
    if (!is.null(reference)) paste0(" (", reference, ")") else "", ".")
  creep <-
    vapply(analyses, function(x) if (is.numeric(x$effort_creep_per_year)) x$effort_creep_per_year else 0, numeric(1))
  if (any(creep > 0)) {
    chosen <- analyses[[which(creep > 0)[1]]]
    rate <- max(creep); reference_year <- chosen$effort_creep_reference_year
    last_year <- if (report_has(chosen$series, "year")) tail(chosen$series, 1)[[1]]$year else NULL
    report_p(if (length(analyses) > 1L) paste0("Index ", paste(sub("CPUE analysis ", "", names(analyses)[creep > 0],
      fixed = TRUE), collapse = ", "), " assumes ") else "This index assumes ",
      "effort creep of ", report_number(100 * rate), "% a year: each hook is taken to catch ",
      report_number(100 * rate), "% more than a hook set a year earlier",
      if (is.numeric(reference_year) && is.numeric(last_year)) paste0(", so a hook in ", last_year, " counts as ",
        report_fixed((1 + rate)^(last_year - reference_year)),
        " hooks of ", reference_year, ". Its standardised CPUE is per 1,000 hooks of ", reference_year,
        " fishing power") else "",
      ". The rate is assumed, not estimated; it makes the index fall about ", report_number(100 * rate),
      "% a year faster than it would without creep.")
  }
  thresholds <- vapply(analyses, function(x) if (is.null(x$min_hooks)) 0 else x$min_hooks, numeric(1))
  if (any(thresholds > 0)) {
    report_p("Effort filter: records with fewer than ", report_number(max(thresholds)), " hooks were dropped",
             if (length(analyses) > 1L)
               paste0(" (", paste(names(analyses)[thresholds > 0], collapse = ", "), ")") else "", ".")
  }
}

# "Quasipoisson GLM: year + quarter" reads as "Quasi-Poisson GLM with year and quarter effects".
report_method_words <- function(method) {
  method <- sub("Quasipoisson", "Quasi-Poisson", method, fixed = TRUE)
  if (!grepl(": ", method, fixed = TRUE)) return(method)
  paste0(sub(": .*$", "", method), " with ",
         gsub(" + ", " and ", sub("^[^:]*: ", "", method), fixed = TRUE), " effects")
}

report_cpue_diagnostics <- function(analyses) {
  converged <- unlist(lapply(analyses, `[[`, "converged"))
  iterations <- unlist(lapply(analyses, `[[`, "iterations"))
  df <- unlist(lapply(analyses, `[[`, "residual_degrees_of_freedom"))
  if (!length(converged)) return(character())
  if (!all(converged)) return("Review: a CPUE model did not converge")
  paste0(if (length(analyses) > 1L) "both models converged" else "the model converged",
    if (length(iterations) == length(analyses)) paste0(" in ", paste(iterations, collapse = " and "), " iterations") else "",
    if (length(df) == length(analyses)) paste0(" (", paste(df, collapse = " and "), " residual degrees of freedom)") else "")
}

# The path of the index, not only its end points: lowest year and the last year's change.
report_trend <- function(rows, field = "index") {
  if (!report_has(rows, field) || !report_has(rows, "year") || length(rows) < 3L) return("")
  values <- vapply(rows, function(row) row[[field]], numeric(1))
  years <- vapply(rows, function(row) row$year, numeric(1))
  n <- length(values); low <- which.min(values)
  change <- 100 * (values[n] / values[n - 1L] - 1)
  last <- paste0(report_fixed(values[n]), " in ", years[n], ", ", if (change >= 0) "up " else "down ",
                 report_number(round(abs(change))), "% on ", years[n - 1L])
  if (low == n) paste0("The index is lowest in its last year: ", last, ".") else
    paste0("The index is lowest in ", years[low], " (", report_fixed(values[low]), ") and ", last, ".")
}

# Definition of the dispersion column, given once under the table that shows it.
report_dispersion_note <- function(values) {
  if (!length(unlist(values))) return(invisible(NULL))
  report_caption(paste("Dispersion: Pearson chi-squared / residual degrees of freedom; the quasi-Poisson fit scales",
                       "the Poisson variance by this factor. Values far above 1 mean the counts vary much more than Poisson."))
}

report_cpue_view <- function(job, result, record) {
  letter <- toupper(sub("cpue_", "", job))
  analyses <- setNames(list(result), letter)
  report_section("Purpose")
  report_p(if (letter == "A")
    "Estimate an annual index of albacore catch rate from the extracted longline records, for use in the assessment."
    else paste0("Estimate an alternative catch-rate index with a simpler model and an assumed rise in fishing power",
                if (is.numeric(result$effort_creep_per_year)) paste0(" (effort creep of ",
                  report_number(100 * result$effort_creep_per_year), "% a year)") else "",
           ", to show how much the index depends on these choices."))
  report_section("Method")
  report_cpue_scope(record, result$series)
  report_cpue_method(analyses)
  report_section("Results")
  report_rate_plot(result$series)
  if (report_has(result$series, "nominal_cpue"))
    report_caption("Standardised CPUE (solid) and nominal CPUE (dashed), fish per 1,000 hooks.")
  final <- if (report_has(result$series, "index")) tail(result$series, 1)[[1]] else NULL
  dropped <- if (is.numeric(result$sets_excluded) && result$sets_excluded > 0) result$sets_excluded else NULL
  report_key(setNames(list(result$sets_used, dropped, final$index,
                           if (is.numeric(result$dispersion)) report_number(round(result$dispersion)) else NULL),
    c("Records used", "Records dropped", if (is.null(final$year)) "Final-year index" else
      paste0("Index ", final$year, " (", report_reference_year(result), " = 1)"), "Dispersion")))
  report_dispersion_note(result$dispersion)
  report_p(report_trend(result$series))
  report_checks(record, report_cpue_diagnostics(analyses))
  if (identical(result$converged, FALSE)) report_p("**Review:** the CPUE model did not converge.")
  report_next(paste0("Index ", letter, " goes to Prepare inputs ", letter, " and to the CPUE comparison."))
}

report_reference_year <- function(analysis) {
  year <- analysis$normalisation$reference_year
  if (is.null(year) && report_has(analysis$series, "year")) year <- analysis$series[[1]]$year
  if (is.null(year)) "first year" else as.character(year)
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
    report_plot(list(Catch = rows), "catch_t", "Stock-wide catch (t)")
  })
  final <- if (length(rows)) tail(rows, 1)[[1]] else NULL
  report_key(list("Years paired" = length(rows), Years = report_years(rows),
    "Final-year index" = final$index,
    "Final-year catch (t)" = if (is.numeric(final$catch_t)) round(final$catch_t) else NULL))
  if (report_public(record, result))
    report_p("The catch rates come from one fleet and the catches from the whole stock. They are paired here only to show the workflow.")
  report_checks(record, report_pairs_check(rows))
  report_next(paste0("Assessments ", letter, "1 and ", letter, "2 read this file."))
}

report_fit_checks <- function(row) {
  status <- report_fit_status(row)
  if (!identical(status, "Pass")) return(status)
  paste0("converged", if (identical(row$active_bound, "none")) "; K not at a bound" else "")
}

report_assessment_view <- function(job, result, record) {
  letter <- toupper(substr(sub("assessment_", "", job), 1, 1))
  rows <- result$series
  first_year <- if (report_has(rows, "year")) rows[[1]]$year else NULL
  report_section("Purpose")
  report_p("Fit a surplus-production model to CPUE index ", letter,
           " and the annual catches, with the intrinsic growth rate r fixed at ",
           report_number(result$r), " per year.")
  report_section("Method")
  report_p(report_assessment_method(first_year), " Catches are in tonnes.")
  report_section("Results")
  fit <- lapply(c("observed_index", "fitted_index"), function(field) {
    lapply(rows, function(row) list(year = row$year, index = row[[field]]))
  })
  names(fit) <- c("Observed CPUE", "Fitted CPUE")
  report_panels({
    report_plot(fit, "index", "Relative CPUE", points = "Observed CPUE")
    report_plot(list(Biomass = rows), "B_over_K", "B/K (start of year)", upper = 1)
  })
  report_caption(paste0("Left: index ", letter, " (points) and the fitted index (line). Right: biomass relative to K."))
  final <- if (length(rows)) tail(rows, 1)[[1]] else NULL
  msy <- if (is.numeric(result$K) && is.numeric(result$r)) result$r * result$K / 4 else NULL
  # Schaefer reference points: B_MSY = K/2 and harvest rate at MSY = r/2.
  relative_harvest <- if (is.numeric(final$harvest_rate) && is.numeric(result$r)) final$harvest_rate / (result$r / 2)
  next_status <- if (is.numeric(result$next_biomass_t) && is.numeric(result$K)) result$next_biomass_t / result$K
  report_key(setNames(list(result$r, if (is.numeric(result$K)) signif(result$K, 3) else NULL,
                           if (is.numeric(msy)) signif(msy, 3) else NULL,
                           if (is.numeric(next_status)) report_fixed(next_status) else NULL,
                           if (is.numeric(relative_harvest)) report_fixed(relative_harvest) else NULL,
                           if (is.numeric(result$log_index_SSE)) report_fixed(result$log_index_SSE, 3) else NULL),
    c("r (per year)", "K (t)", "MSY = rK/4 (t)",
      if (is.null(final$year)) "Final B/K" else paste0("B/K start ", final$year + 1),
      if (is.null(final$year)) "H/H_MSY" else paste0("H/H_MSY ", final$year), "Log-index SS")))
  report_caption(paste("B/K at the start of the year after the last catch, where the MSE starts.",
    "H/H_MSY: harvest rate (catch / start-of-year biomass) divided by r/2. SS: sum of squared log residuals."))
  report_p(report_catch_over_msy(rows, msy), report_residual_runs(rows))
  details <- report_fit_checks(result)
  if (!identical(report_fit_status(result), "Pass") && !is.null(result$balance_residual_t)) details <-
    c(details, paste0("catch balance error ", report_small(result$balance_residual_t), " t",
    if (!is.null(result$balance_tolerance_t)) paste0(" (tolerance ",
      report_small(result$balance_tolerance_t), " t)") else ""))
  if (!identical(report_fit_status(result), "Pass") && !is.null(result$projected_gradient_logK)) details <-
    c(details, paste0("gradient for log K ", report_small(result$projected_gradient_logK),
    if (!is.null(result$gradient_tolerance)) paste0(" (tolerance ",
      report_small(result$gradient_tolerance), ")") else ""))
  if (!is.null(result$active_bound) && !identical(result$active_bound, "none")) details <-
    c(details, paste0("active bound: ", result$active_bound))
  report_checks(record, details)
  report_next("This fit goes to the assessment comparison and to the MSE.")
}

# How often the catch exceeded MSY; zero when no year did.
report_catch_over_msy <- function(rows, msy) {
  if (!is.numeric(msy) || !report_has(rows, "catch_t")) return("")
  above <- sum(vapply(rows, function(row) row$catch_t > msy, logical(1)))
  paste0("Catch was above MSY in ", above, " of ", length(rows), " years. ")
}

# Sign runs of the log residuals (Wald-Wolfowitz runs test): more than two standard
# deviations below the expected number of runs means the fit misses a pattern in the index.
report_residual_runs <- function(rows) {
  residuals <- vapply(rows, function(row) if (is.numeric(row$log_residual)) row$log_residual else NA_real_, numeric(1))
  if (length(residuals) < 4L || anyNA(residuals)) return("")
  signs <- sign(residuals[residuals != 0])
  runs <- length(rle(signs)$lengths)
  positive <- sum(signs > 0); negative <- sum(signs < 0); n <- positive + negative
  expected <- 2 * positive * negative / n + 1
  sd <- sqrt(2 * positive * negative * (2 * positive * negative - n) / (n^2 * (n - 1)))
  few <- is.finite(sd) && sd > 0 && runs < expected - 2 * sd
  paste0("The log residuals form ", runs, " runs of the same sign in ", length(residuals), " years (about ",
    round(expected), " expected if random)",
    if (few) ", so the fit misses part of the index pattern" else "",
    "; the ", rows[[length(rows)]]$year, " residual is ", sprintf("%+.2f", tail(residuals, 1)), ".")
}

# Model description shared by the assessment notes and the assessment report.
report_assessment_method <- function(first_year = NULL) {
  paste0("Schaefer surplus-production model with annual steps. Biomass in ",
         if (is.null(first_year)) "the first year" else first_year,
    " is set equal to the carrying capacity K, so B/K is measured against that starting biomass. ",
    "Only K is estimated, by least squares on the log index; catchability q is estimated in closed form given K.")
}

# ---- MSE: shared text ----------------------------------------------------------

report_mse_first_year <- function(models) {
  years <- unlist(lapply(models, `[[`, "first_year"))
  if (length(years)) min(years) else NULL
}

report_mse_period <- function(models, assumptions) {
  first <- report_mse_first_year(models)
  if (is.null(first) || !is.numeric(assumptions$years)) return("")
  paste0(first, "–", first + assumptions$years - 1)
}

report_msy <- function(model) if (is.numeric(model$r) && is.numeric(model$K)) model$r * model$K / 4 else NA_real_

# The reference catch is the mean catch of the last three assessment years (mse_prepare).
report_mse_reference <- function(models) {
  catches <- unlist(lapply(models, `[[`, "reference_catch_t"))
  msy <- vapply(models, report_msy, numeric(1))
  first <- report_mse_first_year(models)
  if (!length(catches) || length(unique(round(catches))) != 1L) return("")
  text <- paste0("The reference catch, ", report_tonnes(catches[1]), ", is the mean catch of ",
    if (is.null(first)) "the last three assessment years" else paste0(first - 3, "–", first - 1))
  if (anyNA(msy)) return(paste0(text, "."))
  above <- sum(catches[1] > msy)
  where <- if (above == length(msy)) paste0("above MSY in all ", report_words(length(msy)), " cases") else
    if (above == 0) paste0("below MSY in all ", report_words(length(msy)), " cases") else
      paste0("above MSY in ", report_words(above), " of the ", report_words(length(msy)), " cases")
  paste0(text, "; it is ", where, " (MSY ", report_range(msy, report_tonnes), ")",
    if (above == length(msy)) ", so biomass is expected to decline under a constant catch at this level" else "", ".")
}

report_range <- function(values, format = report_fixed) {
  values <- range(values)
  if (identical(format(values[1]), format(values[2]))) format(values[1]) else
    paste0(sub(" t$", "", format(values[1])), "–", format(values[2]))
}

# "r as estimated" or "r reduced by 30% in 2022–2027", from the saved growth multipliers.
report_scenario_text <- function(scenario, first_year = NULL) {
  multipliers <- unlist(scenario$growth_multipliers)
  if (!length(multipliers)) return(as.character(scenario$name %||% ""))
  if (all(multipliers == 1)) return("r as estimated")
  runs <- rle(multipliers)
  ends <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1
  parts <- vapply(which(runs$values != 1), function(i) {
    change <- runs$values[i] - 1
    span <- if (is.null(first_year)) paste0("years ", starts[i], "–", ends[i]) else
      if (starts[i] == ends[i]) first_year + starts[i] - 1 else
        paste0(first_year + starts[i] - 1, "–", first_year + ends[i] - 1)
    paste0("r ", if (change < 0) "reduced" else "raised", " by ",
           report_number(round(100 * abs(change))), "% in ", span)
  }, character(1))
  report_list(parts)
}

report_mse_scenario_list <- function(assumptions, first_year) {
  texts <- vapply(assumptions$scenarios %||% list(), report_scenario_text, character(1), first_year = first_year)
  texts[nzchar(texts)]
}

# "two growth scenarios: r as estimated, or r reduced by 30% in 2022–2027"
report_mse_scenarios <- function(assumptions, first_year) {
  texts <- report_mse_scenario_list(assumptions, first_year)
  if (!length(texts)) return("")
  paste0(report_words(length(texts)), " growth scenario", if (length(texts) > 1L) "s" else "", ": ",
         paste(texts, collapse = if (length(texts) == 2L) ", or " else "; "))
}

report_mse_cap <- function(assumptions) {
  if (is.null(assumptions$maximum_harvest_rate)) return("")
  paste0("Each year's catch is capped at ", report_number(100 * assumptions$maximum_harvest_rate),
         "% of the biomass at the start of that year. ")
}

report_mse_prepare_view <- function(result, record) {
  assumptions <- result$assumptions
  first_year <- report_mse_first_year(result$operating_models)
  start <- paste0("B/K start of ", first_year %||% "trials")
  models <- lapply(result$operating_models, function(model) {
    msy <- report_msy(model)
    list(name = sub("^Assessment ", "", model$name), index = report_case_index(model$name),
         r = if (is.numeric(model$r)) report_fixed(model$r) else NULL,
         K = if (is.numeric(model$K)) report_column(list(signif(model$K, 3)))$text else NULL,
         msy = if (!is.na(msy)) report_column(list(signif(msy, 3)))$text else NULL,
         start = if (is.numeric(model$B) && is.numeric(model$K)) report_fixed(model$B / model$K) else NULL,
         ratio = if (!is.na(msy) && is.numeric(model$reference_catch_t))
           report_fixed(model$reference_catch_t / msy) else NULL,
         reference = if (is.numeric(model$reference_catch_t))
           report_column(list(signif(model$reference_catch_t, 3)))$text else NULL)
  })
  catches <- unlist(lapply(result$operating_models, `[[`, "reference_catch_t"))
  shared <- length(catches) > 0L && length(unique(round(catches))) == 1L
  report_section("Purpose")
  report_p("Set up the operating models for the MSE simulations, so that every harvest control rule is tested on the same simulated stocks and the same random errors.")
  report_section("Operating models")
  report_p("The operating models are the ", report_words(length(models)),
           " fitted assessments. Each keeps its own K, r and q",
    if (!is.null(first_year)) paste0(" and starts from its biomass at the start of ", first_year, ", after the ",
                                     first_year - 1, " catch") else "", ". ",
    "Each year r is multiplied by a lognormal error",
    if (!is.null(assumptions$growth_cv)) paste0(" (CV ", report_number(100 * assumptions$growth_cv), "%)") else "",
    " and the index seen by the rule has a lognormal observation error",
    if (!is.null(assumptions$observation_cv)) paste0(" (CV ",
      report_number(100 * assumptions$observation_cv), "%)") else "", ". ",
    "The rule sets each year's catch from an index that includes that year's observation, so there is no data lag.")
  columns <- c(name = "Model", index = "Index", r = "r (per year)", K = "K (t)", msy = "MSY (t)", start = start,
               ratio = "Reference catch / MSY", reference = "Reference catch (t)")
  if (shared) columns <- columns[names(columns) != "reference"]
  columns <- columns[vapply(names(columns), function(field) any(vapply(models, function(row) !is.null(row[[field]]) &&
    !identical(row[[field]], ""), logical(1))), logical(1))]
  report_table(models, columns, formatted = TRUE)
  report_p(report_mse_reference(result$operating_models))
  scenarios <- assumptions$scenarios %||% list()
  total <- length(models) * length(scenarios) * (assumptions$replicates %||% 0)
  period <- report_mse_period(result$operating_models, assumptions)
  scenario_text <- report_mse_scenario_list(assumptions, first_year)
  report_p("Each rule is tested on ", length(models), " models × ", length(scenarios), " growth scenarios × ",
           assumptions$replicates, " replicates = ",
    total, " trials", if (nzchar(period)) paste0(", ", period) else "", ". ",
    if (length(scenario_text) > 1L) paste0("The growth scenarios are ", report_list(scenario_text), ". ") else "",
    report_mse_seeds(result$error_streams, assumptions))
  streams <- length(result$error_streams)
  report_checks(record, c(if (streams == total) paste0("one saved error stream for each of the ", total, " trials") else
      paste0("Review: ", streams, " saved error streams for ", total, " planned trials"),
    if (any(vapply(result$operating_models, function(model) isTRUE(model$boundary_fit), logical(1))))
      "Review: one or more fitted cases are on an assessment search boundary"))
  report_next("The constant catch, index and buffered rules run on these trials.")
}

report_mse_seeds <- function(streams, assumptions) {
  seeds <- unlist(lapply(streams, `[[`, "seed"))
  if (!length(seeds)) return(if (!is.null(assumptions$seed)) paste0("The errors are drawn from seed ", assumptions$seed,
    " and reused for every rule.") else "")
  paste0(if (length(unique(seeds)) == length(seeds)) paste0("Each trial has its own seed (", length(seeds), " seeds",
      if (!is.null(assumptions$seed)) paste0(" derived from ", assumptions$seed) else "", "). ") else "",
    "The errors are drawn once and reused for every rule.")
}

# One sentence on what a harvest control rule does, from its saved settings.
report_mse_rule_text <- function(rule, name, description, assumptions, reference_catch = NULL, settings = NULL,
                                 first_year = NULL) {
  # "Index rule" reads as "The index rule" at the start of a sentence; other names stand alone.
  if (grepl(" rule$", name)) name <- paste("The", report_lower_first(name))
  reference <- if (is.numeric(reference_catch)) paste0(" (", report_tonnes(reference_catch), ")") else ""
  window <- assumptions$index_window %||% 3
  if (identical(rule, "constant"))
    return(paste0(name, " sets the catch at the reference catch", reference, " every year, whatever the index does."))
  if (identical(rule, "index")) return(paste0(name, " scales the reference catch", reference,
                                              " by the mean observed index over the last ", report_words(window),
    " years divided by its ", if (is.numeric(first_year)) paste0(first_year - window, "–", first_year - 1,
      " mean (the reference level)") else "reference level",
    ", up to ", report_times(assumptions$maximum_catch_multiple %||% 2), " the reference catch."))
  if (identical(rule, "buffered")) {
    steps <- assumptions$buffered_steps
    thresholds <- unlist(steps$thresholds); multipliers <- unlist(steps$multipliers)
    buffer <- settings$buffer %||% assumptions$buffer
    if (length(thresholds) == 2L && length(multipliers) == 3L)
      return(paste0(name, " multiplies the reference catch", reference, " by ",
                    report_list(vapply(multipliers, report_number, character(1))),
        " when the index ratio is below ", report_number(thresholds[1]), ", between ", report_number(thresholds[1]),
        " and ", report_number(thresholds[2]),
        ", or above ", report_number(thresholds[2]), "; it then takes ",
        if (is.numeric(buffer)) paste0(report_number(100 * buffer), "%") else "a buffer",
        " of that target and limits changes in advised catch to ",
        report_number(100 * (assumptions$annual_change_limit %||% 0.15)), "% a year."))
  }
  paste0(name, ": ", report_lower_first(sub("\\.$", "", description %||% "saved rule")), ".")
}

# Display rounding per column: catch to 100 t, change to 0.1%, percentages whole, B/K two decimals.
report_mse_tradeoff_table <- function(metrics, assumptions = list(), last_year = NULL) {
  threshold <- report_scalar(assumptions$depletion_threshold %||% "limit")
  catch <- function(value) if (is.numeric(value)) formatC(round(value, -2), format = "d", big.mark = ",") else NULL
  rows <- lapply(metrics, function(row) {
    below <- row$below_threshold_percent
    list(scenario = row$scenario, name = row$name, mean_catch_t = catch(row$mean_catch_t),
      catch_change_percent = if (is.numeric(row$catch_change_percent))
        report_fixed(row$catch_change_percent, 1) else NULL,
      below = if (!is.numeric(below)) NULL else if (is.numeric(row$trials))
        paste0(report_fixed(below, 0), " (", round(below * row$trials / 100), " of ", row$trials, ")") else report_fixed(below, 0),
      final_B_over_K = if (is.numeric(row$final_B_over_K)) report_fixed(row$final_B_over_K) else NULL)
  })
  final <- if (is.null(last_year)) "Final B/K" else paste("B/K", last_year)
  if (length(unique(vapply(metrics, function(row) as.character(row$name %||% ""), character(1)))) == 1L &&
      !is.null(metrics[[1]]$scenario)) rows <- lapply(rows, function(row) { row$name <- NULL; row })
  columns <- c(scenario = "Growth", name = "Rule", mean_catch_t = "Mean catch (t)", catch_change_percent = "AAV (%)",
    below = paste0("Below ", threshold, " (%)"), final_B_over_K = final)
  columns <- columns[vapply(names(columns), function(field) any(vapply(rows, function(row) !is.null(row[[field]]),
    logical(1))), logical(1))]
  report_table(rows, columns, formatted = TRUE)
  report_caption(paste0("Mean catch: mean annual catch over trials. ",
    "AAV: average annual variation, the sum of absolute year-to-year catch changes (from the reference catch) ",
    "as % of total catch. ",
    "Below ", threshold, ": % of trials (count in brackets) with B/K below the limit in at least one year. ",
    final, ": median", if (!is.null(last_year)) paste0(" at the end of ", last_year), "."))
}

# Saved metrics of each growth scenario, as rows for the trade-off table. Pooling the
# scenarios would weight a robustness test as if it were half the probability.
# A rule's own job saves one metrics record per scenario; the summary saves one per rule.
report_mse_scenario_rows <- function(scenarios, rule_names) {
  rows <- unlist(lapply(scenarios, function(scenario) {
    metrics <- scenario$metrics
    if (!is.null(names(metrics))) metrics <- list(c(list(name = rule_names[1]), metrics))
    if (length(rule_names) > 1L)
      metrics <- metrics[order(match(vapply(metrics, function(row) as.character(row$name), character(1)), rule_names))]
    lapply(seq_along(metrics), function(i)
      c(list(scenario = if (i == 1L) as.character(scenario$name %||% scenario$key) else ""), metrics[[i]]))
  }), recursive = FALSE)
  rows
}

report_mse_plots <- function(result, series, bands = NULL) {
  status <- series; catch <- series
  if (length(bands) && length(series) == 1L) {
    band <- function(lower, upper) setNames(list(list(year = vapply(bands, `[[`, numeric(1), "year"),
      lower = vapply(bands, `[[`, numeric(1), lower), upper = vapply(bands, `[[`, numeric(1), upper))), names(series))
    attr(status, "bands") <- band("B_over_K_p10", "B_over_K_p90")
    attr(catch, "bands") <- band("catch_t_p10", "catch_t_p90")
  }
  report_panels({
    report_plot(status, "B_over_K", "B/K (end of year)", upper = 1, reference = result$assumptions$depletion_threshold)
    report_plot(catch, "catch_t", "Catch (t)", upper = report_nice_upper(c(report_plotted(catch, "catch_t"),
      unlist(lapply(attr(catch, "bands"), `[[`, "upper")))))
  })
}

# Tick labels with one shared number of decimals and a decimal point in any locale.
report_tick_labels <- function(ticks) {
  ticks[abs(ticks) < 1e-12] <- 0
  decimals <- 0L
  while (decimals < 6L && any(abs(ticks * 10^decimals - round(ticks * 10^decimals)) > 1e-8)) decimals <- decimals + 1L
  formatC(ticks, format = "f", digits = decimals, decimal.mark = ".", big.mark = "")
}

# Every finite value of one field across the plotted series.
report_plotted <- function(series, field) {
  values <- unlist(lapply(series, function(rows) lapply(rows, `[[`, field)))
  values[is.finite(values)]
}

# Axis top just above the largest plotted value: the next multiple of half a power of ten.
report_nice_upper <- function(values) {
  values <- values[is.finite(values)]
  if (!length(values) || max(values) <= 0) return(NULL)
  step <- 10^floor(log10(max(values))) / 2
  ceiling(max(values) / step) * step
}

report_mse_figure_note <- function(result, trials, banded = FALSE) {
  assumptions <- result$assumptions
  paste0(if (banded) "Median (line) and 10th–90th percentiles (band)" else "Medians",
    " across ", if (length(trials) == 1L) paste0(trials, " ") else "", "trials. Dotted line: ",
    report_mse_limit(assumptions), ".")
}

# The depletion threshold is a limit set for these trials, not an agreed reference point.
report_mse_limit <- function(assumptions) {
  value <- assumptions$depletion_threshold
  if (is.null(value)) "the limit" else paste0("the limit (B/K = ", report_scalar(value), ")")
}

report_times <- function(multiple) if (multiple == 2) "twice" else paste(report_number(multiple), "times")

report_mse_boundary <- function(result) {
  if (length(result$boundary_cases)) paste0("Review: assessment cases on search boundaries: ",
                                            paste(unlist(result$boundary_cases), collapse = ", ")) else character()
}

# How the median catch changes over the trial period, and how often the harvest-rate cap applied.
report_mse_catch_path <- function(rows, metrics, assumptions) {
  path <- if (report_has(rows, "catch_t") && report_has(rows, "year") && length(rows) > 1L) {
    first <- rows[[1]]; last <- tail(rows, 1)[[1]]
    if (round(first$catch_t, -2) == round(last$catch_t, -2)) paste0("Median catch stays at ",
      report_tonnes(first$catch_t), ". ") else
      paste0("Median catch ", if (last$catch_t < first$catch_t) "falls" else "rises", " from ",
             report_tonnes(first$catch_t), " in ", first$year,
             " to ", report_tonnes(last$catch_t), " in ", last$year, ". ")
  } else ""
  cap <- if (is.numeric(metrics$shortfall_trials) && is.numeric(metrics$trials) &&
    !is.null(assumptions$maximum_harvest_rate)) {
    if (metrics$shortfall_trials > 0) paste0("The ", report_number(100 * assumptions$maximum_harvest_rate),
                                             "% harvest-rate cap reduced the catch in at least one year in ",
      metrics$shortfall_trials, " of ", metrics$trials, " trials.") else "The harvest-rate cap never reduced the catch."
  } else ""
  paste0(path, cap)
}

report_mse_rule_view <- function(result, record) {
  assumptions <- result$assumptions
  metrics <- c(list(name = result$name), result$metrics)
  first_year <- report_mse_first_year(result$operating_models)
  reference <- if (length(result$operating_models)) result$operating_models[[1]]$reference_catch_t else NULL
  period <- report_mse_period(result$operating_models, assumptions)
  report_section("Rule")
  report_p(report_mse_rule_text(result$rule, result$name %||% "The rule", result$description, assumptions, reference,
                                result$rule_settings, first_year))
  report_section("Method")
  report_p(if (!is.null(result$metrics$trials)) paste0(result$metrics$trials, " trials") else "Trials",
           if (nzchar(period)) paste0(", ", period) else "",
    ", using the cases and saved errors from Prepare MSE. ", report_mse_cap(assumptions),
    "No assessment is refitted in the simulations.")
  report_section("Results")
  report_mse_plots(result, setNames(list(result$series), result$name), result$bands)
  report_caption(report_mse_figure_note(result, result$metrics$trials, banded = length(result$bands) > 0L))
  last_year <- if (report_has(result$series, "year")) tail(result$series, 1)[[1]]$year else NULL
  report_mse_results_table(result, list(metrics), result$name, last_year)
  report_p(report_mse_catch_path(result$series, result$metrics, assumptions),
    if (identical(result$rule, "constant") && isTRUE(result$metrics$catch_change_percent > 0))
      " Under constant catch, all catch variation (AAV) comes from the harvest-rate cap." else "")
  report_checks(record, report_mse_boundary(result))
  report_next("The results go to the MSE summary, which compares the three rules.")
}

# ---- Comparison notes -------------------------------------------------------

report_index_letter <- function(name) sub("^CPUE analysis ", "", name)

report_cpue_table <- function(analyses, series = NULL) {
  rows <- lapply(seq_along(analyses), function(i) {
    x <- analyses[[i]]
    values <- if (!is.null(series) && length(series) >= i) series[[i]] else x$series
    row <- list(analysis = report_index_letter(names(analyses)[i]),
      used = x$sets_used, excluded = if (is.numeric(x$sets_excluded) && x$sets_excluded > 0) x$sets_excluded,
      dispersion = if (is.numeric(x$dispersion)) round(x$dispersion) else NULL,
      final_index = if (report_has(values, "index")) report_fixed(tail(values, 1)[[1]]$index) else NULL)
    lapply(row, function(value) if (is.numeric(value)) report_number(value) else value)
  })
  final <- if (length(analyses) && report_has(analyses[[1]]$series %||% series[[1]], "year")) paste("Index",
    tail(analyses[[1]]$series %||% series[[1]], 1)[[1]]$year) else "Final-year index"
  columns <- c(analysis = "Index", used = "Records used", excluded = "Records dropped",
               dispersion = "Dispersion", final_index = final)
  columns <- columns[vapply(names(columns), function(field) any(vapply(rows, function(row) !is.null(row[[field]]),
    logical(1))), logical(1))]
  report_table(rows, columns, formatted = TRUE)
  report_dispersion_note(lapply(analyses, `[[`, "dispersion"))
}

# Value of a saved index in one year, or NA.
report_index_at <- function(rows, year) {
  row <- Filter(function(row) row$year == year, rows)
  if (length(row)) row[[1]]$index else NA_real_
}

# What the assumed effort creep does to the index, computed from the saved series:
# the creep divides the index by (1 + rate)^(year - reference year).
report_cpue_creep <- function(analyses, series = NULL) {
  if (length(analyses) != 2L) return("")
  rates <-
    vapply(analyses, function(x) if (is.numeric(x$effort_creep_per_year)) x$effort_creep_per_year else 0, numeric(1))
  if (sum(rates > 0) != 1L) return("")
  with_creep <- which(rates > 0); other <- 3L - with_creep
  rows <- function(i) if (!is.null(series) && length(series) >= i) series[[i]] else analyses[[i]]$series
  creep_rows <- rows(with_creep); other_rows <- rows(other)
  reference <- analyses[[with_creep]]$effort_creep_reference_year
  if (!report_has(creep_rows, "index") || !report_has(other_rows, "index") || !is.numeric(reference)) return("")
  years <- intersect(vapply(creep_rows, `[[`, numeric(1), "year"), vapply(other_rows, `[[`, numeric(1), "year"))
  if (length(years) < 2L) return("")
  rate <- rates[with_creep]
  plain <- vapply(years, function(year) report_index_at(creep_rows, year) * (1 + rate)^(year - reference), numeric(1))
  other_values <- vapply(years, function(year) report_index_at(other_rows, year), numeric(1))
  creep_values <- vapply(years, function(year) report_index_at(creep_rows, year), numeric(1))
  last <- length(years)
  name <- paste("index", report_index_letter(names(analyses)[with_creep]))
  base <- paste("index", report_index_letter(names(analyses)[other]))
  terms <-
    vapply(analyses[c(with_creep, other)], function(x) sub("^.*: *year *\\+ *", "", x$method %||% ""), character(1))
  structure <- if (all(nzchar(terms)) && terms[1] != terms[2]) paste0(" The remaining difference comes from fitting ",
    terms[1], " rather than ", terms[2], " effects.") else ""
  paste0("Without the assumed creep, ", name, " would be ", report_fixed(plain[last]), " in ",
         years[last], " (", base, ": ",
    report_fixed(other_values[last]), "); the creep lowers it by ",
    report_number(round(100 * (1 - 1 / (1 + rate)^(years[last] - reference)))),
    "% by ", years[last], ". The mean absolute difference between the indices is ",
    report_fixed(mean(abs(creep_values - other_values))),
    " with the creep and ", report_fixed(mean(abs(plain - other_values))), " without it.", structure)
}

report_cpue_compare <- function(series) {
  if (length(series) < 2L || !all(vapply(series, report_has, logical(1), "index"))) return("")
  a <- series[[1]]; b <- series[[2]]
  years <- intersect(vapply(a, `[[`, numeric(1), "year"), vapply(b, `[[`, numeric(1), "year"))
  if (!length(years)) return("")
  gaps <- vapply(years, function(year) abs(report_index_at(a, year) - report_index_at(b, year)), numeric(1))
  last <- max(years); first <- min(years); widest <- years[which.max(gaps)]
  letters <- report_index_letter(names(series)[1:2])
  # Each index's lowest year as well as its last value, so a late turn is not hidden.
  lows <- lapply(list(a, b), function(rows) {
    values <- vapply(years, function(year) report_index_at(rows, year), numeric(1))
    list(year = years[which.min(values)], value = min(values))
  })
  low_text <- if (identical(lows[[1]]$year, lows[[2]]$year))
    paste0("Both indices are lowest in ", lows[[1]]$year, " (", report_fixed(lows[[1]]$value), " and ",
           report_fixed(lows[[2]]$value), ")") else
    paste0("Index ", letters[1], " is lowest in ", lows[[1]]$year, " (", report_fixed(lows[[1]]$value), ") and index ",
           letters[2], " in ", lows[[2]]$year, " (", report_fixed(lows[[2]]$value), ")")
  paste0(low_text, " and end at ", report_fixed(report_index_at(a, last)), " (", letters[1], ") and ",
         report_fixed(report_index_at(b, last)), " (", letters[2], ") in ", last, ", relative to ", first,
         ". The largest difference in any year is ", report_fixed(max(gaps)), " (", widest, ").")
}

report_case_index <- function(case) {
  if (grepl("[AB][0-9]$", case)) substr(case, nchar(case) - 1L, nchar(case) - 1L) else
    if (grepl("[AB]$", case)) substr(case, nchar(case), nchar(case)) else ""
}

report_percent <- function(value, base) {
  if (!is.numeric(value) || !is.numeric(base) || !is.finite(base) || base == 0) return(NULL)
  formatC(100 * (value / base - 1), format = "f", digits = 1)
}

report_case_status <- function(result, case) {
  rows <- result$series[[case]]
  if (length(rows)) tail(rows, 1)[[1]]$B_over_K else NULL
}

# K, MSY and final B/K for every case; the comparison note adds K relative to the base case (A1).
report_assessment_table <- function(result, relative = TRUE) {
  cases <- lapply(result$diagnostics, function(row) {
    series <- result$series[[row$case]]
    last <- if (length(series)) tail(series, 1)[[1]] else NULL
    list(case = row$case, index = report_case_index(row$case), r = row$r, K = row$K,
         status = last$B_over_K, year = last$year, ss = row$objective_value,
         msy = if (is.numeric(row$r) && is.numeric(row$K)) row$r * row$K / 4 else NULL)
  })
  if (!length(cases)) return(invisible(NULL))
  base <- Filter(function(row) identical(row$case, "Assessment A1"), cases)
  base <- if (length(base)) base[[1]] else cases[[1]]
  year <- base$year
  big <- function(value) if (is.numeric(value)) report_column(list(signif(value, 3)))$text else NULL
  rows <- lapply(cases, function(row) {
    list(case = sub("^Assessment ", "", row$case), index = row$index,
         r = if (is.numeric(row$r)) report_fixed(row$r) else NULL,
         K = big(row$K), msy = big(row$msy), status = if (is.numeric(row$status)) report_fixed(row$status) else NULL,
         ss = if (is.numeric(row$ss)) report_fixed(row$ss, 3) else NULL,
         dK = if (relative) report_percent(row$K, base$K) else NULL)
  })
  short <- sub("^Assessment ", "", base$case)
  columns <- c(case = "Case", index = "Index", r = "r (per year)", K = "K (t)", msy = "MSY (t)",
               status = if (is.null(year)) "Final B/K" else paste0("B/K start ", year), ss = "Log-index SS",
               dK = paste0("K vs ", short, " (%)"))
  columns <- columns[vapply(names(columns), function(field) any(vapply(rows, function(row) !is.null(row[[field]]) &&
    !identical(row[[field]], ""), logical(1))), logical(1))]
  report_table(rows, columns, formatted = TRUE)
}

# What the index choice and the growth rate each change, from the saved fits.
report_assessment_effects <- function(result) {
  cases <- vapply(result$diagnostics, function(row) as.character(row$case), character(1))
  find <- function(case) {
    row <- Filter(function(row) identical(row$case, case), result$diagnostics); if (length(row)) row[[1]] else NULL }
  a1 <- find("Assessment A1"); b1 <- find("Assessment B1")
  if (is.null(a1) || is.null(b1)) return(character())
  year <- tail(result$series[["Assessment A1"]], 1)[[1]]$year
  index_text <-
    paste0("With r = ", report_fixed(a1$r), ", index B gives a K ", abs(as.numeric(report_percent(b1$K, a1$K))), "% ",
    if (b1$K < a1$K) "lower" else "higher", " than index A, and ", year, " B/K of ",
    report_fixed(report_case_status(result, "Assessment B1")),
    " against ", report_fixed(report_case_status(result, "Assessment A1")), ".")
  # Pairs of cases that differ only in r: X1 (lower r) and X2 (higher r) for each index.
  pairs <- Filter(Negate(is.null), lapply(c("A", "B"), function(letter) {
    low <- find(paste0("Assessment ", letter, "1")); high <- find(paste0("Assessment ", letter, "2"))
    if (is.null(low) || is.null(high) || !is.numeric(low$r) || !is.numeric(high$r)) return(NULL)
    list(letter = letter, low = low, high = high,
         dK = 100 * (high$K / low$K - 1),
         dB = report_case_status(result, high$case) - report_case_status(result, low$case))
  }))
  growth_text <- if (length(pairs)) {
    rs <- unique(unlist(lapply(pairs, function(pair) c(pair$low$r, pair$high$r))))
    changes <-
      vapply(pairs, function(pair) paste0(report_fixed(abs(pair$dK), 1), "% (index ", pair$letter, ")"), character(1))
    largest <- max(abs(vapply(pairs, `[[`, numeric(1), "dB")))
    paste0(if (length(rs) == 2L) paste0("Raising r from ", report_fixed(min(rs)), " to ",
                                        report_fixed(max(rs))) else "Raising r",
      " ", if (all(vapply(pairs, `[[`, numeric(1), "dK") < 0)) "lowers" else "changes", " K by ", report_list(changes),
      " and changes ", year, " B/K by at most ", report_fixed(largest, 3), ".",
      report_growth_information(pairs))
  } else ""
  c(index_text, growth_text)
}

# Whether the index informs r: the least-squares objective of each pair of cases that differ only in r.
report_growth_information <- function(pairs) {
  ss <- lapply(pairs, function(pair) c(pair$low$objective_value, pair$high$objective_value))
  if (!all(lengths(ss) == 2L)) return("")
  spread <- max(vapply(ss, function(x) abs(diff(x)) / min(x), numeric(1)))
  if (spread > 0.05) return("")
  msy_change <- vapply(pairs, function(pair) 100 * ((pair$high$r * pair$high$K) / (pair$low$r * pair$low$K) - 1),
                       numeric(1))
  paste0(" The sum of squares hardly changes with r (",
    paste(vapply(seq_along(pairs), function(i) paste0(report_fixed(ss[[i]][1], 3), " against ",
      report_fixed(ss[[i]][2], 3), " for index ", pairs[[i]]$letter), character(1)), collapse = "; "),
    "), so the fit cannot tell these values of r apart: the change in K is the trade-off between r and K, and MSY changes by ",
    report_list(paste0(report_fixed(msy_change, 1), "%")), ".")
}

# Saved data limits that concern the catch series, quoted as recorded.
report_catch_limits <- function(record) {
  limits <- unlist(record$data_source$limits)
  limits <- limits[grepl("^The catch series", limits)]
  if (length(limits)) paste0(" ", paste(limits, collapse = " ")) else ""
}

report_assessment_figures <- function(result) {
  base <- if ("Assessment A1" %in% names(result$series)) "Assessment A1" else names(result$series)[1]
  short <- sub("^Assessment ", "", base)
  report_panels({
    report_plot(result$series, "B_over_K", "B/K (start of year)", upper = 1)
    report_difference_plot(result$series, "B_over_K", paste0("B/K difference from ", short), base)
  })
}

report_assessment_range <- function(result) {
  K <- unlist(lapply(result$diagnostics, `[[`, "K"))
  final <- unlist(lapply(result$series, function(rows) if (length(rows)) tail(rows, 1)[[1]]$B_over_K))
  year <- unlist(lapply(result$series, function(rows) if (length(rows)) tail(rows, 1)[[1]]$year))
  if (!length(K) || !length(final)) return("")
  paste0("Estimated K ranges from ", report_tonnes(min(K)), " to ", report_tonnes(max(K)), ". B/K at the start of ",
         if (length(year)) max(year) else "the final year", " ranges from ", report_fixed(min(final)), " to ",
         report_fixed(max(final)), ".")
}

report_assessment_checks <- function(result) {
  statuses <- vapply(result$diagnostics, report_fit_status, character(1))
  cases <- vapply(result$diagnostics, function(row) as.character(row$case), character(1))
  if (length(statuses) && all(statuses == "Pass")) paste0("all fits converged",
    if (all(vapply(result$diagnostics, function(row) identical(row$active_bound, "none"), logical(1))))
      " with K away from its bounds" else "") else
    paste0(cases, ": ", vapply(result$diagnostics, report_fit_checks, character(1)))
}

# The results table: by growth scenario when the saved metrics have them, else pooled.
report_mse_results_table <- function(result, metrics, rule_names, last_year) {
  split <- Filter(function(scenario) length(scenario$metrics), result$scenarios %||% list())
  report_mse_tradeoff_table(if (length(split)) report_mse_scenario_rows(split, rule_names) else metrics,
                            result$assumptions, last_year)
}

# Main findings of the MSE, computed from the saved metrics and median series.
report_mse_findings <- function(metrics, series, models, assumptions, scenarios = list()) {
  value <- function(field) vapply(metrics, function(row) as.numeric(row[[field]] %||% NA), numeric(1))
  names <- vapply(metrics, function(row) as.character(row$name), character(1))
  keys <- vapply(metrics, function(row) as.character(row$rule %||% ""), character(1))
  catch <- value("mean_catch_t"); status <- value("final_B_over_K"); low <- value("below_threshold_percent")
  change <- value("catch_change_percent"); capped <- value("shortfall_trials"); trials <- value("trials")
  if (length(metrics) < 2L || anyNA(c(catch, status))) return(character())
  threshold <- report_mse_limit(assumptions)
  final_catch <- vapply(names, function(name) {
    rows <- series[[name]]
    if (report_has(rows, "catch_t")) tail(rows, 1)[[1]]$catch_t else NA_real_
  }, numeric(1))
  last_year <- { rows <- series[[names[1]]]; if (report_has(rows, "year")) tail(rows, 1)[[1]]$year else NULL }
  lowest <- which.min(status)
  catches <- unlist(lapply(models, `[[`, "reference_catch_t"))
  msy <- vapply(models, report_msy, numeric(1))
  above <- length(catches) && !anyNA(msy) && length(unique(round(catches))) == 1L && all(catches[1] > msy)
  first <- paste0(if (identical(keys[lowest], "constant") && above) paste0("The reference catch (",
    report_tonnes(catches[1]), ") is above MSY in all ",
      report_words(length(msy)), " cases. Held constant, it leaves") else paste0(names[lowest], " leaves"),
    " median B/K at ", report_fixed(status[lowest]), if (!is.null(last_year)) paste0(" in ", last_year) else "",
    if (!is.na(low[lowest]) && low[lowest] > 0) paste0(", and B/K falls below ", threshold, " at least once in ",
      if (!is.na(trials[lowest])) paste0(round(low[lowest] * trials[lowest] / 100), " of ", trials[lowest], " trials (",
        report_number(round(low[lowest])), "%, both growth scenarios)") else
        paste0(report_number(round(low[lowest])), "% of trials")) else "",
    ".", if (!is.na(capped[lowest]) && capped[lowest] > 0) paste0(" The harvest-rate cap reduces the catch in ",
      capped[lowest], " of ", trials[lowest], " trials",
      if (!is.na(final_catch[lowest])) paste0(", and median catch is ", report_tonnes(final_catch[lowest]),
        if (!is.null(last_year)) paste0(" in ", last_year) else "") else "", ".") else "")
  others <- setdiff(seq_along(metrics), lowest)
  most <- which.max(catch)
  named <- report_upper_first(report_list(paste("the", vapply(names[others], report_lower_first, character(1)))))
  second <- if (length(others)) paste0(named, if (length(others) > 1L) " end with median B/K of " else
    " ends with median B/K of ",
    report_list(vapply(status[others], report_fixed, character(1))),
    if (lowest == most) paste0(", for ", report_list(paste0(vapply(others,
      function(i) report_number(round(100 * (1 - catch[i] / catch[most]))), character(1)), "%")),
      " less mean catch than ", report_lower_first(names[most])) else "",
    if (!anyNA(final_catch[others])) paste0("; median catch in ", last_year %||% "the final year", " is ",
      report_list(vapply(final_catch[others], report_tonnes, character(1)))) else "", ".") else ""
  split <- report_mse_scenario_findings(scenarios, names, models, assumptions, last_year)
  if (length(split)) { first <- split[1]; second <- split[2] }
  index <- match("index", keys); buffered <- match("buffered", keys)
  by_scenario <- report_mse_steadiness(scenarios)
  third <- if (nzchar(by_scenario)) by_scenario else if (!is.na(index) && !is.na(buffered) && !anyNA(change[c(index, buffered)])) {
    limit <- report_number(100 * (assumptions$annual_change_limit %||% 0.15))
    if (change[buffered] >= change[index]) paste0("The ", report_lower_first(names[buffered]),
      " does not give steadier catches than the ", report_lower_first(names[index]),
      " (change ", report_fixed(change[buffered], 1), "% against ", report_fixed(change[index], 1),
      "%): when the index crosses a step, its catch moves by up to ",
      limit, "% a year. Its buffer lowers the catch level, not its variability.")
    else paste0("The ", report_lower_first(names[buffered]), " gives steadier catches than the ",
                report_lower_first(names[index]),
      " (change ", report_fixed(change[buffered], 1), "% against ", report_fixed(change[index], 1), "%).")
  } else ""
  c(first, second, third)
}

# What the scenario-split table shows, in words: which rules take B/K below the limit
# in which scenario, and the catch given up for it. Empty when no scenario metrics are saved.
report_mse_scenario_findings <- function(scenarios, rule_names, models, assumptions, last_year = NULL) {
  scenarios <- Filter(function(scenario) length(scenario$metrics), scenarios %||% list())
  if (length(scenarios) < 2L || length(rule_names) < 2L) return(character())
  labels <- vapply(scenarios, function(s) report_lower_first(as.character(s$name %||% s$key)), character(1))
  value <- function(name, field) vapply(scenarios, function(scenario) {
    rows <- Filter(function(row) identical(row$name, name), scenario$metrics)
    if (length(rows) && is.numeric(rows[[1]][[field]])) rows[[1]][[field]] else NA_real_
  }, numeric(1))
  breaches <- lapply(rule_names, function(name) round(value(name, "below_threshold_percent") * value(name, "trials") / 100))
  trials <- value(rule_names[1], "trials")
  if (anyNA(unlist(breaches)) || anyNA(trials)) return(character())
  threshold <- report_mse_limit(assumptions)
  # "Index rule" reads as "the index rule" inside a sentence; other names stand alone.
  in_text <- function(name) paste0(if (grepl(" rule$", name)) "the " else "", report_lower_first(name))
  breach_text <- vapply(seq_along(rule_names), function(i) {
    counts <- breaches[[i]]
    if (all(counts == 0)) return(paste(in_text(rule_names[i]), "in none"))
    where <- which(counts > 0)
    paste0(in_text(rule_names[i]), " in ", paste(paste0(counts[where], " of ", trials[where], " trials with ",
                                                         labels[where]), collapse = " and "))
  }, character(1))
  catches <- unlist(lapply(models, `[[`, "reference_catch_t")); msy <- vapply(models, report_msy, numeric(1))
  above <- length(catches) && !anyNA(msy) && length(unique(round(catches))) == 1L && all(catches[1] > msy)
  first <- paste0(if (above) paste0("The reference catch (", report_tonnes(catches[1]), ") is above MSY in all ",
                                    report_words(length(msy)), " cases. ") else "",
                  "B/K falls below ", threshold, " under ", paste(breach_text, collapse = "; "), ".")
  # Catch given up by the rule with the fewest breaches, against the next safest.
  safety <- order(vapply(breaches, sum, numeric(1)), -vapply(rule_names, function(name)
    mean(value(name, "mean_catch_t")), numeric(1)))
  safest <- safety[1]; next_safest <- safety[2]
  loss <- 100 * (1 - value(rule_names[safest], "mean_catch_t") / value(rule_names[next_safest], "mean_catch_t"))
  second <- if (all(is.finite(loss)) && all(loss > 0)) paste0(report_upper_first(in_text(rule_names[safest])),
    " gives up ", report_list(paste0(round(loss), "%")), " of the mean catch of ", in_text(rule_names[next_safest]),
    " (", paste(labels, collapse = "; "), ").") else ""
  c(first, second)
}

# Which of the index and buffered rules gives steadier catches (lower AAV), scenario by scenario.
report_mse_steadiness <- function(scenarios) {
  aav <- function(metrics, rule) {
    row <- Filter(function(row) identical(row$rule, rule), metrics)
    if (length(row) && is.numeric(row[[1]]$catch_change_percent)) row[[1]]$catch_change_percent else NA_real_
  }
  parts <- vapply(scenarios %||% list(), function(scenario) {
    index <- aav(scenario$metrics, "index"); buffered <- aav(scenario$metrics, "buffered")
    if (is.na(index) || is.na(buffered)) return("")
    paste0(report_lower_first(as.character(scenario$name %||% scenario$key)), " (AAV ",
           report_fixed(buffered, 1), "% against ", report_fixed(index, 1), "%)")
  }, character(1))
  names <- vapply(scenarios %||% list(), function(s) as.character(s$name %||% s$key), character(1))
  steadier <- vapply(scenarios %||% list(), function(scenario)
    aav(scenario$metrics, "buffered") < aav(scenario$metrics, "index"), logical(1))
  if (!length(parts) || !all(nzchar(parts))) return("")
  if (all(steadier)) return(paste0("The buffered rule gives steadier catches than the index rule under ",
                                   report_list(parts), "."))
  if (!any(steadier)) return(paste0("The buffered rule does not give steadier catches than the index rule under ",
                                    report_list(parts), "."))
  paste0("The buffered rule gives steadier catches than the index rule under ", report_list(parts[steadier]),
         ", but not under ", report_list(parts[!steadier]),
         ": when the index crosses one of its steps, the catch moves by up to the annual change limit.")
}

report_summary_view <- function(job, result, record) {
  if (job == "cpue_summary") {
    report_section("Purpose")
    report_p("Compare CPUE indices A and B before they go to the assessment.")
    report_cpue_scope(record, result$series[[1]])
    report_section("Results")
    report_plot(result$series, "index", "Relative CPUE")
    report_caption(paste0("Standardised indices, each scaled to 1 in its first year."))
    report_cpue_table(result$analyses, result$series)
    report_p(report_cpue_compare(result$series), " ", report_cpue_creep(result$analyses, result$series))
    report_checks(record, report_cpue_diagnostics(result$analyses))
    report_next("Both indices go to the assessment.")
  } else if (job == "assessment_summary") {
    report_section("Purpose")
    report_p("Compare the four assessment fits: two CPUE indices (A and B), each with two fixed growth rates.")
    report_section("Results")
    report_assessment_figures(result)
    report_caption("Left: B/K for each case. Right: difference in B/K from case A1.")
    report_assessment_table(result)
    report_caption(paste("MSY = rK/4 for the Schaefer model. B/K before the last year's catch; the fit notes give it",
                         "after that catch. Last column: change in K from case A1."))
    report_p(paste(report_assessment_effects(result), collapse = " "))
    report_checks(record, report_assessment_checks(result))
    report_next("All four fits go to the MSE as operating models.")
  } else {
    metrics <- result$metrics
    series <- result$series
    rule_names <- vapply(metrics, function(row) row$name, character(1))
    if (all(rule_names %in% names(series))) series <- series[rule_names]
    trials <- unique(unlist(lapply(metrics, `[[`, "trials")))
    last_year <- { rows <- series[[1]]; if (report_has(rows, "year")) tail(rows, 1)[[1]]$year else NULL }
    report_section("Purpose")
    report_p("Compare the three harvest control rules on the same simulated futures.")
    report_section("Results")
    report_mse_plots(result, series)
    report_caption(report_mse_figure_note(result, trials))
    report_mse_results_table(result, metrics, rule_names, last_year)
    report_p(paste(report_mse_findings(metrics, series, result$operating_models, result$assumptions,
                                       result$scenarios), collapse = " "))
    report_checks(record, report_mse_boundary(result))
    report_next("The MSE report sets out these results for discussion.")
  }
}

# Numbers print with a decimal point while a report is written, whatever OutDec the session uses.
report_decimal_point <- function(envir = parent.frame()) {
  old <- options(OutDec = ".")
  do.call(on.exit, list(substitute(options(old), list(old = old)), add = TRUE), envir = envir)
}

report_result_view <- function(job, result, record) {
  # Used only when the record has no title; the same names as the coordinator's job list.
  titles <- c(submission = "Data submission", qc = "Quality check", database = "Database",
    extract = "Extract", cpue_a = "CPUE analysis A", cpue_b = "CPUE analysis B", cpue_summary = "Compare CPUE results",
    prepare_a = "Prepare inputs A", prepare_b = "Prepare inputs B", assessment_a1 = "Assessment A1",
    assessment_a2 = "Assessment A2", assessment_b1 = "Assessment B1", assessment_b2 = "Assessment B2",
    assessment_summary = "Compare assessments", mse_prepare = "Prepare MSE",
    mse_constant = "Constant catch", mse_index = "Index rule", mse_buffered = "Buffered rule",
    mse_summary = "Compare MSE results")
  if (!job %in% names(titles)) stop("No saved-result presentation for job: ", job)
  report_decimal_point()
  kind <- report_kind(job)
  report_header(kind, if (is.null(record$title)) titles[[job]] else record$title, record, report_series_rows(result),
                years_label = if (job %in% c("mse_constant", "mse_index", "mse_buffered", "mse_summary"))
                  "Trial years" else "Data")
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
  if (!job %in% c("cpue_report", "assessment_report", "mse_report"))
    stop("No formal saved-result presentation for job: ", job)
  report_decimal_point()
  style <- report_kinds$report
  if (job == "cpue_report") {
    first <- if (length(result$series)) result$series[[1]] else NULL
    years <- report_years(first)
    analyses <- result$analyses
    report_title_block(style, paste0("Albacore longline CPUE indices",
                                     if (nzchar(years)) paste0(", ", years) else ""), record,
                       if (nzchar(years)) years else NULL, "Report to the assessment team")
    used <- unlist(lapply(analyses, `[[`, "sets_used"))
    checks <- report_cpue_diagnostics(analyses)
    report_summary(c(
      paste0("Two standardised CPUE indices (A and B) were estimated",
             if (length(used)) paste0(" from ", report_number(max(used)), " aggregated longline records") else "",
             ". ", report_cpue_compare(result$series)),
      report_cpue_creep(analyses, result$series),
      if (any(grepl("^Review", checks))) "One or more models need review; see Checks." else ""))
    report_section("1 Data")
    scope <- report_scope_text(record)
    report_p(if (!is.null(scope)) paste0("Public aggregated longline records: ", scope,
                                         if (nzchar(years)) paste0(", ", years) else "", ". ") else "",
      "Catch is the number of albacore caught; effort is the number of hooks set.")
    report_section("2 Methods")
    report_cpue_method(analyses)
    report_section("3 Results")
    relative <- lapply(result$series, report_relative_series)
    upper <- max(unlist(lapply(relative, report_plotted, "index")), 1)
    titles <- paste("Index", report_index_letter(names(result$series)))
    if (length(relative) >= 2L) report_panels({
      report_relative_plot(relative[[1]], titles[1], upper)
      report_relative_plot(relative[[2]], titles[2], upper)
    }) else report_relative_plot(relative[[1]], titles[1], upper)
    reference <- report_reference_year(analyses[[1]])
    creep <- Filter(function(x) is.numeric(x$effort_creep_per_year) && x$effort_creep_per_year > 0, analyses)
    report_caption(paste0("Figure 1. Standardised index (solid) and nominal CPUE (dashed), each relative to ",
                          reference, ".",
      if (length(creep)) paste0(" Index ", report_index_letter(names(creep)[1]),
                                " includes the assumed effort creep; nominal CPUE does not.") else ""))
    report_caption("Table 1. Records used and the final-year relative index for each analysis.")
    report_cpue_table(analyses, result$series)
    report_checks(record, checks)
    report_section("4 Limitations")
    strata <- length(analyses[[1]]$weights)
    report_p("The index covers one fleet in ", if (strata > 0) report_words(strata) else "a few",
             " fixed cell–quarter strata, not the whole stock. The records are aggregated, so vessel effects cannot be estimated, and the indices have no confidence intervals.",
             if (any(vapply(analyses, function(x) is.numeric(x$effort_creep_per_year), logical(1))))
               " The creep rate for index B is a choice, not an estimate." else "")
    report_section("5 Handed to the assessment team")
    report_p("Indices A and B, each scaled to 1 in ", report_reference_year(analyses[[1]]), ". ",
      "The assessment fits each index with two fixed growth rates.")
  } else if (job == "assessment_report") {
    first <- if (length(result$series)) result$series[[1]] else NULL
    years <- report_years(first)
    first_year <- if (report_has(first, "year")) first[[1]]$year else NULL
    report_title_block(style, "Albacore stock assessment with a teaching model", record,
                       if (nzchar(years)) years else NULL, "Report to the MSE analysts")
    check <- report_assessment_checks(result)
    report_summary(c(report_assessment_range(result), report_assessment_effects(result),
      if (length(check) == 1L && !grepl("^Review|: ", check)) "" else "One or more fits need review; see Checks."))
    report_section("1 Data")
    report_p("Each case uses one CPUE index from the CPUE report and the annual catch series",
             if (nzchar(years)) paste0(" (", years, ")") else "",
             ", in tonnes. The index comes from one fleet and the catches from the whole stock; stock-wide catches are paired with that index only to show the workflow.",
             report_catch_limits(record))
    report_section("2 Methods")
    rates <- unique(unlist(lapply(result$diagnostics, `[[`, "r")))
    report_p(report_assessment_method(first_year), " The intrinsic growth rate r is fixed",
      if (length(rates)) paste0(" at ",
                                report_list(vapply(sort(rates), report_fixed, character(1))), " per year") else "",
      ", giving ", report_words(length(result$diagnostics)), " cases. MSY = rK/4.")
    report_section("3 Results")
    report_assessment_figures(result)
    report_caption("Figure 1. Left: B/K at the start of each year for the four cases. Right: difference in B/K from case A1.")
    report_caption("Table 1. Estimated K, MSY, B/K at the start of the final year and the log-index sum of squares (SS).")
    report_assessment_table(result, relative = FALSE)
    report_checks(record, check)
    report_section("4 Limitations")
    report_p("This is a teaching model. Biomass in ", first_year %||% "the first year",
             " is assumed equal to K, so B/K is relative to that year's biomass rather than a known unfished level. ",
      "Growth r is fixed, not estimated", if (any(grepl("cannot tell these values of r apart",
        report_assessment_effects(result), fixed = TRUE))) ", and the fit cannot distinguish the two values tried" else "",
      ". The four cases are a sensitivity analysis, not an uncertainty interval. ",
      "This is not the South Pacific albacore assessment (Teears et al. 2024, WCPFC-SC20-2024/SA-WP-02) and says nothing about the status of the stock.")
    report_section("5 Handed to the MSE")
    report_p("For each case, r, K, q and the biomass after the last catch. ",
      "The MSE uses the four fits, with equal weight, as operating models.")
  } else {
    metrics <- result$metrics
    series <- result$series
    rule_names <- vapply(metrics, function(row) row$name, character(1))
    if (all(rule_names %in% names(series))) series <- series[rule_names]
    assumptions <- result$assumptions
    models <- result$operating_models
    first_year <- report_mse_first_year(models)
    period <- report_mse_period(models, assumptions)
    trials <- unique(unlist(lapply(metrics, `[[`, "trials")))
    last_year <- { rows <- series[[1]]; if (report_has(rows, "year")) tail(rows, 1)[[1]]$year else NULL }
    report_title_block(style, "MSE simulations of three harvest control rules", record, NULL,
                       "Report for discussion of the method")
    report_summary(report_mse_findings(metrics, series, models, assumptions, result$scenarios))
    report_section("1 Simulations")
    scenario_text <- report_mse_scenarios(assumptions, first_year)
    report_p("Each rule is tested on the ", report_words(length(models)), " fitted assessment cases",
      if (nzchar(scenario_text)) paste0(" under ", scenario_text) else "", ". ",
      if (is.numeric(assumptions$replicates)) paste0("Each combination has ", assumptions$replicates, " replicates",
        if (length(trials) == 1L) paste0(", giving ", trials, " trials") else "",
        if (nzchar(period)) paste0(" over ", period) else "", ". ") else "",
      "All rules use the same saved errors, so differences come from the rules alone. ",
      report_mse_reference(models), " ", report_mse_cap(assumptions), "No assessment is refitted in the simulations.")
    report_section("2 Harvest control rules")
    rules <- result$rules
    reference <- if (length(models)) models[[1]]$reference_catch_t else NULL
    if (length(rules)) {
      keys <- names(rules) %||% rep("", length(rules))
      order <- order(match(vapply(rules, `[[`, character(1), "name"), rule_names))
      report_p(paste0(vapply(order, function(i) report_mse_rule_text(keys[i], rules[[i]]$name,
        rules[[i]]$description, assumptions,
        if (i == order[1]) reference else NULL, rules[[i]]$settings, first_year), character(1)), collapse = " "))
    }
    else
      report_p("Constant catch holds the reference catch; the index rule follows recent observed CPUE; the buffered rule adds its step, buffer and limit on annual change.")
    report_section("3 Results")
    report_mse_plots(result, series)
    report_caption(paste0("Figure 1. ", report_mse_figure_note(result, trials)))
    report_caption("Table 1. Catch and stock status under each rule and growth scenario.")
    report_mse_results_table(result, metrics, rule_names, last_year)
    report_checks(record, report_mse_boundary(result))
    report_section("4 Limitations")
    report_p("The trials use a simple model with assumed error levels",
      if (!is.null(assumptions$growth_cv) && !is.null(assumptions$observation_cv)) paste0(" (growth CV ",
        report_number(100 * assumptions$growth_cv),
        "%, index CV ", report_number(100 * assumptions$observation_cv), "%)") else "",
      ". The ", report_words(length(models)), " cases and ", report_words(length(assumptions$scenarios %||% list())),
      " growth scenarios are not weighted by how likely they are, so the percentages of trials are not calibrated probabilities. ",
      "The results say nothing about the status of the stock.")
  }
  report_inputs(record)
  report_record(record)
}

report_plot <- function(series, field, label, points = character(), upper = NULL, reference = NULL) {
  report_draw(series, field, label, points, upper, reference, bands = attr(series, "bands"))
}

# Lines for each saved series. Optional bands (named like the series) are shaded
# behind the lines: list(year = , lower = , upper = ) on the plotted scale.
report_draw <- function(series, field, label, points = character(), upper = NULL, reference = NULL, bands = NULL) {
  panel_title <- attr(series, "panel_title")
  valid <- vapply(series, function(rows) report_has(rows, "year") && report_has(rows, field), logical(1))
  series <- series[valid]
  if (!length(series)) { cat("No saved values are available for this plot.\n\n"); return(invisible(NULL)) }
  years <- unlist(lapply(series, function(rows) vapply(rows, function(row) row$year, numeric(1))))
  values <- unlist(lapply(series, function(rows) vapply(rows, function(row) row[[field]], numeric(1))))
  bands <- bands[intersect(names(bands), names(series))]
  band_values <- unlist(lapply(bands, function(band) c(band$lower, band$upper)))
  scale <- if (field %in% c("catch_t", "catch_n", "biomass_t") &&
    max(abs(c(values, upper, band_values))) >= 10000) 1000 else 1
  if (scale == 1000) label <- sub("(t)", "(1,000 t)", sub("(fish)", "(1,000 fish)",
    sub("t/y", "1,000 t/y", label, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  values <- c(values, band_values) / scale
  if (!is.null(upper)) upper <- upper / scale
  palette <- c("#17688a", "#b56536", "#786093", "#328363", "#a7526d", "#93761e")
  fixed <- c("Constant catch" = "#17688a", "Index rule" = "#b56536", "Buffered rule" = "#786093",
             "Assessment A1" = "#17688a", "Assessment A2" = "#62a6cf", "Assessment B1" = "#b5462e",
             "Assessment B2" = "#e39a52")
  colours <- rep(palette, length.out = length(series))
  named <- names(series) %in% names(fixed)
  colours[named] <- fixed[names(series)[named]]
  # Nominal CPUE and index-B assessments are dashed so pairs stay apart in grey print.
  line_types <- ifelse(grepl("Nominal", names(series), fixed = TRUE) | grepl("^Assessment B", names(series)), 2, 1)
  symbols <- ifelse(grepl("Nominal", names(series), fixed = TRUE), 1, 16)
  old <- par(mar = c(3.7, 4.4, if (is.null(panel_title)) 2.7 else 3.5, 0.9),
             mgp = c(2.8, 0.7, 0), las = 1, cex = 0.88,
             col.axis = "#354655", col.lab = "#243649", fg = "#8e9ba5", bty = "l")
  on.exit(par(old))
  bounds <- range(c(0, values, upper), finite = TRUE)
  if (diff(bounds) == 0) bounds <- bounds + c(0, 1)
  years <- range(years)
  if (diff(years) == 0) years <- years + c(-0.5, 0.5)
  plot(years, bounds, type = "n", xlab = "Year", ylab = label, xaxt = "n", yaxt = "n")
  ticks <- pretty(years, n = 4)
  ticks <- ticks[ticks >= years[1] & ticks <= years[2] & ticks == floor(ticks)]
  axis(1, at = ticks, labels = format(ticks, trim = TRUE, scientific = FALSE))
  # Tick labels always use a decimal point, whatever the session's OutDec or locale.
  y_ticks <- axTicks(2)
  axis(2, at = y_ticks, labels = report_tick_labels(y_ticks))
  abline(h = axTicks(2), col = "#e7ebee", lwd = 0.8)
  if (!is.null(reference)) abline(h = reference / scale, col = "#89949d", lty = 3)
  for (name in names(bands)) {
    band <- bands[[name]]
    colour <- grDevices::col2rgb(colours[match(name, names(series))])
    polygon(c(band$year, rev(band$year)), c(band$lower, rev(band$upper)) / scale, border = NA,
            col = grDevices::rgb(colour[1], colour[2], colour[3], 55, maxColorValue = 255))
  }
  # Fitted lines next to observed points, or three or more overlaid series, read
  # better as plain lines (and keep the SVG small).
  overlay <- length(series) > 2L || length(points) > 0L
  for (i in seq_along(series)) {
    rows <- series[[i]]
    lines(vapply(rows, function(row) row$year, numeric(1)),
          vapply(rows, function(row) row[[field]], numeric(1)) / scale,
          type = if (names(series)[i] %in% points) "p" else if (overlay) "l" else "o",
          pch = symbols[i], cex = 0.5, col = colours[i], lty = line_types[i], lwd = 1.8)
  }
  if (!is.null(panel_title)) mtext(panel_title, side = 3, line = 2.6, cex = 0.95, font = 2)
  # A single series needs no legend: the axis label names it. Several series go in
  # one row, in the order they are listed in the tables.
  if (length(series) > 1L)
    legend("top", report_series_label(names(series)), col = colours,
           lty = ifelse(names(series) %in% points, NA, line_types),
           pch = if (overlay) ifelse(names(series) %in% points, symbols, NA) else symbols, lwd = 1.8,
           horiz = length(series) <= 4L, ncol = if (length(series) <= 4L) 1L else 2L, inset = c(0, -0.20),
           x.intersp = 0.6, text.width = NULL, seg.len = 2.2, bty = "n", xpd = NA, cex = 0.80)
}

# Short legend names: "CPUE analysis A" -> "Index A", "Assessment A1" -> "A1".
report_series_label <- function(names) sub("^Assessment ", "", sub("^CPUE analysis ", "Index ", names))

# Difference of each case from the first (base) case, year by year. The
# y-axis spans only the differences, so small gaps between fits are visible.
report_difference_plot <- function(series, field, label, base = names(series)[1]) {
  valid <- vapply(series, function(rows) report_has(rows, "year") && report_has(rows, field), logical(1))
  series <- series[valid]
  if (!base %in% names(series) || length(series) < 2L) return(invisible(NULL))
  reference <- series[[base]]
  years <- vapply(reference, function(row) row$year, numeric(1))
  differences <- lapply(series[names(series) != base], function(rows) {
    Filter(Negate(is.null), lapply(rows, function(row) {
      position <- match(row$year, years)
      if (is.na(position)) return(NULL)
      list(year = row$year, difference = row[[field]] - reference[[position]][[field]])
    }))
  })
  report_draw(differences, "difference", label, reference = 0)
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
    if (length(catch)) report_plot(list(Catch = catch), "catch_t", "Stock-wide catch (t)") else {
      report_plot(list(Fish = annual), "catch_n", "Albacore caught (fish)")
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

# Standardised index and nominal CPUE, both divided by their first-year value.
report_relative_series <- function(rows) {
  if (!report_has(rows, "index") || !report_has(rows, "nominal_cpue") || rows[[1]]$nominal_cpue <= 0)
    return(list(Standardised = rows))
  nominal <- lapply(rows, function(row) list(year = row$year, index = row$nominal_cpue / rows[[1]]$nominal_cpue))
  list(Standardised = lapply(rows, function(row) list(year = row$year, index = row$index)), Nominal = nominal)
}

report_relative_plot <- function(series, title, upper) {
  attr(series, "panel_title") <- title
  report_plot(series, "index", "Relative CPUE", upper = upper)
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
    if (!is.null(row[[field]]) && row[[field]] != "Pass") flags <- c(flags,
      paste(gsub("_check$", "", field), row[[field]]))
  }
  if (isTRUE(row$boundary_fit)) flags <- c(flags, "search boundary")
  if (!is.null(row$convergence) && row$convergence != 0) flags <- c(flags, paste("convergence", row$convergence))
  if (length(flags)) paste("Review:", paste(flags, collapse = "; ")) else
    if (all(recorded)) "Pass" else "Partial record"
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
    # Each source is named by its title if saved, otherwise by its file name.
    labels <- vapply(urls, function(url) {
      source <- Filter(function(item) identical(item$url, url), sources)[[1]]
      as.character(source$title %||% basename(url))
    }, character(1))
    if (length(urls)) cat(paste0("[", labels, "](", urls, ")", collapse = " · "), ".", sep = "")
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
  for (i in seq_along(variables)) do.call(Sys.setenv,
                                          setNames(list(file.path(temporary, as.character(i))), variables[i]))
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
  if (!all(file.exists(required))) stop("Quarto omitted required artifacts: ",
                                        paste(required[!file.exists(required)], collapse = ", "))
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
                        "report-view.R", if (!formal) "report-job.txt"))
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
