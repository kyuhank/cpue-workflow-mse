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
  values <- lapply(names(columns), function(field) {
    vapply(rows, function(row) report_scalar(row[[field]]), character(1))
  })
  frame <- as.data.frame(setNames(values, unname(columns)), check.names = FALSE,
                         stringsAsFactors = FALSE)
  cat(as.character(knitr::kable(frame, format = if (knitr::is_html_output()) "html" else "pipe",
                                row.names = FALSE)), sep = "\n")
  cat("\n\n")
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


# One-page analysis note: header band, purpose, plot, key numbers, checks, inputs, record footer.
report_watermark <- "DEMONSTRATION - teaching models, public aggregated data, not stock advice"

report_is_html <- function() isTRUE(knitr::is_html_output())

# The PDF watermark is drawn by R's SVG device, which writes glyph outlines rather than
# text, so it stays out of the extracted PDF text. HTML uses a CSS layer instead.
report_watermark_file <- function(path = "report-watermark.svg") {
  grDevices::svg(path, width = 8.27, height = 11.69, bg = "transparent")
  on.exit(grDevices::dev.off())
  old <- graphics::par(mar = c(0, 0, 0, 0))
  on.exit(graphics::par(old), add = TRUE, after = FALSE)
  graphics::plot.new()
  graphics::text(0.5, 0.5, report_watermark, srt = 52, font = 2, cex = 1.35,
                 col = grDevices::rgb(36, 54, 73, 26, maxColorValue = 255))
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

report_header <- function(title, record, rows = NULL, job = NULL) {
  metadata <- character()
  if (!is.null(job)) metadata <- c(metadata, paste("Job", job))
  if (!is.null(record$owner)) metadata <- c(metadata, record$owner)
  if (!is.null(record$run_id)) metadata <- c(metadata, record$run_id)
  years <- report_years(rows)
  if (nzchar(years)) metadata <- c(metadata, paste("Data", years)) else if (!is.null(record$snapshot)) {
    metadata <- c(metadata, paste("Data to", record$snapshot))
  }
  line <- paste(metadata, collapse = " · ")
  report_raw(
    html = paste0('<header class="report-band"><h1>', report_escape_html(title), "</h1>",
                  if (nzchar(line)) paste0("<p>", report_escape_html(line), "</p>"), "</header>"),
    typst = paste0('#block(width: 100%, fill: rgb("#eef3f6"), inset: (x: 9pt, y: 7pt), radius: 3pt, below: 9pt)[',
                   '#text(size: 14pt, weight: "bold", ', report_typst_string(title), ")",
                   if (nzchar(line)) paste0(' \\ #text(size: 8.5pt, fill: rgb("#637485"), ', report_typst_string(line), ")"),
                   "]"))
}

report_purpose <- function(text) cat(text, "\n\n", sep = "")

# A one-row table of the few numbers a reader needs; labels carry the units.
report_key <- function(values) {
  values <- values[!vapply(values, function(value) is.null(value) || identical(value, ""), logical(1))]
  if (!length(values)) return(invisible(NULL))
  fields <- paste0("k", seq_along(values))
  report_table(list(setNames(lapply(values, function(value) if (is.numeric(value)) report_number(value) else value), fields)),
               setNames(names(values), fields))
}

report_checks <- function(record, items = character()) {
  calculation <- record$execution$calculation
  completed <- is.list(calculation) && isTRUE(calculation$exit_code == 0)
  parts <- c(if (completed) "Run completed without errors", items[nzchar(items)])
  if (length(parts)) cat("**Checks:** ", paste(parts, collapse = "; "), ".\n\n", sep = "")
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
  cat("**Inputs used:** ", paste(items, collapse = "; "), ".\n\n", sep = "")
}

report_plot <- function(series, field, label, points = character(), upper = NULL, reference = NULL) {
  panel_title <- attr(series, "panel_title")
  valid <- vapply(series, function(rows) report_has(rows, "year") && report_has(rows, field), logical(1))
  series <- series[valid]
  if (!length(series)) { cat("No saved values are available for this plot.\n\n"); return(invisible(NULL)) }
  years <- unlist(lapply(series, function(rows) vapply(rows, function(row) row$year, numeric(1))))
  values <- unlist(lapply(series, function(rows) vapply(rows, function(row) row[[field]], numeric(1))))
  scale <- if (field == "catch_t" && max(abs(c(values, upper))) >= 10000) 1000 else 1
  if (scale == 1000) label <- sub("t/y", "1,000 t/y", label, fixed = TRUE)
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
    if (length(catch)) report_plot(list(Removals = catch), "catch_t", "Catch (t/y)") else {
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


report_cpue_table <- function(analyses, series = NULL) {
  rows <- lapply(seq_along(analyses), function(i) {
    x <- analyses[[i]]
    values <- if (!is.null(series) && length(series) >= i) series[[i]] else x$series
    row <- list(analysis = sub("CPUE analysis ", "", names(analyses)[i], fixed = TRUE),
      used = x$sets_used, excluded = x$sets_excluded, dispersion = x$dispersion,
      final_index = if (report_has(values, "index")) tail(values, 1)[[1]]$index else NULL)
    lapply(row, function(value) if (is.numeric(value)) report_number(value) else value)
  })
  columns <- c(analysis = "Analysis", used = "Records used", excluded = "Records dropped",
               dispersion = "Dispersion", final_index = "Final-year index")
  columns <- columns[vapply(names(columns), function(field) any(vapply(rows, function(row) !is.null(row[[field]]), logical(1))), logical(1))]
  report_table(rows, columns)
}

report_cpue_diagnostics <- function(analyses) {
  converged <- unlist(lapply(analyses, `[[`, "converged"))
  scores <- unlist(lapply(analyses, `[[`, "score_residual"))
  c(if (length(converged)) {
      if (!all(converged)) "Review: a CPUE model did not converge" else if (length(analyses) > 1L) "both models converged" else "model converged"
    },
    if (length(scores)) paste("largest score residual", report_scalar(max(abs(scores)))))
}

report_cpue_note <- function(analyses, record) {
  methods <- unique(unlist(lapply(analyses, `[[`, "method")))
  if (length(methods)) cat(paste(methods, collapse = "; "), ". ", sep = "")
  cat("Nominal = 1,000 × annual fish / annual hooks; both curves use the same selected records. ")
  targets <- unique(unlist(lapply(analyses, `[[`, "standardisation")))
  if (length(targets)) cat(paste(targets, collapse = "; "), ". ", sep = "")
  thresholds <- vapply(analyses, function(x) if (is.null(x$min_hooks)) 0 else x$min_hooks, numeric(1))
  filtered <- thresholds > 0
  if (any(filtered)) cat("Effort filter: ", paste0(names(analyses)[filtered], " drops records with fewer than ",
    vapply(thresholds[filtered], report_number, character(1)), " hooks", collapse = "; "), ". ", sep = "")
  cat("The relative index passed to assessment equals one in its first year.\n\n")
}

report_fit_checks <- function(row) {
  status <- report_fit_status(row)
  if (identical(status, "Pass")) "fit converged and numerical checks passed" else status
}

report_assessment <- function(result, record, individual = FALSE) {
  if (individual) {
    rows <- result$series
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
        if (is.null(final$year)) "Final B/K" else paste0("Final B/K (", final$year, ")"))))
    details <- report_fit_checks(result)
    if (!is.null(result$balance_residual_t)) details <- c(details, paste0("balance residual ", report_scalar(result$balance_residual_t), " t",
      if (!is.null(result$balance_tolerance_t)) paste0(" (tolerance ", report_scalar(result$balance_tolerance_t), " t)") else ""))
    if (!is.null(result$projected_gradient_logK)) details <- c(details, paste0("projected gradient ", report_scalar(result$projected_gradient_logK),
      if (!is.null(result$gradient_tolerance)) paste0(" (tolerance ", report_scalar(result$gradient_tolerance), ")") else ""))
    if (!is.null(result$active_bound) && !identical(result$active_bound, "none")) details <- c(details, paste0("active bound: ", result$active_bound))
    report_checks(record, details)
  } else {
    report_plot(result$series, "B_over_K", "Start-of-year B/K", upper = 1)
    rows <- lapply(result$diagnostics, function(row) {
      series <- result$series[[row$case]]
      list(case = row$case, r = report_number(row$r), K = report_number(row$K),
           final_B_over_K = if (length(series)) report_number(tail(series, 1)[[1]]$B_over_K) else NULL)
    })
    report_table(rows, c(case = "Case", r = "Fixed r (/y)", K = "Capacity K (t)", final_B_over_K = "Final B/K"))
    statuses <- vapply(result$diagnostics, report_fit_status, character(1))
    cases <- vapply(result$diagnostics, function(row) as.character(row$case), character(1))
    report_checks(record, if (length(statuses) && all(statuses == "Pass")) "all fits converged and passed numerical checks" else
      paste0(cases, ": ", vapply(result$diagnostics, report_fit_checks, character(1))))
  }
  cat("B/K uses each case's carrying capacity. Fitted parameters and next-year biomass pass to management trial preparation.\n\n")
}

report_mse_metrics <- function(metrics, assumptions = list()) {
  threshold <- if (is.null(assumptions$depletion_threshold)) "threshold" else report_scalar(assumptions$depletion_threshold)
  metrics <- lapply(metrics, function(row) lapply(row, function(value) if (is.numeric(value)) report_number(value) else value))
  report_table(metrics, c(name = "Rule", mean_catch_t = "Mean catch (t/y)", final_B_over_K = "Final B/K",
    below_threshold_percent = paste0("Below ", threshold, " (%)"),
    catch_change_percent = "Catch change (%)", shortfall_trials = "Capped trials"))
}

report_mse <- function(result, record, individual = FALSE) {
  series <- if (individual) setNames(list(result$series), result$name) else result$series
  metrics <- if (individual) list(c(list(name = result$name), result$metrics)) else result$metrics
  rule_names <- vapply(metrics, function(row) row$name, character(1))
  if (all(rule_names %in% names(series))) series <- series[rule_names]
  models <- result$operating_models
  catches <- unlist(lapply(models, `[[`, "reference_catch_t"))
  catch_upper <- if (length(catches) && !is.null(result$assumptions$maximum_catch_multiple)) {
    max(catches) * result$assumptions$maximum_catch_multiple
  } else NULL
  report_panels({
    report_plot(series, "B_over_K", "Median end-year B/K", upper = 1,
                reference = result$assumptions$depletion_threshold)
    report_plot(series, "catch_t", "Median catch (t/y)", upper = catch_upper)
  })
  report_mse_metrics(metrics, result$assumptions)
  report_checks(record, if (length(result$boundary_cases)) paste0("Review: assessment cases on search boundaries: ",
    paste(unlist(result$boundary_cases), collapse = ", ")) else character())
  cat("Final B/K is the trial median; below-threshold counts trials with any low-biomass year. ",
      "Catch change includes the first change from reference catch. Capped trials had requested catch above the biomass guardrail. ", sep = "")
  assumptions <- result$assumptions
  counts <- unique(unlist(lapply(metrics, `[[`, "trials")))
  if (length(counts) == 1L) cat(counts, " trials per rule; ", sep = "")
  if (!is.null(assumptions$years)) cat(assumptions$years, " future years; ", sep = "")
  if (length(models)) cat(length(models), " fitted cases; ", sep = "")
  if (length(assumptions$scenarios)) cat(length(assumptions$scenarios), " growth scenarios. ", sep = "")
  cat("All rules use the same saved errors and cases, with equal case/scenario weights. ")
  if (!is.null(assumptions$maximum_harvest_rate)) cat("Realised catch is capped at ",
    100 * assumptions$maximum_harvest_rate, "% of starting biomass. ", sep = "")
  if (!is.null(assumptions$depletion_threshold)) cat("Dotted line: B/K = ", report_scalar(assumptions$depletion_threshold), ". ", sep = "")
  cat("\n\n")
}

report_scope <- function(job, result, record) {
  public <- !is.null(record$data_source) && (!is.null(record$data_source$cpue_scope) || identical(result$data_kind, "public-wcpfc"))
  if (public && grepl("^cpue", job)) {
    # Source coverage can extend beyond this run's saved annual series.
    scope <- sub("[[:space:]]*[,;]?[[:space:]]*[0-9]{4}[[:space:]]*[–—-][[:space:]]*[0-9]{4}[[:space:]]*$",
                 "", record$data_source$cpue_scope)
    rows <- result$series
    if (!report_has(rows, "year")) rows <- unlist(rows, recursive = FALSE, use.names = FALSE)
    years <- report_years(rows)
    scope <- c(scope, years)
    cat("**Scope:** ", paste(scope[nzchar(scope)], collapse = ", "),
        "; aggregate records without vessel effects or confidence intervals.\n\n", sep = "")
  } else if (public && grepl("^mse", job)) {
    cat("**Scope:** these illustrative trials use simplified fitted cases and errors; trial fractions are not calibrated management risks.\n\n")
  } else if (public && grepl("^(assessment|prepare)", job)) {
    cat("**Scope:** selected-fleet CPUE and stock-wide catches are combined only to illustrate the workflow.\n\n")
  } else if (grepl("^(cpue|assessment|mse)", job)) {
    cat("**Scope:** illustrative results under the saved data and model assumptions.\n\n")
  }
}


report_record <- function(record) {
  report_raw(html = '<footer class="report-record">',
             typst = '#block(above: 12pt, width: 100%, stroke: (top: 0.5pt + rgb("#dce3e8")), inset: (top: 5pt))[\n#set text(size: 7.5pt, fill: rgb("#7a8794"))')
  links <- if (report_is_html()) {
    c("[Saved results](report-data.json)", "[Run record](record.json)")
  } else "Saved files: `report-data.json` · `record.json`"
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

report_purposes <- c(
  submission = "The catch and effort records submitted by the data provider, before checks.",
  qc = "Checks the submitted records and returns any that fail for correction.",
  database = "The checked records and annual catches, saved as a database snapshot.",
  extract = "The records selected for CPUE, with the annual catches used by the assessment.",
  cpue_a = "Estimates an annual CPUE index from the selected catch and effort records.",
  cpue_b = "Estimates an annual CPUE index from the selected catch and effort records.",
  cpue_summary = "Compares CPUE indices A and B, each relative to its own first year.",
  prepare_a = "Pairs CPUE index A with annual catches, year by year, for the assessment.",
  prepare_b = "Pairs CPUE index B with annual catches, year by year, for the assessment.",
  assessment = "Fits a surplus-production model to the CPUE index and catches, with the growth rate fixed.",
  assessment_summary = "Compares the four fitted assessment cases.",
  mse_prepare = "Sets up the management trials from the fitted assessment cases.",
  mse_rule = "Tests one harvest rule over simulated future years.",
  mse_summary = "Compares the three harvest rules over the same simulated futures.",
  cpue_report = "Summarises both CPUE analyses for the assessment team.",
  assessment_report = "Summarises the four assessment fits for the management trials.",
  mse_report = "Summarises the management trials of the three harvest rules.")

report_result_view <- function(job, result, record) {
  titles <- c(submission = "Submitted data", qc = "Data checks", database = "Database snapshot",
    extract = "Extracted analysis data", cpue_a = "CPUE analysis A", cpue_b = "CPUE analysis B", cpue_summary = "CPUE comparison",
    prepare_a = "Assessment inputs A", prepare_b = "Assessment inputs B", assessment_a1 = "Assessment A1",
    assessment_a2 = "Assessment A2", assessment_b1 = "Assessment B1", assessment_b2 = "Assessment B2",
    assessment_summary = "Assessment comparison", mse_prepare = "Management trial inputs",
    mse_constant = "Constant catch", mse_index = "Index rule", mse_buffered = "Buffered rule", mse_summary = "Management comparison")
  if (!job %in% names(titles)) stop("No saved-result presentation for job: ", job)
  title <- if (is.null(record$title)) titles[[job]] else record$title
  rows <- if (!is.null(result$sets)) result$sets else if (!is.null(result$rows) && is.list(result$rows)) result$rows else result$annual
  if (is.null(rows) && !is.null(result$series)) rows <- if (report_has(result$series, "year")) result$series else result$series[[1]]
  report_header(title, record, rows, job)
  purpose <- if (grepl("^assessment_[ab][0-9]$", job)) "assessment" else if (job %in% c("mse_constant", "mse_index", "mse_buffered")) "mse_rule" else job
  report_purpose(if (purpose == "mse_rule" && !is.null(result$description)) result$description else report_purposes[[purpose]])
  if (job %in% c("submission", "extract")) {
    report_data_plot(result$sets, if (job == "extract") result$catch else NULL, field = "hooks")
    annual <- report_annual(result$sets)
    report_key(list(Records = length(result$sets), Years = report_years(result$sets),
      "Effort (million hooks)" = if (length(annual)) sum(vapply(annual, function(row) row$hooks, numeric(1))) / 1e6 else NULL,
      Strata = if (length(result$sets) && !is.null(result$sets[[1]]$stratum)) length(unique(unlist(lapply(result$sets, `[[`, "stratum")))) else NULL,
      "Catch years" = if (length(result$catch)) report_years(result$catch) else NULL))
    report_checks(record)
    cat(if (job == "submission") "Released fish counts and fishing effort enter data checks. Annual removals in tonnes are kept separately for assessment.\n\n" else
      "Selected fish counts and effort pass to CPUE; annual removals pass to assessment input preparation. The exact SQL and source-row identifiers are kept in Data.\n\n")
  } else if (job == "qc") {
    report_table(result$checks, c(check = "Data check", result = "Result"))
    report_key(list("Accepted records" = result$rows, "Returned for correction" = length(result$returned)))
    report_checks(record)
    cat("Accepted records pass to the database snapshot. Released zero catches remain observations; missing or suppressed values are not treated as zeros.\n\n")
  } else if (job == "database") {
    report_panels({
      report_plot(list(Records = result$annual), "observations", "Released records")
      report_plot(list(Removals = result$annual), "catch_t", "Catch (t/y)")
    })
    report_key(list(Records = result$rows, "First year" = result$first_year, "Last year" = result$last_year))
    report_checks(record)
    cat("The saved SQLite snapshot contains fishing records and annual removals. Extraction selects the CPUE records; removals remain a separate annual series.\n\n")
  } else if (job %in% c("cpue_a", "cpue_b")) {
    report_rate_plot(result$series)
    analyses <- setNames(list(result), toupper(sub("cpue_", "", job)))
    final <- if (report_has(result$series, "index")) tail(result$series, 1)[[1]] else NULL
    report_key(setNames(list(result$sets_used, result$sets_excluded, report_years(result$series), final$index, result$dispersion),
      c("Records used", "Records dropped", "Years", if (is.null(final$year)) "Final-year index" else paste0("Index ", final$year, " (first year = 1)"), "Dispersion")))
    report_checks(record, report_cpue_diagnostics(analyses))
    report_cpue_note(analyses, record)
  } else if (job == "cpue_summary") {
    report_plot(result$series, "index", "CPUE relative to first year")
    report_cpue_table(result$analyses, result$series)
    report_checks(record, report_cpue_diagnostics(result$analyses))
    cat("Both indices equal one in their own first year. A and B use their recorded adjustments and effort filters; each passes independently to assessment input preparation.\n\n")
  } else if (job %in% c("prepare_a", "prepare_b")) {
    rows <- if (!is.null(result$rows)) result$rows else result$series
    report_panels({
      report_plot(list(Index = rows), "index", "Relative CPUE")
      report_plot(list(Removals = rows), "catch_t", "Catch (t/y)")
    })
    final <- if (length(rows)) tail(rows, 1)[[1]] else NULL
    report_key(list("Annual pairs" = length(rows), Years = report_years(rows),
      "Final-year index" = final$index, "Final-year catch (t)" = final$catch_t))
    report_checks(record, report_pairs_check(rows))
    cat("These paired annual values are the inputs to the two fixed-growth assessment cases.\n\n")
  } else if (grepl("^assessment_", job)) {
    report_assessment(result, record, individual = job != "assessment_summary")
  } else if (job == "mse_prepare") {
    models <- lapply(result$operating_models, function(model) {
      list(name = model$name, first_year = model$first_year, starting_depletion = report_number(model$B / model$K),
           reference_catch_t = report_number(model$reference_catch_t))
    })
    report_table(models, c(name = "Case", first_year = "First future year", starting_depletion = "Starting B/K", reference_catch_t = "Reference catch (t/y)"))
    assumptions <- result$assumptions
    report_key(list("Future years" = assumptions$years, "Trials per case and scenario" = assumptions$replicates,
      "Growth CV" = assumptions$growth_cv, "Observation CV" = assumptions$observation_cv))
    streams <- length(result$error_streams)
    expected <- length(models) * length(assumptions$scenarios) * assumptions$replicates
    report_checks(record, c(if (streams == expected) paste0(streams, " saved error streams match the trial design") else
      paste0("Review: ", streams, " saved error streams for ", expected, " planned trials"),
      if (any(vapply(result$operating_models, function(model) isTRUE(model$boundary_fit), logical(1))))
        "Review: one or more fitted cases are on an assessment search boundary"))
    cat(length(models), " cases × ", length(assumptions$scenarios), " scenarios × ", assumptions$replicates, " trials. ", sep = "")
    if (!is.null(assumptions$seed)) cat("Seed: ", assumptions$seed, ". ", sep = "")
    cat("Each rule receives the same cases and errors, starting after the final historical catch.\n\n")
  } else {
    report_mse(result, record, individual = job != "mse_summary")
  }
  if (identical(result$converged, FALSE)) cat("**Review:** CPUE model did not converge.\n\n")
  report_scope(job, result, record)
  report_inputs(record)
  report_record(record)
}

report_full_view <- function(job, result, record) {
  titles <- c(cpue_report = "CPUE analysis", assessment_report = "Assessment results", mse_report = "Management trial results")
  if (!job %in% names(titles)) stop("No formal saved-result presentation for job: ", job)
  rows <- if (length(result$series)) result$series[[1]] else NULL
  report_header(if (is.null(record$title)) titles[[job]] else record$title, record, rows, job)
  report_purpose(report_purposes[[job]])
  if (job == "cpue_report") {
    rates <- unlist(lapply(result$series, function(rows) {
      unlist(lapply(rows, function(row) c(row$nominal_cpue, row$standardised_cpue)))
    }))
    upper <- if (length(rates)) max(rates) else NULL
    if (length(result$series) >= 2L) report_panels({
      report_rate_plot(result$series[[1]], "Analysis A", upper)
      report_rate_plot(result$series[[2]], "Analysis B", upper)
    }) else report_rate_plot(result$series[[1]])
    report_cpue_table(result$analyses, result$series)
    report_checks(record, report_cpue_diagnostics(result$analyses))
    report_cpue_note(result$analyses, record)
    cat("Final-year index is the last standardised value relative to its first year. Dispersion is Pearson residual sum of squares / residual df.\n\n")
  } else if (job == "assessment_report") {
    report_assessment(result, record)
    cat("Schaefer fits start biomass at K and fit K/q to annual log indices, with r fixed in each case and catches in tonnes.\n\n")
  } else {
    report_mse(result, record)
    cat("Constant catch holds the reference catch; the index rule follows recent observed CPUE; the buffered rule adds its saved step, buffer and annual change limit. No assessment is refitted during the trials.\n\n")
  }
  report_scope(job, result, record)
  report_inputs(record)
  report_record(record)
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
