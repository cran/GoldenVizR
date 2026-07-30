#' Render a GoldenViz report as HTML
#'
#' @param report A `goldenviz_report` object returned by `analyze_plot()`.
#' @param include_passed Whether passed checks should be included.
#' @return An `htmltools` browsable tag object.
#' @export
render_report <- function(report, include_passed = TRUE) {
  check_htmltools()
  validate_goldenviz_report(report)
  include_passed <- isTRUE(include_passed)

  htmltools::browsable(report_html_document(report, include_passed))
}

#' Save a GoldenViz report as standalone HTML
#'
#' @param report A `goldenviz_report` object returned by `analyze_plot()`.
#' @param path Output HTML path.
#' @param include_passed Whether passed checks should be included.
#' @return Invisibly returns `path`.
#' @export
save_report <- function(
  report,
  path = "goldenviz-report.html",
  include_passed = TRUE
) {
  check_htmltools()
  validate_goldenviz_report(report)

  htmltools::save_html(
    report_html_document(report, isTRUE(include_passed)),
    file = path
  )

  invisible(path)
}

#' View a GoldenViz report
#'
#' @param report A `goldenviz_report` object returned by `analyze_plot()`.
#' @param include_passed Whether passed checks should be included.
#' @return Invisibly returns the rendered report.
#' @export
view_report <- function(report, include_passed = TRUE) {
  rendered <- render_report(report, include_passed = include_passed)

  viewer <- getOption("viewer")
  if (is.function(viewer)) {
    path <- tempfile("goldenviz-report-", fileext = ".html")
    save_report(report, path, include_passed = include_passed)
    viewer(path)
  } else {
    path <- tempfile("goldenviz-report-", fileext = ".html")
    save_report(report, path, include_passed = include_passed)
    utils::browseURL(path)
  }

  invisible(rendered)
}

validate_goldenviz_report <- function(report) {
  if (inherits(report, "goldenviz_report")) {
    return(invisible(report))
  }

  if (inherits(report, "ggplot")) {
    stop(
      "Expected a goldenviz_report, not a ggplot object. ",
      "Call analyze_plot() first.",
      call. = FALSE
    )
  }

  if (is.raw(report)) {
    stop(
      "Expected a goldenviz_report, not a raw object. ",
      "Call analyze_plot() first.",
      call. = FALSE
    )
  }

  stop(
    "Expected a goldenviz_report object returned by analyze_plot().",
    call. = FALSE
  )
}

check_htmltools <- function() {
  if (!requireNamespace("htmltools", quietly = TRUE)) {
    stop(
      "The htmltools package is required to render GoldenViz HTML reports.",
      call. = FALSE
    )
  }
}

report_html_document <- function(report, include_passed) {
  htmltools::tagList(
    htmltools::tags$head(report_html_css()),
    htmltools::tags$main(
      class = "gv-report",
      htmltools::tags$section(
        class = "gv-card",
        htmltools::tags$div(
          class = "gv-header",
          htmltools::tags$div(
            htmltools::tags$h1("GoldenVizR report"),
            htmltools::tags$p("Visual QA for the 25 Golden Rules")
          ),
          report_status_badge(report$summary$status[[1]])
        ),
        summary_chips(report),
        report_section(
          "Needs attention",
          report$rule_results[report$rule_results$status %in% c("FAIL", "WARNING"), ],
          open = TRUE
        ),
        if (include_passed) {
          report_section(
            "Passed checks",
            report$rule_results[report$rule_results$status == "PASS", ],
            open = FALSE
          )
        },
        report_section(
          "Info / not assessed",
          report$rule_results[report$rule_results$status == "INFO", ],
          open = FALSE
        )
      )
    )
  )
}

report_html_css <- function() {
  htmltools::tags$style(htmltools::HTML("
    .gv-report {
      box-sizing: border-box;
      min-height: 100vh;
      margin: 0;
      padding: 32px;
      background: #f6f7f9;
      color: #1f2937;
      font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
    }
    .gv-report * { box-sizing: border-box; }
    .gv-card {
      max-width: 980px;
      margin: 0 auto;
      padding: 28px;
      background: #ffffff;
      border: 1px solid #e5e7eb;
      border-radius: 12px;
      box-shadow: 0 12px 30px rgba(15, 23, 42, 0.08);
    }
    .gv-header {
      display: flex;
      gap: 16px;
      align-items: flex-start;
      justify-content: space-between;
      margin-bottom: 20px;
    }
    .gv-header h1 {
      margin: 0;
      font-size: 28px;
      line-height: 1.2;
      letter-spacing: 0;
    }
    .gv-header p {
      margin: 6px 0 0;
      color: #6b7280;
      font-size: 15px;
    }
    .gv-chips {
      display: flex;
      flex-wrap: wrap;
      gap: 8px;
      margin: 0 0 24px;
    }
    .gv-chip, .gv-status {
      display: inline-flex;
      align-items: center;
      border: 1px solid #d1d5db;
      border-radius: 999px;
      padding: 5px 10px;
      background: #f9fafb;
      color: #374151;
      font-size: 12px;
      font-weight: 700;
      text-transform: uppercase;
      white-space: nowrap;
    }
    .gv-section-details {
      margin-top: 24px;
      border: 1px solid #e5e7eb;
      border-radius: 12px;
      overflow: hidden;
      background: #ffffff;
    }
    .gv-section-details summary {
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 16px;
      padding: 14px 16px;
      cursor: pointer;
      border-bottom: 1px solid #edf0f3;
      list-style: none;
      background: #fbfcfe;
    }
    .gv-section-details summary::-webkit-details-marker { display: none; }
    .gv-section-title {
      color: #111827;
      font-size: 17px;
      line-height: 1.3;
      font-weight: 800;
      letter-spacing: 0;
    }
    .gv-section-count {
      color: #6b7280;
      font-size: 12px;
      font-weight: 700;
      text-transform: uppercase;
      white-space: nowrap;
    }
    .gv-section-body { padding: 0; }
    .gv-empty {
      margin: 0;
      padding: 16px;
      color: #6b7280;
      font-size: 14px;
    }
    .gv-table {
      width: 100%;
      border-collapse: collapse;
      table-layout: fixed;
    }
    .gv-table th,
    .gv-table td {
      padding: 13px 14px;
      border-top: 1px solid #edf0f3;
      text-align: left;
      vertical-align: top;
      font-size: 13px;
      line-height: 1.45;
    }
    .gv-table tr:first-child th { border-top: 0; }
    .gv-table th {
      color: #4b5563;
      background: #f9fafb;
      font-size: 11px;
      font-weight: 800;
      text-transform: uppercase;
      letter-spacing: 0;
    }
    .gv-col-rule { width: 34%; }
    .gv-col-status { width: 116px; }
    .gv-col-family { width: 150px; }
    .gv-rule-id-pill {
      display: inline-flex;
      min-width: 36px;
      justify-content: center;
      margin-right: 8px;
      padding: 2px 7px;
      border-radius: 999px;
      background: #f3f4f6;
      color: #111827;
      font-size: 12px;
      font-weight: 800;
    }
    .gv-rule-name {
      color: #111827;
      font-weight: 700;
    }
    .gv-family-name {
      color: #4b5563;
      font-size: 12px;
      font-weight: 800;
      text-transform: uppercase;
    }
    .gv-rule-message-cell {
      margin: 0;
      color: #4b5563;
      font-size: 13px;
      line-height: 1.45;
    }
    .gv-row-pass { background: #f7fdf9; }
    .gv-row-warning { background: #fffbeb; }
    .gv-row-fail { background: #fef2f2; }
    .gv-row-info { background: #f8fafc; }
    .gv-status-pass { border-color: #bbf7d0; background: #dcfce7; color: #166534; }
    .gv-status-warning { border-color: #fed7aa; background: #ffedd5; color: #9a3412; }
    .gv-status-fail { border-color: #fecaca; background: #fee2e2; color: #991b1b; }
    .gv-status-info { border-color: #bfdbfe; background: #dbeafe; color: #1e40af; }
    @media (max-width: 640px) {
      .gv-report { padding: 16px; }
      .gv-card { padding: 18px; border-radius: 10px; }
      .gv-header { display: block; }
      .gv-header .gv-status { margin-top: 12px; }
      .gv-table { table-layout: auto; }
      .gv-col-family { display: none; }
      .gv-table th:nth-child(3),
      .gv-table td:nth-child(3) { display: none; }
    }
  "))
}

summary_chips <- function(report) {
  counts <- report$status_counts
  htmltools::tags$div(
    class = "gv-chips",
    summary_chip("Checked", report$summary$checked_rules[[1]]),
    summary_chip("PASS", counts[["PASS"]], "pass"),
    summary_chip("WARNING", counts[["WARNING"]], "warning"),
    summary_chip("FAIL", counts[["FAIL"]], "fail"),
    summary_chip("INFO", counts[["INFO"]], "info")
  )
}

summary_chip <- function(label, value, status = NULL) {
  class <- "gv-chip"
  if (!is.null(status)) {
    class <- paste(class, paste0("gv-status-", status))
  }

  htmltools::tags$span(class = class, paste(label, value, sep = ": "))
}

report_status_badge <- function(status) {
  display <- toupper(gsub("_", " ", status))
  css_status <- switch(
    status,
    pass = "pass",
    warning = "warning",
    fail = "fail",
    pending_checks = "info",
    "info"
  )

  htmltools::tags$span(
    class = paste("gv-status", paste0("gv-status-", css_status)),
    display
  )
}

report_section <- function(title, rules, open = TRUE) {
  detail_attrs <- list(class = "gv-section-details")
  if (isTRUE(open)) {
    detail_attrs$open <- "open"
  }

  do.call(
    htmltools::tags$details,
    c(
      detail_attrs,
      list(
        htmltools::tags$summary(
          htmltools::tags$span(class = "gv-section-title", title),
          htmltools::tags$span(
            class = "gv-section-count",
            paste(nrow(rules), if (nrow(rules) == 1L) "rule" else "rules")
          )
        ),
        htmltools::tags$div(
          class = "gv-section-body",
          if (nrow(rules) == 0L) {
            htmltools::tags$p(class = "gv-empty", "No rules in this section.")
          } else {
            rule_table(rules)
          }
        )
      )
    )
  )
}

rule_table <- function(rules) {
  htmltools::tags$table(
    class = "gv-table",
    htmltools::tags$colgroup(
      htmltools::tags$col(class = "gv-col-rule"),
      htmltools::tags$col(class = "gv-col-status"),
      htmltools::tags$col(class = "gv-col-family"),
      htmltools::tags$col()
    ),
    htmltools::tags$thead(
      htmltools::tags$tr(
        htmltools::tags$th("Rule"),
        htmltools::tags$th("Status"),
        htmltools::tags$th("Family"),
        htmltools::tags$th("Message")
      )
    ),
    htmltools::tags$tbody(
      lapply(seq_len(nrow(rules)), function(i) {
        rule_row(rules[i, , drop = FALSE])
      })
    )
  )
}

rule_row <- function(rule) {
  status <- tolower(rule$status[[1]])
  htmltools::tags$tr(
    class = paste0("gv-row-", status),
    htmltools::tags$td(
      htmltools::tags$span(class = "gv-rule-id-pill", rule$rule_id[[1]]),
      htmltools::tags$span(class = "gv-rule-name", rule$rule[[1]])
    ),
    htmltools::tags$td(
      htmltools::tags$span(
        class = paste("gv-status", paste0("gv-status-", status)),
        rule$status[[1]]
      )
    ),
    htmltools::tags$td(
      htmltools::tags$span(class = "gv-family-name", rule$family[[1]])
    ),
    htmltools::tags$td(
      htmltools::tags$p(class = "gv-rule-message-cell", rule$message[[1]])
    )
  )
}
