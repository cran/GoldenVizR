find_package_root <- function() {
  path <- normalizePath(getwd(), mustWork = TRUE)
  repeat {
    description <- file.path(path, "DESCRIPTION")
    if (file.exists(description)) {
      fields <- read.dcf(description)
      if (identical(unname(fields[1, "Package"]), "GoldenVizR")) {
        return(path)
      }
    }

    parent <- dirname(path)
    if (identical(parent, path)) {
      return(NULL)
    }
    path <- parent
  }
}

package_root <- function() {
  root <- find_package_root()
  if (is.null(root)) {
    stop("Could not find GoldenVizR package root.", call. = FALSE)
  }

  root
}

source_package_root <- function() {
  root <- find_package_root()
  testthat::skip_if(is.null(root), "Source package root is not available in this check context.")
  root
}

user_facing_files <- function() {
  root <- source_package_root()
  candidates <- c(
    file.path(root, c("DESCRIPTION", "README.md", "NEWS.md")),
    list.files(file.path(root, "R"), pattern = "\\.[Rr]$", full.names = TRUE),
    list.files(file.path(root, "man"), pattern = "\\.Rd$", full.names = TRUE)
  )
  candidates[file.exists(candidates)]
}

test_that("user-facing package files do not reference Python plotting libraries", {
  files <- user_facing_files()
  contents <- vapply(
    files,
    function(file) paste(readLines(file, warn = FALSE), collapse = "\n"),
    character(1),
    USE.NAMES = TRUE
  )

  banned_terms <- c("Python", "Matplotlib", "Seaborn")
  matches <- lapply(banned_terms, function(term) {
    grep(term, contents, ignore.case = TRUE, value = FALSE)
  })
  names(matches) <- banned_terms

  offenders <- unlist(lapply(names(matches), function(term) {
    if (!length(matches[[term]])) {
      return(character())
    }
    paste0(names(contents)[matches[[term]]], " contains ", term)
  }))

  expect_equal(offenders, character())
})

test_that("rule registry exposes exactly R1 through R25", {
  rules <- goldenviz_rules()

  expect_named(rules, c("id", "family", "rule"))
  expect_equal(rules$id, paste0("R", seq_len(25)))
  expect_equal(anyDuplicated(rules$id), 0L)
  expect_false(anyNA(rules$family))
  expect_false(anyNA(rules$rule))
  expect_true(all(nzchar(rules$rule)))
})

test_that("rule families and report statuses stay in the release contract", {
  valid_families <- c("Completeness", "Readability", "Integrity")
  valid_statuses <- c("pending_checks", "pass", "warning", "fail", "not_applicable")

  rules <- goldenviz_rules()
  expect_true(all(rules$family %in% valid_families))
  expect_equal(unique(rules$family), valid_families)

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  report <- analyze_plot(p)

  expect_true(all(report$summary$status %in% valid_statuses))
})

test_that("analyze_plot rejects non-ggplot inputs", {
  expect_error(analyze_plot(data.frame(x = 1)), "ggplot2 plot object", fixed = TRUE)
  expect_error(analyze_plot(NULL), "ggplot2 plot object", fixed = TRUE)
})

test_that("package documentation can be generated", {
  skip_if_not_installed("roxygen2")

  tmp_pkg <- file.path(tempdir(), paste0("GoldenVizR-docs-", Sys.getpid()))
  root <- source_package_root()
  dir.create(tmp_pkg)
  on.exit(unlink(tmp_pkg, recursive = TRUE), add = TRUE)

  file.copy(file.path(root, c("DESCRIPTION", "NAMESPACE")), tmp_pkg)
  dir.create(file.path(tmp_pkg, "R"))
  file.copy(list.files(file.path(root, "R"), full.names = TRUE), file.path(tmp_pkg, "R"))

  expect_no_error(
    roxygen2::roxygenise(tmp_pkg, roclets = "rd", clean = TRUE),
    class = "error"
  )
  expect_true(file.exists(file.path(tmp_pkg, "man", "analyze_plot.Rd")))
  expect_true(file.exists(file.path(tmp_pkg, "man", "goldenviz_rules.Rd")))
})

test_that("R CMD check workflow is present when repository metadata is available", {
  root <- source_package_root()
  workflow <- file.path(root, ".github/workflows/R-CMD-check.yaml")
  skip_if_not(file.exists(workflow))

  contents <- paste(readLines(workflow, warn = FALSE), collapse = "\n")

  expect_match(contents, "r-lib/actions/setup-r@v2", fixed = TRUE)
  expect_match(contents, "r-lib/actions/setup-r-dependencies@v2", fixed = TRUE)
  expect_match(contents, "r-lib/actions/check-r-package@v2", fixed = TRUE)
  expect_match(contents, "needs: check", fixed = TRUE)
})
