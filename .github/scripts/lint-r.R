# Lints the R / R Markdown files of the given project folders, in two passes:
#   1. the rules in .lintr: any lint fails the run (exit status 1)
#   2. advisory rules, stricter than .lintr: reported as warnings, never fail the run
# On GitHub Actions the warnings become annotations on the lines of the pull request.
#
# Usage: Rscript .github/scripts/lint-r.R <project> [<project> ...]
projects <- commandArgs(trailingOnly = TRUE)
if (length(projects) == 0) stop("Pass at least one project folder")

# Rules that only warn: lines up to 80 characters and snake_case names
advisory_linters <- list(
  line_length_linter = lintr::line_length_linter(80),
  object_name_linter = lintr::object_name_linter()
)

on_github <- identical(Sys.getenv("GITHUB_ACTIONS"), "true")

report_warning <- function(lint, file) {
  if (on_github) {
    # GitHub workflow command: shows a warning on that line of the pull request
    cat(sprintf(
      "::warning file=%s,line=%d,col=%d,title=%s::%s\n",
      file, lint$line_number, lint$column_number, lint$linter, lint$message
    ))
  } else {
    cat(sprintf(
      "warning: %s:%d:%d: %s [%s]\n",
      file, lint$line_number, lint$column_number, lint$message, lint$linter
    ))
  }
}

files <- unlist(lapply(
  projects, list.files,
  pattern = "\\.(R|Rmd)$", recursive = TRUE, full.names = TRUE
))

errors <- 0
warnings <- 0
for (f in files) {
  lints <- lintr::lint(f)
  if (length(lints) > 0) print(lints)
  errors <- errors + length(lints)

  advisory <- lintr::lint(f, linters = advisory_linters)
  # file is relative to the repo root, as GitHub annotations expect
  for (lint in advisory) report_warning(lint, f)
  warnings <- warnings + length(advisory)
}

cat(length(files), "files checked,", errors, "lints,", warnings, "warnings\n")
quit(status = as.integer(errors > 0))
