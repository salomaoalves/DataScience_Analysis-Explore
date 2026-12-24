# Lints the R / R Markdown files of the given project folders with the rules in .lintr.
# Usage: Rscript .github/scripts/lint-r.R <project> [<project> ...]
# Exits with status 1 if any lint is found.
projects <- commandArgs(trailingOnly = TRUE)
if (length(projects) == 0) stop("Pass at least one project folder")

files <- unlist(lapply(
  projects, list.files,
  pattern = "\\.(R|Rmd)$", recursive = TRUE, full.names = TRUE
))

total <- 0
for (f in files) {
  lints <- lintr::lint(f)
  if (length(lints) > 0) print(lints)
  total <- total + length(lints)
}

cat(length(files), "files checked,", total, "lints\n")
quit(status = as.integer(total > 0))
