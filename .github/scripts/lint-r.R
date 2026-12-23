# Lints every R / R Markdown file of the repo with the rules in .lintr.
# olist-sql is skipped: it has its own workflow. Exits with status 1 if any lint is found.
files <- list.files(".", pattern = "\\.(R|Rmd)$", recursive = TRUE)
files <- files[!startsWith(files, "olist-sql/")]

total <- 0
for (f in files) {
  lints <- lintr::lint(f)
  if (length(lints) > 0) print(lints)
  total <- total + length(lints)
}

cat(length(files), "files checked,", total, "lints\n")
quit(status = as.integer(total > 0))
