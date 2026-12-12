# Run from the repository root.
if (!requireNamespace("rmarkdown", quietly = TRUE)) stop("Install rmarkdown first.")
root <- normalizePath(".")
dir.create("outputs", showWarnings = FALSE)
rmarkdown::render("reports/analysis.Rmd", output_format = "html_document",
                  output_file = "analysis.html", output_dir = file.path(root, "outputs"),
                  knit_root_dir = root)
