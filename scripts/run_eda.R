#!/usr/bin/env Rscript
# Run from any working directory; explicit relative paths use that directory.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this entry point using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
for (file in c("data.R", "eda.R", "eda_plots.R", "model_plots.R", "report_models.R", "eda_report.R")) {
  source(file.path(project_root, "R", file))
}

main <- function(args) {
  help <- paste(
    "Housing data: basic exploratory data analysis (base R)",
    "Usage: Rscript scripts/run_eda.R [options]",
    "  --data PATH      CSV input (default: project data.csv)",
    "  --output PATH    Report directory (default: project outputs)",
    "  --help           Show this help",
    "",
    "The source audit covers every input row. Exploration uses all retained rows.",
    sep = "\n")
  if ("--help" %in% args) { cat(help, "\n"); return(invisible(NULL)) }
  data_path <- file.path(project_root, "data.csv")
  output_dir <- file.path(project_root, "outputs")
  if (length(args) %% 2 != 0) stop("Options require a value. Use --help for usage.")
  if (length(args)) {
    flags <- args[seq(1L, length(args), by = 2L)]
    if (anyDuplicated(flags)) stop("Each option may be specified only once.")
    for (i in seq(1L, length(args), by = 2L)) {
      flag <- args[[i]]
      value <- args[[i + 1L]]
      if (!flag %in% c("--data", "--output")) stop("Unknown option: ", flag, ". Use --help for usage.")
      if (!nzchar(trimws(value))) stop("Paths must not be empty.")
      if (flag == "--data") data_path <- value else output_dir <- value
    }
  }
  data_path <- normalizePath(data_path, winslash = "/", mustWork = TRUE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  output_names <- c(eda_output_names(), "eda.html",
                    "eda_metadata.txt", "code_manifest.csv", "sessionInfo.txt")
  # Check before any output is written, including case-insensitive Windows paths.
  path_key <- function(x) if (.Platform$OS.type == "windows") tolower(x) else x
  if (path_key(dirname(data_path)) == path_key(output_dir) &&
      path_key(basename(data_path)) %in% path_key(output_names)) {
    stop("Output directory would overwrite the input file.")
  }
  eda <- compute_eda(data_path)
  write_eda_outputs(eda, output_dir)
  write_eda_report(eda, output_dir)
  writeLines(c(paste0("data_md5=", eda$source_md5), paste0("source_rows=", eda$raw_n),
               paste0("retained_rows=", eda$clean_n), paste0("excluded_rows=", eda$excluded_n),
               "scope=full-source quality audit; all-retained-row exploration",
               paste0("R_version=", getRversion())), file.path(output_dir, "eda_metadata.txt"))
  capture.output(sessionInfo(), file = file.path(output_dir, "sessionInfo.txt"))
  code_files <- c("R/data.R", "R/eda.R", "R/eda_plots.R", "R/model_plots.R", "R/report_models.R", "R/eda_report.R", "R/features.R", "R/models.R",
                  "scripts/run_eda.R", "scripts/run_features.R", "scripts/run_models.R", "scripts/run_tuning.R", "scripts/run_final.R")
  write.csv(data.frame(file = code_files, md5 = unname(tools::md5sum(file.path(project_root, code_files)))),
            file.path(output_dir, "code_manifest.csv"), row.names = FALSE)
  cat("\nEDA complete:", format(eda$clean_n, big.mark = ","), "retained records.\n",
      "Report:", file.path(output_dir, "eda.html"), "\n")
  invisible(eda)
}

tryCatch(main(commandArgs(trailingOnly = TRUE)), error = function(e) {
  message("EDA failed: ", conditionMessage(e))
  quit(status = 1L)
})
