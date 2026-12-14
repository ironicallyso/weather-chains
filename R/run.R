# Orchestration: evaluate a chain, store the results, render the report. Each
# run gets its own timestamped directory so nothing is ever overwritten.

output_dir_stamp_format <- "%Y%m%d-%H%M%S"
# Bounds the -2, -3, ... search so a bug can't loop forever; far above any
# plausible number of runs started within one second.
output_dir_max_attempts <- 100L
report_template_name <- "chain_report.qmd"
report_output_name <- "report.html"
results_file_name <- "results.rds"
# The report's title is the chain's own, passed as a metadata file so any
# characters in it survive without shell or YAML quoting.
report_meta_file_name <- "report-meta.yml"

# dir.create() is the existence test and the creation in one step: it returns
# FALSE if the directory was already there, so two racing runs cannot both
# claim the same folder.
new_output_dir <- function(chain_id, root = wc_params()$output_root,
                           now = Sys.time()) {
  base <- file.path(root, chain_id, format(now, output_dir_stamp_format))
  for (attempt in seq_len(output_dir_max_attempts)) {
    candidate <- if (attempt == 1L) base else paste0(base, "-", attempt)
    if (!dir.exists(candidate) && dir.create(candidate, recursive = TRUE)) {
      return(candidate)
    }
  }
  stop("could not create a new output directory under ", dirname(base),
       " after ", output_dir_max_attempts, " attempts", call. = FALSE)
}

# Looked up at call time (not top level) so it resolves in the installed or
# pkgload-loaded package alike.
report_template <- function() {
  path <- system.file("report", report_template_name, package = "weatherchains")
  if (!nzchar(path)) stop("report template not found in the package", call. = FALSE)
  path
}

render_report <- function(dir, title) {
  if (Sys.which("quarto") == "") stop("quarto is not on the PATH", call. = FALSE)
  yaml::write_yaml(list(title = title), file.path(dir, report_meta_file_name))
  # Rendering inside the run dir keeps Quarto's scratch files out of the
  # project and makes the report's relative paths self-contained.
  # system2 warns on a non-zero exit; the status is handled explicitly below.
  out <- suppressWarnings(withr::with_dir(dir, system2(
    "quarto",
    c("render", report_template_name, "--output", report_output_name,
      "--metadata-file", report_meta_file_name,
      "-P", paste0("results:", results_file_name)),
    stdout = TRUE, stderr = TRUE)))
  status <- attr(out, "status") %||% 0L
  if (status != 0L) {
    stop("quarto render failed (exit ", status, "):\n",
         paste(out, collapse = "\n"), call. = FALSE)
  }
  invisible(file.path(dir, report_output_name))
}

# `...` goes to evaluate_chain (ctx_overrides, registry, triggers) so tests and
# callers can swap data sources without a second code path.
run_chain <- function(path, refresh = FALSE, render = TRUE, ...) {
  args <- list(...)
  args$ctx_overrides <- utils::modifyList(args$ctx_overrides %||% list(),
                                          list(refresh = refresh))
  # Validate against the registry actually used, so injected test types pass.
  chain <- read_chain(path, known_tests = names(args$registry %||% wc_test_registry()))
  # Warnings (e.g. a source down, so a stale cached copy was used) are kept
  # for the report and still reach the console: not muffled.
  warnings <- character()
  result <- withCallingHandlers(
    do.call(evaluate_chain, c(list(chain), args)),
    warning = function(w) warnings <<- c(warnings, conditionMessage(w)))
  result$run_meta$warnings <- unique(warnings)

  dir <- new_output_dir(chain$id)
  saveRDS(result, file.path(dir, results_file_name))
  file.copy(path, file.path(dir, basename(path)))
  if (render) {
    file.copy(report_template(), file.path(dir, report_template_name))
    render_report(dir, chain$title)
  }
  dir
}
