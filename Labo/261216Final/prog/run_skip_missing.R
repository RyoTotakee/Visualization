#!/usr/bin/env Rscript
# Runs Visualization.R one top-level expression at a time and skips the ones that fail
# (missing data such as the AIM-LU grids or the biodiversity outputs). The figures that can be
# made are saved by Visualization.R itself; every ggplot left in the session is also saved to
# output/<run>/panels so that panels of figures that could not be assembled are kept.
#   DATA_VERSION=261203ite1 Rscript prog/run_skip_missing.R

prog_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
exprs <- parse(file.path(prog_dir, "Visualization.R"), keep.source = TRUE)
lines <- vapply(attr(exprs, "srcref"), function(s) s[[1]], integer(1))
log <- data.frame(line = integer(0), status = character(0), message = character(0))
for (i in seq_along(exprs)) {
  started <- Sys.time()
  res <- tryCatch({ eval(exprs[[i]], envir = globalenv()); "ok" },
                  error = function(e) paste("error:", conditionMessage(e)))
  if (res != "ok") {
    # a failed ggsave leaves an empty image behind; remove what the step wrote
    if (exists("output_root", envir = globalenv())) {
      written <- list.files(output_root, recursive = TRUE, full.names = TRUE)
      unlink(written[file.mtime(written) >= started])
    }
    message(sprintf("[skip] line %d: %s", lines[[i]], substr(res, 1, 200)))
    log[nrow(log) + 1, ] <- list(lines[[i]], "skipped", substr(res, 1, 300))
  }
}
if (exists("output_root", envir = globalenv())) {
  write.csv(log, file.path(output_root, "skipped_steps.csv"), row.names = FALSE)
  panel_dir <- file.path(output_root, "panels")
  dir.create(panel_dir, showWarnings = FALSE)
  for (name in ls(globalenv())) {
    obj <- get(name, envir = globalenv())
    if (inherits(obj, "ggplot") || inherits(obj, "patchwork")) {
      tryCatch(ggplot2::ggsave(file.path(panel_dir, paste0(name, ".png")), obj,
                               width = 7.2, height = 5, units = "in", dpi = 300, bg = "white"),
               error = function(e) message(sprintf("[panel] %s not saved: %s", name, conditionMessage(e))))
    }
  }
}
message(sprintf("done: %d of %d steps skipped", nrow(log), length(exprs)))
