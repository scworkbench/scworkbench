# A synchronous observation, never part of a result, checkpoint or receipt.
# Use character counters so 64-bit graph ordinals stay exact.
.wb_progress_units <- function(phase, completed, total = NULL, unit = "rows", source = NULL) {
  signalCondition(structure(list(message = phase, call = NULL, phase = phase,
    completed = as.character(completed), total = as.character(total), unit = unit, source = source),
    class = c("scwb_progress_units", "condition")))
  invisible(NULL)
}

.wb_matrix_progress_clear <- function(state) {
  if (isTRUE(state$matrix_progress)) {
    state$matrix_progress <- FALSE
    signalCondition(structure(list(message = "matrix reader inactive", call = NULL),
                              class = c("scwb_matrix_progress_clear", "condition")))
  }
  invisible(NULL)
}
