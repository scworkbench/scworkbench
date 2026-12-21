# A synchronous observation, never part of a result, checkpoint or receipt.
# Use character counters so 64-bit graph ordinals stay exact.
.wb_progress_units <- function(phase, completed, total = NULL, unit = "rows") {
  signalCondition(structure(list(message = phase, call = NULL, phase = phase,
    completed = as.character(completed), total = as.character(total), unit = unit),
    class = c("scwb_progress_units", "condition")))
  invisible(NULL)
}
