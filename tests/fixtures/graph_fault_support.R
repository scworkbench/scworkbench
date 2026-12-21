# An earlier, unrelated failure must never satisfy a rollback probe. Include
# the expected sentinel and the actual error in the qualification log.
graph_expect_fault <- function(result, sentinel) {
  if (!inherits(result, "error"))
    stop("Missing injected graph failure ", sentinel, ": operation succeeded", call. = FALSE)
  actual <- conditionMessage(result)
  if (!isTRUE(grepl(sentinel, actual, fixed = TRUE)))
    stop("Expected injected graph failure ", sentinel, ", caught ",
      class(result)[[1L]], ": ", actual, call. = FALSE)
  invisible(TRUE)
}
