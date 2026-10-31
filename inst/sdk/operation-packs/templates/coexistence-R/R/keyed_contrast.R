.keyed_contrast <- function(readers, writers, params, context) {
  left <- readers$left()$table
  right <- readers$right()$table
  keys <- as.character(unlist(params$keys, use.names = FALSE))
  value <- params$value
  stopifnot(all(c(keys, value) %in% names(left)),
    all(c(keys, value) %in% names(right)), nrow(left) == nrow(right),
    all(vapply(left[keys], is.character, logical(1))),
    all(vapply(right[keys], is.character, logical(1))),
    !anyNA(left[keys]), !anyNA(right[keys]),
    !anyDuplicated(left[keys]), !anyDuplicated(right[keys]),
    is.numeric(left[[value]]), is.numeric(right[[value]]),
    all(is.finite(left[[value]])), all(is.finite(right[[value]])))
  # Compare tuples directly: concatenated delimiters can collide with key text.
  index <- vapply(seq_len(nrow(left)), function(i) {
    hits <- which(Reduce(`&`, lapply(keys, function(key)
      right[[key]] == left[[key]][[i]])))
    stopifnot(length(hits) == 1L)
    hits[[1L]]
  }, integer(1))
  left[[value]] <- left[[value]] - right[[value]][index]
  writers$write_terminal_primitive("contrast", scworkbench::wb_prim_obs_table(left,
    table_type = "keyed_contrast", entity_kind = "comparison"))
  invisible(NULL)
}
