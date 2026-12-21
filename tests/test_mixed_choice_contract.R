test_mixed_choice_contract <- function() {
  catalog <- getFromNamespace(".wb_operation_pack_v2_params_to_catalog", "scworkbench")
  validate <- getFromNamespace(".wb_validate_param_value", "scworkbench")
  spec <- list(type = list("boolean", "string"), enum = list("auto", TRUE, FALSE), default = "auto")
  p <- catalog(list(properties = list(device = spec)), list(list(name = "device", type = "choice")))[[1L]]
  for (value in spec$enum) stopifnot(identical(validate(value, p, "test"), value))
  for (value in list(0, 1, NA, NULL, "TRUE", "false", "gpu", c(TRUE,FALSE))) {
    stopifnot(inherits(try(validate(value, p, "test"), silent = TRUE), "try-error"))
  }
  ordinary <- catalog(list(properties = list(label = list(type = "string", enum = list("TRUE", "FALSE")))))[[1L]]
  stopifnot(identical(validate("TRUE", ordinary, "test"), "TRUE"),
    inherits(try(validate(TRUE, ordinary, "test"), silent = TRUE), "try-error"))
  TRUE
}
