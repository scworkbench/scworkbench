test_string_axis_validation_contract <- function() {
  check <- scworkbench:::.wb_json_schema_validate_2020
  schema <- list(type = "array", uniqueItems = TRUE,
    items = list(type = "string", minLength = 1L, maxLength = 4L))
  x <- as.list(sprintf("c%02d", 1:32))
  compare <- function(values, rule = schema) {
    # A true prefix rule for the first valid cell forces the generic path.
    generic <- rule
    generic$prefixItems <- list(rule$items)
    stopifnot(identical(check(values, rule), check(values, generic)))
  }
  compare(x)
  for (value in list("c01", "", "abcde", "é", "a\nb", 3L, list("x"),
                     structure("c05", names = "name"), "a\"b")) {
    y <- x
    y[[23]] <- value
    compare(y)
  }
  y <- x
  y[[20]] <- ""
  y[[25]] <- "abcde"
  stopifnot(identical(check(y, schema)$path, "$/19"))
  y[[26]] <- "c01"
  stopifnot(identical(check(y, schema)$message, "uniqueItems"))
  schema$uniqueItems <- FALSE
  compare(y)
  schema$items$pattern <- "^c0"
  compare(x)
  TRUE
}
