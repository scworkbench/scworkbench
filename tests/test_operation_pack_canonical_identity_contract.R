test_operation_pack_canonical_json_v1_contract <- function() {
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  fixture_path <- file.path(root, "inst", "protocol", "fixtures",
    "operation-pack-canonical-json-v1", "cases.json")
  fixture <- jsonlite::read_json(fixture_path, simplifyVector = FALSE)
  parse <- getFromNamespace(".wb_operation_pack_parse_canonical_json", "scworkbench")
  canonical <- getFromNamespace(".wb_operation_pack_canonical_json", "scworkbench")
  scheme <- getFromNamespace(".wb_operation_pack_identity_scheme", "scworkbench")()
  stopifnot(identical(fixture$identity_scheme, scheme))

  for (case in fixture$valid) {
    observed <- canonical(parse(case$input_json))
    if (!identical(observed, case$canonical_json)) {
      stop(case$name, ": expected ", case$canonical_json, "; observed ", observed,
        call. = FALSE)
    }
  }
  stopifnot(identical(
    canonical(parse(fixture$valid[[1]]$input_json)),
    "{\"a\":1e0,\"b\":1e0,\"c\":1e0,\"z\":1e0}"
  ))
  for (case in fixture$invalid) {
    error <- tryCatch({ canonical(parse(case$input_json)); NULL }, error = identity)
    stopifnot(inherits(error, "wb_operation_pack_error"),
      identical(as.character(error$code), case$code))
  }

  TRUE
}
