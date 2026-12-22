.wb_external_pending <- new.env(parent = emptyenv())

.wb_external_validate <- function(op) {
  count <- sum(vapply(op$inputs, function(x) x$kind == "external_state_candidate", logical(1)))
  declarations <- op$supported_external_state_adoptions
  .wb_assert(count == length(declarations), "Candidate and adoption must be declared together.")
  for (a in declarations) {
    models <- Filter(function(x) x$kind == "model_ref", op$outputs)
    policy <- models[[1L]]$contained_model_sibling_closure_policy
    .wb_assert(length(models) == 1L && length(op$inputs) == 2L &&
      any(vapply(op$inputs, function(x) x$kind == "space" && x$participation == "selected", logical(1))) &&
      identical(names(op$params_schema$properties), "dims") &&
      identical(policy$dimensions_parameter, "dims") &&
      length(a$required_closure_outputs) == length(op$outputs) - 1L &&
      a$maximum_file_count <= policy$maximum_file_count &&
      a$maximum_total_bytes <= policy$maximum_total_bytes,
      "Adoption requires one source space, dims and complete model closure.")
  }
}

.wb_external_callback <- function(package, a, field) {
  f <- get(a[[field]], envir = asNamespace(package), inherits = FALSE)
  expected <- if (field == "planner") c("view", "spaces") else c("object", "target")
  .wb_assert(is.function(f) && identical(names(formals(f)), expected), "Invalid adoption callback.")
  f
}

#' @export
wb_external_adapters <- function(packages) {
  result <- list()
  for (pack in .wb_operation_pack_registry$packs) {
    id <- pack$identity
    if (!id$package$name %in% packages) next
    for (op in pack$manifest$operations) for (a in op$supported_external_state_adoptions) {
      name <- op$qualified_name
      result[[name]] <- list(op = name, package = id$package$name, pack = id$pack_sha256,
        definition = id$operation_definition_sha256[[name]], declaration = a)
    }
  }
  result
}

.wb_external_hash <- function(x) digest::digest(serialize(x, NULL, version = 3L),
  algo = "sha256", serialize = FALSE)

.wb_external_capture <- function(x, expected = NULL) {
  .wb_assert(!is.null(x), "Capture unavailable.")
  if (is.character(x) && length(x) == 1L) {
    path <- normalizePath(x, mustWork = TRUE)
    tmp <- tempfile()
    on.exit(unlink(tmp))
    .wb_assert(file.copy(path, tmp), "Capture unavailable.")
    sha <- wb_source_sha256(tmp)
    scope <- "external_file"
    codec <- "rds"
  } else {
    bytes <- serialize(x, NULL, version = 3L)
    sha <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
    path <- NULL
    scope <- "in_memory"
    codec <- "r_xdr_v3"
  }
  if (!is.null(expected)) .wb_assert(identical(sha, expected$sha256) &&
    identical(scope, expected$scope) && identical(codec, expected$format), "Capture mismatch.")
  list(path = path, sha256 = sha, scope = scope, format = codec,
    view = if (is.null(path)) unserialize(bytes) else readRDS(tmp))
}

.wb_external_object <- function(view, path) {
  .wb_assert(is.character(path) && length(path) && !anyNA(path) && all(nzchar(path)),
    "Invalid component path.")
  for (key in path) {
    if (isS4(view) && key %in% methods::slotNames(view)) view <- methods::slot(view, key)
    else {
      .wb_assert(typeof(view) == "list" && sum(attr(view, "names") == key) == 1L,
        "Missing or ambiguous source component.")
      view <- .subset2(view, key, exact = TRUE)
    }
  }
  view
}

.wb_external_space <- function(x) {
  m <- .wb_space_payload_normalize(x)
  list(cell_id = rownames(m), values = matrix(as.numeric(m), nrow(m), dimnames = dimnames(m)))
}

.wb_external_spaces <- function(bundle, ref) {
  spaces <- lapply(names(ref$spaces), function(id) {
    # wb_space presents two dimensions as x/y for plotting. Preserve
    # fitted dimension labels from the dense-space getter here.
    target <- .wb_external_space(.wb_space_payload_read(bundle, id))
    .wb_assert(identical(.wb_external_hash(target), ref$spaces[[id]]), "Target space mismatch.")
    target
  })
  stats::setNames(spaces, names(ref$spaces))
}

.wb_external_plan <- function(view, spaces, adapters, type, id) {
  result <- list()
  for (d in adapters) {
    a <- d$declaration
    if (!identical(type, a$source_type)) next
    plans <- tryCatch({
      .wb_assert(identical(d, wb_external_adapters(d$package)[[d$op]]), "Stale adapter.")
      readers <- lapply(spaces, function(x) {
        force(x)
        function() {
          .wb_assert(length(x$cell_id) <= a$maximum_cell_count, "Target exceeds cell limit.")
          x
        }
      })
      records <- .wb_external_callback(d$package, a, "planner")(
        unserialize(serialize(view, NULL)), readers)
      lapply(records, function(p) {
        if (length(p$unmet)) return(list(op = d$op, status = "incompatible",
          message = paste(p$unmet, collapse = ", ")))
        .wb_assert(is.character(p$space) && length(p$space) == 1L && p$space %in% names(spaces),
          "Unresolved target.")
        target <- readers[[p$space]]()
        dims <- p$dims
        .wb_assert(is.numeric(dims) && length(dims) && !anyDuplicated(dims) &&
          all(dims %in% seq_len(ncol(target$values))), "Invalid dimensions.")
        object <- .wb_external_object(view, p$path)
        selection <- list(source_id = id, op = d$op, pack = d$pack, definition = d$definition,
          path = as.list(unname(p$path)), object_sha256 = .wb_external_hash(object),
          space = p$space, dims = as.list(as.integer(dims)), target_sha256 = .wb_external_hash(target))
        list(op = d$op, status = "compatible", selection = selection, message = "")
      })
    }, error = function(e) list(list(op = d$op, status = "failed", message = conditionMessage(e))))
    result <- c(result, plans)
  }
  result
}

.wb_external_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
.wb_external_decode <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)

.wb_external_record_capture <- function(bundle, identity) {
  id <- identity$external_capture_id
  if (is.null(id) || !is.character(id) || length(id) != 1L || !nzchar(id)) return()
  ref <- .wb_external_pending[[id]]
  if (is.null(ref)) return()
  rows <- wb_prov_source_inputs(bundle)
  row <- rows[rows$source_id == id, ]
  .wb_assert(nrow(row) == 1L, "Expected one registered capture.")
  ref$run_id <- row$run_id
  ref$snapshot_id <- row$snapshot_id
  DBI::dbExecute(bundle$con, "CREATE TABLE IF NOT EXISTS prov_external_captures
    (source_id TEXT PRIMARY KEY, ref_json TEXT NOT NULL)")
  DBI::dbExecute(bundle$con, "INSERT INTO prov_external_captures VALUES (?,?)",
    params = list(id, .wb_external_json(ref)))
}

.wb_external_ref <- function(bundle, id) {
  .wb_assert(.wb_table_exists(bundle$con, "prov_external_captures"), "Unknown capture.")
  row <- DBI::dbGetQuery(bundle$con, "SELECT ref_json FROM prov_external_captures WHERE source_id=?",
    params = list(id))
  .wb_assert(nrow(row) == 1L, "Unknown capture.")
  .wb_external_decode(row$ref_json)
}

.wb_external_resolve <- function(bundle, ref, capture) {
  .wb_assert(identical(ref, .wb_external_ref(bundle, ref$source_id)) &&
    identical(ref$bundle_id, bundle$manifest$bundle_id), "Source binding mismatch.")
  rows <- wb_prov_source_inputs(bundle, ref$run_id)
  row <- rows[rows$source_id == ref$source_id, ]
  .wb_assert(nrow(row) == 1L && identical(row$snapshot_id, ref$snapshot_id) &&
    identical(row$scope, ref$scope) && identical(row$format, ref$format) &&
    identical(row$checksum_algorithm, "sha256") &&
    identical(row$checksum_value, ref$sha256) && identical(row$role, ref$source_type),
    "Source registration mismatch.")
  if (is.null(capture) && ref$scope == "external_file") capture <- row$path
  if (ref$scope == "external_file")
    .wb_assert(is.character(capture) && length(capture) == 1L && file.exists(capture),
      "Capture unavailable.")
  cap <- .wb_external_capture(capture, ref)
  cap$source_id <- row$source_id
  cap
}

#' @export
wb_external_plan <- function(bundle, source_ref, capture = NULL, adapters = list()) {
  cap <- .wb_external_resolve(bundle, source_ref, capture)
  .wb_external_plan(cap$view, .wb_external_spaces(bundle, source_ref), adapters, source_ref$source_type, source_ref$source_id)
}

#' @export
wb_external_import <- function(bundle, capture, source_type, base, adapters = list(), auto = TRUE) {
  .wb_assert(is.character(source_type) && length(source_type) == 1L &&
    grepl("^[A-Za-z][A-Za-z0-9_.-]*$", source_type), "Invalid capture source type.")
  cap <- .wb_external_capture(capture)
  args <- base(unserialize(serialize(cap$view, NULL)))
  .wb_assert(!any(names(args) %in% c("bundle", "source_identity", "apply_mode", "validate_only")),
    "Base callback cannot override ingestion authority.")
  spaces <- lapply(args$spaces, .wb_external_space)
  id <- .wb_allocate_identifier("capture_", 24L, purpose = "external capture")
  plans <- .wb_external_plan(cap$view, spaces, adapters, source_type, id)
  input <- wb_source_input(path = cap$path, source_id = id, accession = id, role = source_type,
    format = cap$format, scope = cap$scope, sha256 = cap$sha256)
  .wb_external_pending[[id]] <- list(source_id = id, source_type = source_type,
    bundle_id = bundle$manifest$bundle_id, scope = cap$scope, format = cap$format,
    sha256 = cap$sha256, spaces = lapply(spaces, .wb_external_hash))
  on.exit(.wb_external_pending[[id]] <- NULL)
  identity <- list(source_type = source_type, external_capture_id = id, inputs = list(input))
  committed <- do.call(wb_ingest_apply, c(list(bundle = bundle, source_identity = identity), args))
  ref <- .wb_external_ref(bundle, id)
  result <- NULL
  for (i in seq_along(plans)) if (plans[[i]]$status == "compatible") {
    if (length(plans) > 1L) plans[[i]]$status <- "ambiguous"
    else if (!isTRUE(auto)) plans[[i]]$status <- "skipped"
    else {
      result <- tryCatch(wb_external_adopt(bundle, ref, plans[[i]]$selection, capture, adapters),
        error = function(e) list(status = "failed", message = conditionMessage(e)))
      plans[[i]]$status <- result$status
      plans[[i]]$message <- result$message %||% ""
    }
  }
  list(base = committed, source_ref = ref, candidates = plans, adopted = result$adopted %||% 0L,
    result = result)
}

.wb_external_bind <- function(request, operation, inputs, session_id) {
  binding <- .wb_external_pending[[session_id]]
  .wb_external_pending[[session_id]] <- NULL
  .wb_assert(!is.null(binding) && identical(operation$qualified_name, binding$selection$op) &&
    identical(binding$source_id, binding$selection$source_id) &&
    is.character(binding$source_sha256) && length(binding$source_sha256) == 1L &&
    grepl("^[0-9a-f]{64}$", binding$source_sha256) &&
    identical(inputs[[1L]]$space_id, binding$selection$space) &&
    identical(as.integer(request$params$dims), unlist(binding$selection$dims)),
    "Private external capture binding required.")
  a <- operation$supported_external_state_adoptions[[1L]]
  active <- TRUE
  read <- function(path) {
    .wb_assert(active && is.character(path) && length(path) == 1L &&
      path %in% names(binding$entries), "Invalid or expired external entry.")
    binding$entries[[path]]
  }
  grant <- list(name = a$state_input,
    model_source_ref = list(sha256 = binding$source_sha256, source_id = binding$source_id),
    candidate_snapshot = list(tree_manifest = binding$manifest),
    adopted_closure = list(outputs = list(list(name = a$model_output))),
    close = function() active <<- FALSE,
    reader = function() {
      .wb_assert(active, "Expired external reader.")
      list(primary_path = a$primary_path, read_entry = read,
        source_id = binding$source_id, source_sha256 = binding$source_sha256)
    })
  request$supported_external_state_adoption_grants <- list(grant)
  request
}

#' @export
wb_external_receipts <- function(bundle) {
  if (!.wb_table_exists(bundle$con, "prov_external_adoptions")) return(list())
  lapply(DBI::dbGetQuery(bundle$con, "SELECT receipt FROM prov_external_adoptions ORDER BY rowid")$receipt,
    .wb_external_decode)
}

.wb_external_commit <- function(bundle, snapshot_id, topo) {
  for (id in topo) {
    record <- .wb_external_pending[[id]]
    if (is.null(record)) next
    .wb_external_spaces(bundle, record$source_ref)
    record$snapshot_id <- snapshot_id
    record$run_id <- id
    rows <- DBI::dbGetQuery(bundle$con, "SELECT output_name,artifact_id,content_sha256,output_hash
      FROM prov_run_outputs WHERE snapshot_id=? AND run_id=?", params = list(snapshot_id, id))
    .wb_assert(setequal(rows$output_name, names(record$content)), "Incomplete adoption closure.")
    record$outputs <- stats::setNames(lapply(seq_len(nrow(rows)), function(i)
      as.list(rows[i, ])), rows$output_name)
    .wb_operation_pack_v2_fault("external_before_receipt")
    DBI::dbExecute(bundle$con, "CREATE TABLE IF NOT EXISTS prov_external_adoptions
      (adoption_key TEXT PRIMARY KEY, receipt TEXT NOT NULL)")
    DBI::dbExecute(bundle$con, "INSERT INTO prov_external_adoptions VALUES (?,?)",
      params = list(record$key, .wb_external_json(record)))
  }
}

# The candidate hash covers imported bytes only. Retain the previous receipt
# format for models without descriptors, including historical adoptions.
.wb_external_output_content <- function(x, payload) {
  if (x$kind != "model_ref") return(.wb_external_hash(x))
  if (!length(x[["meta"]])) return(payload)
  bytes <- .wb_model_meta_bytes(x[["meta"]], x$model_source_ref)
  digest::digest(c(charToRaw(payload), bytes), algo = "sha256", serialize = FALSE)
}

.wb_external_run <- function(bundle, ref, selection, capture, adapters, replay = NULL) {
  cap <- .wb_external_resolve(bundle, ref, capture)
  spaces <- .wb_external_spaces(bundle, ref)
  plans <- .wb_external_plan(cap$view, spaces, adapters, ref$source_type, ref$source_id)
  .wb_assert(!is.null(selection) && sum(vapply(plans, function(p)
    identical(p$selection, selection), logical(1))) == 1L, "Stale or ambiguous selection.")
  op <- selection$op
  d <- adapters[[op]]
  .wb_assert(identical(d, wb_external_adapters(d$package)[[op]]) && identical(d$op, op),
    "Inactive adapter.")
  a <- d$declaration
  target <- spaces[[selection$space]]
  target$space <- selection$space
  target$dims <- unlist(selection$dims)
  object <- .wb_external_object(cap$view, unlist(selection$path))
  prepared <- .wb_external_callback(d$package, a, "prepare")(object, target)
  entries <- prepared$entries
  .wb_assert(identical(prepared$cells, target$cell_id) && length(entries) <= a$maximum_file_count &&
    sum(as.numeric(lengths(entries))) <= a$maximum_total_bytes, "External axes or limits mismatch.")
  type <- a$allowed_state_types[[1L]]
  token <- wb_supported_external_state_candidate(type$engine, type$model_type,
    target$cell_id, entries, a$primary_path)$candidate_token
  candidate <- .wb_operation_pack_v3_external_candidates[[token]]
  .wb_operation_pack_v3_external_candidates[[token]] <- NULL
  on.exit(unlink(candidate$root, recursive = TRUE))
  key <- .wb_external_hash(list(ref, selection))
  prior <- function() Filter(function(x) identical(x$key, key), wb_external_receipts(bundle))
  existing <- prior()
  payload <- candidate$payload_manifest_identity$sha256
  if (length(existing)) {
    .wb_assert(identical(existing[[1L]]$payload, payload), "Conflicting candidate payload.")
    if (is.null(replay)) return(list(status = "existing", adopted = 0L, receipt = existing[[1L]]))
  }
  if (!is.null(replay)) .wb_assert(identical(existing, list(replay)), "Receipt mismatch.")
  session <- wb_session_new()
  sid <- session$session_id
  .wb_external_pending[[sid]] <- list(selection = selection, entries = entries,
    manifest = candidate$tree_manifest, source_id = cap$source_id, source_sha256 = cap$sha256)
  on.exit({
    .wb_external_pending[[sid]] <- NULL
    wb_session_discard(session)
  }, add = TRUE)
  policy <- .wb_operation_pack_registry$operations[[op]]$definition$current_definition
  inputs <- list(wb_prim_space(target$space), target$dims, target$cell_id, 1L)
  names(inputs) <- c(policy$inputs[[1L]]$name, "dims", "cell_ids", "min_cells")
  r <- wb_session_run_op(session, bundle, op, inputs = inputs)
  session <- r$session
  content <- lapply(r$run$outputs, .wb_external_output_content, payload = payload)
  if (!is.null(replay)) {
    .wb_assert(identical(content, replay$content), "Replay output mismatch.")
    return(list(status = "verified", message = ""))
  }
  id <- r$run$run_id
  .wb_external_pending[[id]] <- list(key = key, op = op, source_ref = ref, selection = selection,
    type = type, payload = payload, content = content, upstream_execution = "external",
    refit_performed = FALSE, verification = "bytes_verified")
  on.exit(.wb_external_pending[[id]] <- NULL, add = TRUE)
  wb_session_promote_current(bundle, session, outputs = a$model_output)
  .wb_operation_pack_v2_fault("external_after_commit")
  list(status = "adopted", adopted = 1L, receipt = prior()[[1L]])
}

#' @export
wb_external_adopt <- function(bundle, source_ref, selection, capture = NULL, adapters = list()) {
  .wb_external_run(bundle, source_ref, selection, capture, adapters)
}

#' @export
wb_external_replay <- function(bundle, receipt, capture = NULL, adapters = list()) {
  if (is.null(adapters[[receipt$op]])) return(list(status = "unavailable", message = "Adapter unavailable."))
  tryCatch(.wb_external_run(bundle, receipt$source_ref, receipt$selection, capture, adapters, receipt),
    error = function(e) list(status = if (grepl("unavailable|No such file|does not exist",
      conditionMessage(e))) "unavailable" else "mismatch", message = conditionMessage(e)))
}
