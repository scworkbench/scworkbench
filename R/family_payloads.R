# Core-owned rectangular storage for the existing cell_vector_family kind.
# The scientific identity is the existing long-family R.serializeJSON preimage;
# neither the file format nor its paths enter that preimage.
.wb_family_rectangular <- function(x) .wb_is_primitive(x) &&
  identical(x$kind, "cell_vector_family") && is.list(x$rectangular) &&
  identical(x$rectangular$schema, "scworkbench.family.rectangular.v1")

.wb_family_owned <- function(x) .wb_family_rectangular(x) && is.matrix(x$value)

.wb_family_validate_axes <- function(keys, cells) {
  valid <- function(x) is.character(x) && length(x) > 0L && !anyNA(x) &&
    all(nzchar(x)) && !anyDuplicated(x)
  .wb_assert(valid(keys) && valid(cells),
    "Rectangular family axes must be nonempty unique ordered identifiers.")
  invisible(TRUE)
}

.wb_family_validate <- function(x, scan = FALSE) {
  .wb_assert(.wb_family_rectangular(x), "Expected a rectangular cell_vector_family.")
  .wb_assert(identical(names(x), c("kind", "key", "cell_id", "value", "value_type", "meta", "rectangular")),
    "Rectangular family contract fields are fixed; identity-bearing extensions belong in meta.")
  .wb_family_validate_axes(x$key, x$cell_id)
  .wb_assert(identical(x$value_type, "continuous") &&
    is.character(x$rectangular$row_order) && length(x$rectangular$row_order) == 1L &&
    !is.na(x$rectangular$row_order) &&
    x$rectangular$row_order %in% c("cell_major", "key_major"),
    "Rectangular families require continuous doubles and an explicit row order.")
  if (.wb_family_owned(x)) {
    .wb_assert(is.double(x$value) && identical(dim(x$value),
      as.integer(c(length(x$key), length(x$cell_id)))),
      "Rectangular family values must be a double key-by-cell matrix.")
    if (scan) for (cols in wb_partition_axis(x$cell_id, 128L)) {
      v <- x$value[, match(cols, x$cell_id), drop = FALSE]
      .wb_assert(!any(is.nan(v) | is.infinite(v)),
        "Family values admit finite doubles and NA_real_, not NaN or infinity.")
    }
  } else {
    payload <- x$rectangular$payload
    axes <- .wb_family_source_axes(x)
    .wb_assert(is.null(x$value) && is.list(payload) &&
      identical(payload$dimensions, as.integer(c(length(axes$keys), length(axes$cells)))) &&
      is.character(payload$sha256) && length(payload$sha256) == 1L &&
      !is.na(payload$sha256) && grepl("^[0-9a-f]{64}$", payload$sha256),
      "Backed family requires its core-owned payload descriptor and exact dimensions.")
  }
  invisible(TRUE)
}

.wb_family_payload_file <- function(bundle, x, verify = FALSE, workspace = NULL, staging_bundle = NULL) {
  workspace <- workspace %||% .wb_family_workspace(bundle)
  descriptor <- x$rectangular$payload
  .wb_assert(is.list(descriptor) && identical(descriptor$file, "values.h5") &&
    is.character(descriptor$path) && length(descriptor$path) == 1L &&
    !.wb_path_is_absolute(descriptor$path), "Invalid rectangular family payload reference.")
  temporary <- attr(x, "family_payload_file", exact = TRUE)
  path <- if (is.character(temporary) && length(temporary) == 1L && file.exists(temporary)) temporary else
    .wb_prov_resolve_payload_location(bundle, descriptor$path,
      workspace = workspace, staging_bundle = staging_bundle,
      kind = "rectangular family", id = "values")
  if (verify) {
    .wb_assert(identical(.wb_prov_sha256_file(path), descriptor$sha256),
      "Rectangular family payload bytes differ from their retained integrity identity.")
    .wb_family_payload_header(path, descriptor$dimensions)
  }
  path
}

.wb_family_payload_header <- function(path, dimensions) {
  header <- rhdf5::h5ls(path, all = TRUE, recursive = FALSE)
  .wb_assert(nrow(header) == 1L && identical(header$name, "values") &&
    identical(header$otype, "H5I_DATASET") && identical(header$dclass, "FLOAT") &&
    header$dtype %in% c("H5T_IEEE_F64LE", "H5T_IEEE_F64BE") &&
    identical(as.integer(header$rank), 2L) &&
    identical(as.integer(strsplit(header$dim, " x ", fixed = TRUE)[[1L]]), dimensions),
    "Rectangular family payload must retain its exact float64 dataset dimensions.")
  invisible(TRUE)
}

.wb_family_source_axes <- function(x) attr(x, "family_source_axes", exact = TRUE) %||%
  list(keys = x$key, cells = x$cell_id)

.wb_family_read_block <- function(bundle, x, keys, cells, verify = FALSE) {
  .wb_family_validate(x)
  .wb_assert(is.character(keys) && is.character(cells) && !anyNA(keys),
    "Family selections require character key/cell identifiers.")
  .wb_matrix_read_dense_guard(length(keys), length(cells), "rectangular family slice")
  out <- matrix(NA_real_, length(keys), length(cells), dimnames = list(keys, cells))
  if (!length(keys) || !length(cells)) return(out)
  admitted_keys <- intersect(keys, x$key); admitted_cells <- intersect(cells, x$cell_id)
  if (!length(admitted_keys) || !length(admitted_cells)) return(out)
  if (.wb_family_owned(x)) {
    block <- x$value[match(admitted_keys, x$key), match(admitted_cells, x$cell_id), drop = FALSE]
  } else {
    .wb_require_pkg("rhdf5", "rectangular family slicing")
    axes <- .wb_family_source_axes(x)
    ki <- match(admitted_keys, axes$keys); ci <- match(admitted_cells, axes$cells)
    .wb_assert(!anyNA(ki) && !anyNA(ci), "Selected family axes exceed their payload.")
    path <- .wb_family_payload_file(bundle, x, verify)
    .wb_family_payload_header(path, x$rectangular$payload$dimensions)
    # rhdf5 expects sorted unique physical indices. Restore requested order only
    # after the bounded hyperslab has been read.
    ks <- sort(ki); cs <- sort(ci)
    block <- matrix(rhdf5::h5read(path, "values", index = list(ks, cs)), length(ks), length(cs))
    block <- block[match(ki, ks), match(ci, cs), drop = FALSE]
  }
  .wb_assert(is.double(block) && !any(is.nan(block) | is.infinite(block)),
    "Selected family values must be finite doubles or NA_real_.")
  rr <- which(keys %in% admitted_keys); cc <- which(cells %in% admitted_cells)
  out[rr, cc] <- block[match(keys[rr], admitted_keys), match(cells[cc], admitted_cells), drop = FALSE]
  out
}

.wb_family_hash <- function(bundle, x, verify = FALSE) {
  .wb_family_validate(x)
  if (!.wb_family_owned(x) && verify) .wb_family_payload_file(bundle, x, TRUE)
  keys <- x$key; cells <- x$cell_id; nk <- length(keys); nc <- length(cells)
  count <- as.double(nk) * nc; order <- x$rectangular$row_order
  .wb_assert(is.finite(count) && count <= .Machine$integer.max,
    "Rectangular family exceeds the supported exact row-count representation.")
  budgets <- .wb_graph_budgets()
  # Only bounded vectors enter serializeJSON. The existing hash owner accounts
  # actual token/spill bytes and preserves the current scientific preimage.
  width <- max(1L, min(2048L, floor(budgets$partition_bytes /
    (6 * max(nchar(c(keys, cells), type = "bytes")) + 256))))
  .wb_graph_token_hash(function(emit) {
    fields <- c("kind", "key", "cell_id", "value", "value_type", "meta")
    .wb_graph_native_list_start(emit, fields)
    .wb_graph_native_scalar(emit, "cell_vector_family"); emit(",")
    vector <- function(field, chunks) {
      prefix <- paste0('{"type":"', if (field == "value") "double" else "character",
        '","attributes":{},"value":[')
      emit(prefix); first <- TRUE
      chunks(function(v) {
        encoded <- enc2utf8(jsonlite::serializeJSON(v, digits = NA))
        .wb_assert(startsWith(encoded, prefix) && endsWith(encoded, "]}"),
          "Unsupported family canonical vector encoding.")
        if (!first) emit(",")
        emit(substr(encoded, nchar(prefix) + 1L, nchar(encoded) - 2L)); first <<- FALSE
      })
      emit("]}")
    }
    for (field in c("key", "cell_id")) {
      vector(field, function(push) {
        for (start in seq.int(1, count, by = width)) {
          ord <- seq.int(start, min(count, start + width - 1)) - 1
          k <- if (order == "cell_major") ord %% nk + 1 else ord %/% nc + 1
          c <- if (order == "cell_major") ord %/% nk + 1 else ord %% nc + 1
          push(if (field == "key") keys[k] else cells[c])
        }
      }); emit(",")
    }
    vector("value", function(push) {
      # One bounded numerical block is retained during token emission; no full
      # long value/key/cell arrays are constructed.
      if (order == "cell_major") {
        cols <- max(1L, min(128L, floor(budgets$partition_bytes / (32 * nk))))
        for (part in wb_partition_axis(cells, cols)) {
          block <- .wb_family_read_block(bundle, x, keys, part)
          for (start in seq.int(1L, length(block), by = width))
            push(as.double(block[seq.int(start, min(length(block), start + width - 1L))]))
        }
      } else for (key in keys) for (part in wb_partition_axis(cells, min(512L, width)))
        push(as.double(.wb_family_read_block(bundle, x, key, part)))
    }); emit(",")
    .wb_graph_native_scalar(emit, x$value_type); emit(",")
    .wb_graph_native_scalar(emit, .wb_object_meta_wire(x$meta)); emit("]}")
  }, budgets)
}

.wb_family_materialize <- function(bundle, x) {
  .wb_family_validate(x)
  n <- as.double(length(x$key)) * length(x$cell_id)
  # Three full vectors are the lower bound, before strings and metadata.
  .wb_matrix_read_dense_guard(n, 3L, "explicit full cell_vector_family load")
  if (!.wb_family_owned(x)) .wb_family_payload_file(bundle, x, TRUE)
  keys <- x$key; cells <- x$cell_id
  values <- numeric(n); cursor <- 1L
  if (x$rectangular$row_order == "cell_major") {
    for (part in wb_partition_axis(cells, 128L)) {
      v <- as.double(.wb_family_read_block(bundle, x, keys, part))
      values[seq.int(cursor, length.out = length(v))] <- v; cursor <- cursor + length(v)
    }
    k <- rep(keys, times = length(cells)); c <- rep(cells, each = length(keys))
  } else {
    for (key in keys) for (part in wb_partition_axis(cells, 512L)) {
      v <- as.double(.wb_family_read_block(bundle, x, key, part))
      values[seq.int(cursor, length.out = length(v))] <- v; cursor <- cursor + length(v)
    }
    k <- rep(keys, each = length(cells)); c <- rep(cells, times = length(keys))
  }
  wb_prim_cell_vector_family(k, c, values, x$value_type, x$meta)
}

.wb_family_write_values <- function(x, path) {
  .wb_family_validate(x, scan = TRUE)
  .wb_assert(.wb_family_owned(x), "Family writers accept owned values, not pack-supplied payload paths.")
  .wb_require_pkg("rhdf5", "rectangular family publication")
  .wb_assert(!file.exists(path), "Rectangular family payload already exists.")
  .wb_assert(isTRUE(rhdf5::h5createFile(path)), "Could not create rectangular family payload.")
  nk <- length(x$key); nc <- length(x$cell_id)
  rhdf5::h5createDataset(path, "values", dims = c(nk, nc),
    chunk = c(1L, min(512L, nc)), storage.mode = "double", level = 0L)
  for (part in wb_partition_axis(x$cell_id, 128L)) {
    columns <- match(part, x$cell_id)
    rhdf5::h5write(x$value[, columns, drop = FALSE], path, "values",
      index = list(seq_len(nk), columns))
  }
  invisible(path)
}

.wb_family_write <- function(bundle, x, stage_root, output) {
  dir <- file.path(stage_root, "outputs", output)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, "values.h5")
  .wb_family_write_values(x, path)
  nk <- length(x$key); nc <- length(x$cell_id)
  final_root <- file.path(substring(.wb_operation_pack_v2_store(bundle),
    nchar(bundle$dir) + 2L), basename(stage_root))
  x["value"] <- list(NULL)
  x$rectangular$payload <- list(file = "values.h5",
    path = file.path(final_root, "outputs", output, "values.h5"),
    manifest_path = file.path(final_root, "outputs", output, "payload.rds"),
    dimensions = as.integer(c(nk, nc)), sha256 = .wb_prov_sha256_file(path))
  attr(x, "family_payload_file") <- path
  x$rectangular$content_sha256 <- .wb_family_hash(bundle, x, verify = TRUE)
  x
}

.wb_family_bind_file <- function(x, path) {
  if (.wb_family_rectangular(x) && !.wb_family_owned(x)) {
    .wb_assert(identical(basename(path), "values.h5"), "Invalid family file binding.")
    attr(x, "family_payload_file") <- path
  }
  x
}

.wb_family_stored_value <- function(x) {
  attr(x, "family_payload_file") <- NULL
  attr(x, "family_source_axes") <- NULL
  x
}

.wb_family_descriptor <- function(bundle, x, workspace = NULL) {
  .wb_assert(.wb_family_rectangular(x) && !.wb_family_owned(x),
    "Only a core-persisted family has a durable descriptor.")
  path <- file.path(dirname(.wb_family_payload_file(bundle, x, TRUE)), "payload.rds")
  .wb_assert(file.exists(path), "Rectangular family metadata is missing.")
  list(schema = "scworkbench.artifact.rectangular-family.v1", kind = "cell_vector_family",
    manifest_path = x$rectangular$payload$manifest_path,
    manifest_sha256 = .wb_prov_sha256_file(path))
}

.wb_family_artifact_reference <- function(bundle, artifact_id, verify = FALSE) {
  con <- bundle$con
  type <- DBI::dbGetQuery(con, paste0("SELECT json_extract(provenance_json, '$.primitive_payload.schema') schema ",
    "FROM artifacts WHERE artifact_id=? AND type='cell_vector_family';"), params = list(artifact_id))
  if (nrow(type) != 1L || is.na(type$schema[[1]]) ||
      !identical(type$schema[[1]], "scworkbench.artifact.rectangular-family.v1")) return(NULL)
  row <- DBI::dbGetQuery(con, "SELECT provenance_json FROM artifacts WHERE artifact_id=?;", params = list(artifact_id))
  descriptor <- jsonlite::fromJSON(row$provenance_json[[1]], simplifyVector = FALSE)$primitive_payload
  path <- .wb_family_resolve_payload(bundle, descriptor$manifest_path, "rectangular family metadata")
  .wb_assert(identical(.wb_prov_sha256_file(path), descriptor$manifest_sha256),
    "Rectangular family metadata bytes differ from their retained identity.")
  x <- readRDS(path)
  .wb_family_validate(x)
  .wb_assert(!.wb_family_owned(x) && identical(x$rectangular$payload$manifest_path,
    descriptor$manifest_path), "Rectangular family metadata reference differs.")
  x <- .wb_family_bind_file(x, .wb_family_resolve_payload(bundle,
    x$rectangular$payload$path, "rectangular family scores"))
  if (verify) .wb_family_payload_file(bundle, x, TRUE)
  x
}

.wb_promote_rectangular_family <- function(bundle, run, out_name, prim,
    name = NULL, description = NULL, created_by = NULL, parent_artifacts = list(), workspace = NULL) {
  .wb_family_validate(prim)
  .wb_assert(inherits(workspace, "wb_promotion_workspace"),
    "Rectangular family publication requires the existing atomic promotion workspace.")
  artifact_id <- .wb_new_artifact_id("cell_vector_family", bundle)
  relative <- file.path("artifact_payloads", artifact_id)
  pending <- .wb_promotion_workspace_path(workspace, relative)
  dir.create(pending, recursive = TRUE, showWarnings = FALSE)
  if (.wb_family_owned(prim)) {
    .wb_family_write_values(prim, file.path(pending, "values.h5"))
    prim["value"] <- list(NULL)
    prim$rectangular$payload <- list(file = "values.h5",
      dimensions = as.integer(c(length(prim$key), length(prim$cell_id))),
      sha256 = .wb_prov_sha256_file(file.path(pending, "values.h5")))
  } else {
    original <- .wb_family_payload_file(bundle, prim, TRUE, workspace)
    .wb_assert(file.copy(original, file.path(pending, "values.h5")), "Could not retain family numerical payload.")
  }
  prim$rectangular$payload$path <- file.path(relative, "values.h5")
  prim$rectangular$payload$manifest_path <- file.path(relative, "payload.rds")
  prim <- .wb_family_bind_file(prim, file.path(pending, "values.h5"))
  saveRDS(.wb_family_stored_value(prim), file.path(pending, "payload.rds"), version = 3L, compress = FALSE)
  descriptor <- .wb_family_descriptor(bundle, prim, workspace)
  prov <- .wb_prov_json(run, parent_artifacts, output_name = out_name,
    primitive_payload = descriptor)
  DBI::dbExecute(bundle$con, paste0("INSERT INTO artifacts(artifact_id,type,name,description,created_at,created_by,",
    "source_op,input_space_id,input_matrix_id,cell_set,provenance_json,scworkbench_version) VALUES(?,?,?,?,?,?,?,?,?,?,?,?);"),
    params = list(artifact_id, "cell_vector_family", name %||% paste0(out_name, " (", run$op_name, ")"),
      description %||% NA_character_, format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), created_by %||% NA_character_,
      run$op_name, .wb_run_input_space_id(run), .wb_run_input_matrix_id(run), run$inputs$cell_set %||% "all",
      prov, as.character(utils::packageVersion("scworkbench"))))
  identity <- list(scheme = "scworkbench.content.object.canonical-json.v1", sha256 = .wb_family_hash(bundle, prim, TRUE))
  tree <- .wb_family_physical_closure(bundle, prim)
  DBI::dbExecute(bundle$con, paste0("INSERT INTO artifact_object_payload_meta ",
    "(artifact_id,kind,value_type,meta_present,content_identity_json,closure_identity_json) VALUES(?,?,?,?,?,?);"),
    params = list(artifact_id, "cell_vector_family", prim$value_type, 1L,
      .wb_operation_pack_canonical_json(identity), .wb_operation_pack_canonical_json(tree)))
  artifact_id
}

.wb_family_output_axes_assert <- function(value, name, declaration, request, operation, inputs) {
  .wb_family_validate(value, scan = TRUE)
  runtime <- attr(request, "runtime_axes")[[name]]
  rfk <- name %in% vapply(.wb_operation_pack_v3_rfk_policies(operation), `[[`, "", "output")
  if (rfk) return(invisible(TRUE)) # the existing outer sealed writer checks both axes
  # Computed Cartesian outputs have no inherited axis_source. Their exact
  # intrinsic axes are checked by the mandatory scientific-complete owner.
  cardinality <- attr(request, "current_cardinality")[[name]]
  if (!is.null(cardinality) && identical(cardinality$shape, "cell_key_cartesian"))
    return(invisible(TRUE))
  source <- inputs[[declaration$axis_source]] %||% attr(request, "registry_values")[[declaration$axis_source]]
  cells <- runtime$cells %||% source$cell_id
  keys <- runtime$keys %||% source$key
  if (!is.null(declaration$key_groups)) {
    groups <- declaration$key_groups
    required <- as.character(unlist(groups$required_keys, use.names = FALSE))
    optional <- unlist(lapply(groups$optional_groups, `[[`, "keys"), use.names = FALSE)
    .wb_assert(all(required %in% value$key) && all(value$key %in% c(required, optional)) &&
      all(vapply(groups$optional_groups, function(group) {
        k <- unlist(group$keys, use.names = FALSE); !any(k %in% value$key) || all(k %in% value$key)
      }, logical(1))), "Rectangular family keys differ from their declared groups.")
    keys <- c(required, optional[optional %in% value$key])
  }
  .wb_assert(identical(value$key, keys) && identical(value$cell_id, cells) &&
    identical(value$rectangular$row_order, "key_major"),
    "Rectangular family differs from its declared ordered key/cell axes.")
  invisible(TRUE)
}

.wb_family_connection_bundle <- function(con) structure(list(con = con,
  dir = .wb_bundle_dir_from_connection(con), staging_source_dir = con@ref$wb_staging_source_dir), class = "scworkbench_bundle")

.wb_family_physical_closure <- function(bundle, x) {
  path <- .wb_family_payload_file(bundle, x, TRUE)
  tree <- .wb_prov_path_identity(dirname(path))
  list(scheme = tree$content_identity_scheme, sha256 = tree$content_sha256)
}

.wb_family_artifact_marker <- function(con, artifact_id) {
  if (!.wb_table_exists(con, "artifacts") || !"provenance_json" %in% DBI::dbListFields(con, "artifacts")) return(FALSE)
  row <- DBI::dbGetQuery(con, paste0("SELECT json_extract(provenance_json, '$.primitive_payload.schema') schema ",
    "FROM artifacts WHERE artifact_id=? AND type='cell_vector_family';"), params = list(artifact_id))
  nrow(row) == 1L && !is.na(row$schema[[1]]) && identical(row$schema[[1]], "scworkbench.artifact.rectangular-family.v1")
}

.wb_family_reference_from_spec <- function(bundle, x, runs = NULL) {
  if (.wb_family_rectangular(x)) return(x)
  id <- NULL
  if (is.character(x) && length(x) == 1L) id <- sub("^artifact:", "", x)
  if (is.list(x) && identical(x$ref_type, "artifact")) id <- x$artifact_id
  if (is.list(x) && identical(x$type, "artifact")) id <- x$value
  if (!is.null(id)) return(.wb_family_artifact_reference(bundle, id))
  if (is.list(x) && identical(x$type, "primitive") && .wb_family_rectangular(x$value)) return(x$value)
  if (is.list(x) && identical(x$type, "session")) {
    candidate <- wb_resolve_primitive(bundle, x, runs = runs)
    if (.wb_family_rectangular(candidate)) return(candidate)
  }
  NULL
}

.wb_family_workspace <- function(bundle) {
  if (!inherits(bundle, "scworkbench_bundle") || is.null(bundle$con)) return(NULL)
  bundle$con@ref$wb_payload_workspace
}

.wb_family_subset <- function(bundle, x, keys = x$key, cells = x$cell_id) {
  .wb_family_validate_axes(keys, cells)
  .wb_assert(all(keys %in% x$key) && all(cells %in% x$cell_id),
    "Typed family selection exceeds its authenticated key/cell axes.")
  .wb_matrix_read_dense_guard(as.double(length(keys)) * length(cells), 3L,
    "selected cell_vector_family block")
  block <- .wb_family_read_block(bundle, x, keys, cells)
  wb_prim_cell_vector_family(rep(keys, each = length(cells)), rep(cells, times = length(keys)),
    as.double(t(block)), x$value_type, x$meta)
}

.wb_family_resolve_payload <- function(bundle, path, purpose) {
  workspace <- .wb_family_workspace(bundle)
  if (!is.null(workspace)) return(.wb_prov_resolve_payload_location(bundle, path,
    workspace = workspace, kind = purpose))
  .wb_read_path(bundle, path, expected_type = "file", purpose = purpose)
}

# One final-pass integrity check per distinct declared reference payload. This
# local set is discarded with the publication pass; it is never a read cache.
.wb_family_reference_sources_current <- function(bundle, request) {
  inputs <- attr(request, "registry_inputs")
  seen <- list(); bytes <- 0
  for (declaration in attr(request, "current_operation")$inputs) {
    if (!identical(declaration$kind, "cell_vector_family") ||
        !identical(declaration$participation, "reference")) next
    value <- inputs[[declaration$name]]
    if (!.wb_family_rectangular(value) || .wb_family_owned(value)) next
    path <- .wb_family_payload_file(bundle, value, verify = FALSE)
    key <- list(path = normalizePath(path, winslash = "/", mustWork = TRUE),
      sha256 = value$rectangular$payload$sha256,
      dimensions = value$rectangular$payload$dimensions)
    if (any(vapply(seen, identical, logical(1), y = key))) next
    .wb_family_payload_file(bundle, value, verify = TRUE)
    seen[[length(seen) + 1L]] <- key
    bytes <- bytes + file.info(path)$size
  }
  invisible(list(verified_sources = length(seen), verified_bytes = bytes))
}
