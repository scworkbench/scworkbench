# Native primitive delivery replaces legacy transport proof, not getter/storage
# ownership. Only intake and newly written outputs scan their scientific values.
.wb_operation_pack_v5_matrix_source <- function(bundle, matrix_id) {
  fail <- function(message) .wb_operation_pack_v3_error(
    "PRIMITIVE_SOURCE_UNAVAILABLE", message, "resolution")
  row <- DBI::dbGetQuery(bundle$con, "SELECT * FROM matrices WHERE matrix_id=?;", params=list(matrix_id))
  if (nrow(row) != 1L) fail("Bound matrix source is unavailable.")
  fragments <- wb_matrix_fragments(bundle, matrix_id)
  if (!nrow(fragments)) fail("Bound matrix source has no retained fragments.")
  state <- .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.native_source_state.v5",
    list(registry=as.list(row),fragments=as.list(fragments)))
  life <- DBI::dbGetQuery(bundle$con,
    "SELECT * FROM entity_lifecycle WHERE entity_kind='matrix' AND entity_id=?;",params=list(matrix_id))
  if (nrow(life)) {
    tomb <- DBI::dbGetQuery(bundle$con,
      "SELECT 1 FROM entity_tombstones WHERE entity_kind='matrix' AND entity_id=?;",params=list(matrix_id))
    if (nrow(life)!=1L || life$lifecycle_state[[1]]!='current' ||
        life$provenance_bound[[1]]!=1L || nrow(tomb) ||
        !grepl('^[0-9a-f]{64}$',life$identity_hash[[1]]))
      fail("Bound matrix foundation is not current and provenance-bound.")
    identity <- list(scheme=as.character(life$identity_scheme[[1]]),sha256=as.character(life$identity_hash[[1]]))
    return(list(source_kind="retained_matrix",reference=paste0("matrix:",matrix_id),
      content_identity=identity,state_identity=state,authority_identity=identity))
  }
  seal <- .wb_computed_matrix_seal(bundle, row)
  list(source_kind = "transition_output", reference = paste0("matrix:", matrix_id),
    content_identity = seal$value$fragment_manifest$fragments[[1]]$content_identity,
    state_identity = state, producer_occurrence = list(run_id = seal$ledger$run_id, output = seal$output))
}

.wb_computed_matrix_seal <- function(bundle, row) {
  matrix_id <- row$matrix_id[[1L]]
  fail <- function(message) .wb_operation_pack_v3_error(
    "PRIMITIVE_SOURCE_UNAVAILABLE", message, "resolution")
  # Stage-only predecessor results already have an existing reopened transition
  # seal. Read that seal; do not audit/copy/hash its numerical payload again.
  parts <- strsplit(as.character(row$path[[1]]),"/",fixed=TRUE)[[1]]
  at <- which(parts=="operation_calls")
  if (length(at)!=1L || length(parts)<at+4L || parts[[at+2L]]!='outputs')
    fail("Matrix source has neither an intake identity nor a retained transition seal.")
  transition <- parts[[at+1L]]; output <- parts[[at+3L]]
  relative <- paste(parts[seq_len(at+1L)],collapse="/")
  path <- .wb_read_owner(bundle,relative,expected_type="directory",purpose="native source seal")$absolute
  if (file.exists(file.path(path, "invocation.json"))) {
    ledger <- jsonlite::read_json(file.path(path, "invocation.json"), simplifyVector = FALSE)
    if (!identical(ledger$schema, "scworkbench.operation.invocation") ||
        !identical(ledger$completion, "complete"))
      fail("Matrix source invocation is incomplete or invalid.")
    outputs <- Filter(function(x) identical(x$name, output) &&
      identical(x$matrix_id, matrix_id), ledger$outputs)
    if (length(outputs) != 1L) fail("Matrix source occurrence differs from its invocation.")
    expected <- file.path("outputs", output, "payload.rds")
    if (!identical(outputs[[1]]$path, expected) ||
        !identical(.wb_operation_pack_v2_file_sha256(file.path(path, expected)), outputs[[1]]$payload_sha256))
      fail("Matrix source metadata differs from its completed output.")
    value <- readRDS(file.path(path, expected))
    return(list(ledger = ledger, value = value, output = output))
  }
  fail("Matrix source lacks its completed native invocation.")
}

.wb_operation_pack_v5_matrix_input_descriptor <- function(bundle,name,value,declaration,stage_root) {
  if (is.null(value$values)) {
    source <- .wb_operation_pack_v5_matrix_source(bundle,value$matrix_id)
  } else {
    value <- wb_prim_matrix_values(value$values,value$feature_id,value$cell_id,value$meta)
    relative <- paste0("inputs/",name,"/matrix")
    path <- file.path(stage_root,relative)
    dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
    .wb_matrix_write_continuous(value$values,path)
    identity <- .wb_operation_pack_v3_matrix_slice_content(value$values,value$feature_id,value$cell_id)
    tree <- .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.native_intake.v5",
      list(relative_root=relative,sha256=.wb_prov_file_tree_sha256(path)))
    source <- list(source_kind="owned_intake",reference=relative,content_identity=identity,
      state_identity=tree,authority_identity=tree)
  }
  descriptor <- list(kind="matrix",matrix_id=value$matrix_id %||% NULL,storage_profile="matrix_native_v1",reader="read_primitive",
    dimensions=unname(as.list(value$dimensions)),alignment=declaration$alignment,
    content_identity=source$content_identity,source_reference=source,
    feature_order_identity=.wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1",value$feature_id),
    cell_order_identity=.wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1",value$cell_id))
  descriptor$descriptor_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.input_descriptor.v5","descriptor excluding descriptor_identity",descriptor)
  list(name=name,reference=source$reference,descriptor=descriptor)
}

.wb_operation_pack_v5_sources_assert_current <- function(bundle,request,inputs) {
  for (contract in request$input_contracts) {
    if (identical(contract$reference$status, "verified_staged")) {
      observed <- .wb_completed_producer_reference(bundle, contract$name,
        inputs[[contract$name]], request$execution_capability$source_state_identity)
      if (!identical(observed, contract$reference)) .wb_operation_pack_v3_error(
        "PRIMITIVE_SOURCE_STALE", "Completed staged producer changed during invocation.", "execution")
      next
    }
    expected <- contract$reference$source_associations
    if (!length(expected)) next
    observed <- .wb_operation_pack_v5_source_associations(bundle,contract$reference$producer_occurrence)
    if (!identical(observed,expected)) .wb_operation_pack_v3_error(
      "PRIMITIVE_SOURCE_STALE","Producer source association changed after invocation binding.","execution")
  }
  for (record in request$inputs) {
    if (record$descriptor$kind!='matrix' || record$descriptor$source_reference$source_kind=='owned_intake') next
    value <- inputs[[record$name]]
    actual <- .wb_operation_pack_v5_matrix_source(bundle,value$matrix_id)
    if (!identical(actual,record$descriptor$source_reference))
      .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_STALE",
        "Matrix foundation changed after reference/selection binding.","execution")
  }
  invisible(TRUE)
}

# Check sparse entries before delivery, including fractional and nonfinite
# counts in double-backed BPCells sources. Never round or cast to validate.
.wb_matrix_counts_valid <- function(values) {
    valid <- function(x, ...) {
        if (is.double(x)) return(.Call(C_scwb_matrix_counts_valid, x))
        all(is.finite(x)) && all(x >= 0) && all(abs(x - round(x)) <= 1e-08)
    }
    if (inherits(values, "IterableMatrix")) {
        if (identical(BPCells::matrix_type(values), "uint32_t")) return(TRUE)
        checks <- BPCells::apply_by_col(values, valid)
        return(length(checks) == ncol(values) && all(vapply(checks, isTRUE, logical(1))))
    }
    valid(if (inherits(values, "sparseMatrix")) values@x else values)
}

.wb_operation_pack_v5_native_adapter <- function(adapter, request, operation, inputs, bundle, stage_root) {
    declarations <- attr(operation, "primitive_contract")$inputs
    for (record in request$inputs) {
        name <- record$name
        if (record$descriptor$kind != "matrix")
            next
        declaration <- Filter(function(x) identical(x$name, name), declarations)[[1]]
        contract <- Filter(function(x) identical(x$name, name), request$input_contracts)[[1]]
        value <- inputs[[name]]
        requirement <- declaration$matrix_contract
        if (identical(declaration$value_policy, "nonnegative_integer_v1"))
            requirement$measurement <- "counts"
        if (!is.null(requirement$measurement))
            .wb_require_matrix_measurement(bundle, value$matrix_id, requirement)
        if (identical(declaration$read_mode, "metadata_only")) {
            reader_name <- declaration$reader_name %||% name
            adapter$readers[[name]] <- NULL
            adapter$readers[[reader_name]] <- local({
                value <- value
                name <- name
                function(...) {
                  .wb_operation_pack_assert(!isTRUE(adapter$state$used) && !length(list(...)), "PRIMITIVE_READER_CLOSED",
                    "Metadata reader accepts no numeric selection.")
                  adapter$state$reader_calls[[length(adapter$state$reader_calls) + 1L]] <- list(category = "input", input = name)
                  structure(.wb_operation_pack_v2_deep_copy(value[c("kind", "matrix_id", "dimensions", "feature_id", "cell_id",
                    "storage_profile", "meta")]), class = "wb_primitive")
                }
            })
            next
        }
        # Multiple ordered row reads over column storage otherwise decode
        # the same columns once per feature batch. Use the existing temporary
        # index, scoped to this grant and released with the adapter.
        tile_rows <- identical(declaration$access_pattern, "feature_tiled") ||
            (identical(declaration$read_mode, "ordered_features") &&
             length(value$feature_id) > request$params[[declaration$block_size_parameter]])
        plan <- if (is.null(value$values))
            .wb_matrix_stream_reader(bundle, value$matrix_id,
              if (tile_rows) "features" else "cells",
              features = value$feature_id, cells = value$cell_id)
        else NULL
        if (!is.null(plan))
            adapter$state$matrix_reader_plans[[name]] <- plan
        adapter$state$native_readers[[name]] <- local({
            value <- value
            plan <- plan
            name <- name
            declaration <- declaration
            cells <- value$cell_id
            features <- value$feature_id
            cursor <- 1L
            calls <- 0L
            mode <- declaration$read_mode %||% "ordered_cells"
            ordered <- mode %in% c("ordered_cells", "ordered_features")
            unit <- if (mode == "ordered_features") "features" else "cells"
            observations <- list()
            width <- if (is.null(declaration$block_size_parameter))
                length(cells)
            else as.integer(request$params[[declaration$block_size_parameter]])
            read <- function(features_requested = NULL, cells_requested = NULL, lazy = FALSE) {
                axis <- if (mode == "ordered_features")
                  features
                else cells
                if (isTRUE(adapter$state$used) || (!mode %in% c("indexed_selection", "indexed_multipass") && cursor > length(axis)))
                  .wb_operation_pack_v3_error("PRIMITIVE_READER_CLOSED", "Native reader is complete or closed.", "execution")
                f <- as.character(features_requested %||% if (mode == "ordered_features") features[seq.int(cursor, min(length(features),
                  cursor + width - 1L))] else features)
                selected <- as.character(cells_requested %||% if (mode == "ordered_cells") cells[seq.int(cursor, min(length(cells),
                  cursor + width - 1L))] else cells)
                end <- cursor + if (mode == "ordered_features")
                  length(f) - 1L
                else length(selected) - 1L
                valid <- length(f) > 0L && length(selected) > 0L && !anyNA(f) && !anyNA(selected) && !anyDuplicated(f) &&
                  !anyDuplicated(selected) && all(f %in% features) && all(selected %in% cells)
                valid <- valid && if (mode %in% c("indexed_selection", "indexed_multipass"))
                  (mode == "indexed_multipass" || calls == 0L) && length(selected) <= width
                else if (mode == "ordered_features")
                  identical(selected, cells) && length(f) <= width && end <= length(features) && identical(f, features[seq.int(cursor,
                    end)])
                else identical(f, features) && length(selected) <= width && end <= length(cells) && identical(selected, cells[seq.int(cursor,
                  end)])
                if (!valid)
                  .wb_operation_pack_v3_error("PRIMITIVE_SELECTION_INVALID", paste0(
                    "Native read differs from its declared bounded selection discipline. Input ",
                    declaration$name, " uses ", mode, " with block limit ", width, ". ",
                    if (ordered) paste0("Read the next contiguous ", unit, " starting at position ",
                      cursor, " in issued order with the full other axis. For intentional cell reordering, ",
                      "declare indexed_multipass and check coverage in the runner.")
                    else "Check block size, call count and unique selected IDs against the issued axes."),
                    "execution")
                if (!ordered) .wb_matrix_progress_clear(adapter$state)
                values <- if (is.null(plan))
                  value$values[match(f, features), match(selected, cells), drop = FALSE]
                else plan$read(f, selected, lazy = lazy)
                if (identical(declaration$value_policy, "nonnegative_integer_v1") && !.wb_matrix_counts_valid(values))
                  .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH", "Typed matrix slice violates its nonnegative integer policy.",
                    "execution")
                cursor <<- if (mode %in% c("indexed_selection", "indexed_multipass"))
                  length(cells) + 1L
                else end + 1L
                calls <<- calls + 1L
                observations[[calls]] <<- list(feature_count = length(f), cell_count = length(selected))
                result <- structure(list(kind = "matrix", values = values, feature_id = f, cell_id = selected, dimensions = as.integer(dim(values)),
                  storage_profile = if (inherits(values, "IterableMatrix"))
                    "matrix_backed_chunked_v1" else "matrix_ordinary_v1", meta = list()), class = "wb_primitive")
                result$matrix_id <- value$matrix_id
                # A lazy view can still require work after delivery to the runner.
                if (ordered) {
                  adapter$state$matrix_progress <- TRUE
                  .wb_progress_units(paste("reader", name, "delivered"), end, length(axis), unit,
                                     source = "matrix")
                }
                result
            }
            list(read = read, completion = function() {
                if (cursor != (if (mode == "ordered_features") length(features) else length(cells)) + 1L) .wb_operation_pack_v3_error("PRIMITIVE_READER_INCOMPLETE",
                  "Native input selection was not completely consumed.", "execution")
                result <- list(name = name, call_count = calls, cell_count = length(cells), completion = "complete")
                result <- c(result, list(selection_mode = mode, calls = observations))
                result
            })
        })
        reader_name <- declaration$reader_name %||% name
        adapter$readers[[name]] <- NULL
        adapter$readers[[reader_name]] <- local({
            owned <- adapter$state$native_readers[[name]]$read
            function(features = NULL, cells = NULL, lazy = FALSE) owned(features, cells, lazy)
        })
    }
    .wb_operation_pack_v5_matrix_writers(adapter, request, operation, stage_root)
}

# The new logical scheduling contract converges on the same continuous codec,
# output tree seals, registry materializer and publication transaction as ABI3.
.wb_operation_pack_v5_matrix_writers <- function(base, request, operation, stage_root) {
    records <- Filter(function(x) !is.null(x$descriptor$logical_matrix_grant), request$outputs)
    if (!length(records))
        return(base)
    grants <- stats::setNames(records, vapply(records, `[[`, character(1), "name"))
    handles <- new.env(parent = emptyenv())
    open <- function(name) {
        record <- grants[[name]]
        if (is.null(record) || !is.null(handles[[name]]) || !is.null(base$state$writes[[name]]) || isTRUE(base$state$used))
            .wb_operation_pack_v3_error("PRIMITIVE_WRITER_UNAVAILABLE", "Logical matrix writer is unavailable or already opened.",
                "execution")
        grant <- record$descriptor$logical_matrix_grant
        features <- attr(grant, "features")
        cells <- attr(grant, "cells")
        state <- new.env(parent = emptyenv())
        state$cursor <- 1L
        state$parts <- list()
        state$finished <- FALSE
        write_block <- function(values, feature_ids = rownames(values), cell_ids = colnames(values)) {
            end <- state$cursor + length(cell_ids) - 1L
            if (isTRUE(state$finished) || isTRUE(base$state$used) || !length(cell_ids) || !identical(as.character(feature_ids),
                features) || end > length(cells) || !identical(as.character(cell_ids), cells[seq.int(state$cursor, end)]))
                .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_AXIS_INVALID", "Matrix output requires complete feature order and next exact ordered cells.",
                  "audit")
            valid <- (is.matrix(values) && is.numeric(values) && !is.complex(values)) || inherits(values, "dMatrix")
            numbers <- if (inherits(values, "sparseMatrix"))
                values@x
            else values
            if (!valid || !identical(as.integer(dim(values)), as.integer(c(length(features), length(cell_ids)))) || any(!is.finite(numbers)))
                .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_VALUES_INVALID", "Matrix output block must have declared dimensions and finite real values.",
                  "audit")
            ordinal <- length(state$parts) + 1L
            hook <- getOption("scworkbench.operation_pack_v3_fragment_test_hook", NULL)
            if (is.function(hook))
                hook(event = "before_fragment_write", output = name, fragment_ordinal = ordinal)
            relative <- file.path("outputs", name, ".logical_blocks", sprintf("part_%06d", ordinal))
            path <- file.path(stage_root, relative)
            dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
            dimnames(values) <- list(features, cell_ids)
            persisted <- .wb_matrix_write_continuous(values, path)
            if (!identical(rownames(persisted), features) || !identical(colnames(persisted), cell_ids))
                .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_AXIS_INVALID", "Persisted matrix axes differ from the declared output.",
                  "audit")
            state$parts[[ordinal]] <- relative
            state$cursor <- end + 1L
            if (is.function(hook))
                hook(event = "after_fragment_write", output = name, fragment_ordinal = ordinal)
            invisible(NULL)
        }
        finish <- function(semantic_metadata = list()) {
            if (isTRUE(state$finished) || isTRUE(base$state$used) || state$cursor != length(cells) + 1L)
                .wb_operation_pack_v3_error("PRIMITIVE_WRITER_INCOMPLETE", "Matrix output coverage is incomplete or already closed.",
                  "audit")
            layer <- wb_matrix_layer_semantics(grant$layer)
            supplied <- semantic_metadata[[.wb_matrix_layer_field()]]
            if (!is.null(supplied) && !identical(supplied, layer))
                .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_LAYER_INVALID", "Output layer contradicts its scientific declaration.",
                  "audit")
            semantic_metadata[[.wb_matrix_layer_field()]] <- layer
            # The declaration and axis source own these facts, never a caller's output label.
            semantic_metadata$matrix_measurement <- grant$measurement
            semantic_metadata$matrix_feature_type <- grant$feature_type
            relative <- file.path("outputs", name, "fragments", "part_000001")
            path <- file.path(stage_root, relative)
            dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
            if (length(state$parts) == 1L) {
                if (!file.rename(file.path(stage_root, state$parts[[1]]), path))
                  stop("Could not finalize the logical matrix output.", call. = FALSE)
                persisted <- .wb_bp_open_matrix_dir(path)
            }
            else {
                blocks <- lapply(state$parts, function(part) .wb_bp_open_matrix_dir(file.path(stage_root, part)))
                joined <- Reduce(function(x, y) cbind(x, y), blocks)
                persisted <- .wb_matrix_write_continuous(joined, path)
            }
            if (!identical(rownames(persisted), features) || !identical(colnames(persisted), cells))
                .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_AXIS_INVALID", "Consolidated output axes differ from its logical grant.",
                  "audit")
            content <- .wb_operation_pack_matrix_stream_identity(features, cells, function(columns) methods::as(persisted[,
                columns, drop = FALSE], "dgCMatrix"), 128L)
            unlink(file.path(stage_root, "outputs", name, ".logical_blocks"), recursive = TRUE)
            state$parts <- list(list(ordinal = 1L, cell_start = 1L, cell_count = length(cells), dimensions = list(length(features),
                length(cells)), feature_order_identity = grant$feature_order_identity, cell_order_identity = grant$cell_order_identity,
                content_identity = content, payload_manifest_identity = .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.payload_manifest.v2",
                  "matrix fragment payload tree", list(path = relative, sha256 = .wb_prov_file_tree_sha256(path)))))
            manifest <- list(schema = "scworkbench.operation_pack.logical_matrix_manifest.v5", logical_grant_identity = .wb_operation_pack_v3_unscoped_identity(grant$grant_identity),
                dimensions = list(length(features), length(cells)), feature_order_identity = grant$feature_order_identity,
                cell_order_identity = grant$cell_order_identity, fragment_count = length(state$parts), fragments = unname(state$parts))
            manifest$fragment_manifest_identity <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.logical_matrix_manifest.v5",
                "manifest excluding fragment_manifest_identity", manifest)
            value <- structure(list(kind = "matrix", matrix_id = record$allocated_id, dimensions = as.integer(c(length(features),
                length(cells))), feature_id = features, cell_id = cells, storage_profile = "matrix_backed_chunked_v1", fragment_manifest = manifest,
                publication_grant = record$descriptor$publication_grant, meta = semantic_metadata), class = "wb_primitive")
            value$publication_grant <- NULL
            value$fragment_manifest$schema <- "scworkbench.matrix.fragments"
            value$fragment_manifest$logical_grant_identity <- NULL
            value$fragment_manifest$fragment_manifest_identity <- NULL
            value$fragment_manifest$feature_order_identity <- NULL
            value$fragment_manifest$cell_order_identity <- NULL
            value$fragment_manifest$fragments <- lapply(value$fragment_manifest$fragments, function(part) {
                part$feature_order_identity <- part$cell_order_identity <- NULL
                part
            })
            payload <- file.path(stage_root, "outputs", name, "payload.rds")
            saveRDS(value, payload, version = 3L, compress = FALSE)
            base$state$writes[[name]] <- list(value = value, payload = payload, semantic_metadata = semantic_metadata, writer = "write_matrix")
            state$finished <- TRUE
            invisible(NULL)
        }
        handle <- list(write_block = write_block, finish = finish)
        handles[[name]] <- handle
        handle
    }
    base$writers$open_matrix <- open
    inherited <- base$writers$write_matrix
    base$writers$write_matrix <- function(name, value, semantic_metadata = list()) {
        if (is.null(grants[[name]]))
            return(inherited(name, value, semantic_metadata))
        if (!.wb_is_primitive(value) || value$kind != "matrix" || is.null(value$values))
            .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_VALUES_INVALID", "Owned matrix write requires wb_prim_matrix_values().",
                "execution")
        handle <- open(name)
        for (cells in wb_partition_axis(value$cell_id, 128L)) handle$write_block(value$values[, match(cells, value$cell_id),
            drop = FALSE], value$feature_id, cells)
        handle$finish(utils::modifyList(value$meta %||% list(), semantic_metadata))
    }
    base
}

.wb_operation_pack_v5_matrix_output_grant <- function(bundle, request, operation, output, inputs, params, record) {
    source <- inputs[[output$axis_source]]
    target <- as.character(params[[output$matrix_id_parameter]])
    if (length(target) != 1L || is.na(target) || !nzchar(target) || any(vapply(inputs, function(x) identical(x$matrix_id %||%
        NULL, target), logical(1))))
        .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_TARGET_INVALID", "Output must name a distinct nonempty matrix identifier.",
            "resolution")
    exists <- DBI::dbGetQuery(bundle$con, "SELECT 1 FROM matrices WHERE matrix_id=?;", params = list(target))
    if (nrow(exists) && (is.null(output$overwrite_parameter) || !isTRUE(params[[output$overwrite_parameter]])))
        .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_CONFLICT", "Native matrix target already exists; replacement requires its declared overwrite parameter.",
            "resolution")
    policy <- list(output = output$name, target_kind = "matrix", target_id_parameter = output$matrix_id_parameter, overwrite_parameter = output$overwrite_parameter %||%
        ".native_add_only")
    publication <- .wb_operation_pack_v3_publication_grant(bundle, policy, operation, params, request$execution_capability$source_state_identity,
        inputs)
    features <- source$feature_id
    cells <- source$cell_id
    type <- if (is.null(source$values))
        as.character(wb_matrix_info(bundle, source$matrix_id)$feature_type[[1]])
    else "feature"
    if (length(type) != 1L || is.na(type) || !nzchar(type))
        type <- "feature"
    logical <- list(schema = "scworkbench.operation_pack.logical_matrix_grant.v5", source_input = output$axis_source, dimensions = list(length(features),
        length(cells)), feature_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1", features),
        cell_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", cells), layer = .wb_pack_matrix_layer(output,
            params), feature_type = type, measurement = output$measurement)
    logical$grant_identity <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.logical_matrix_grant.v5",
        "grant excluding grant_identity", logical)
    attr(logical, "features") <- features
    attr(logical, "cells") <- cells
    record$allocated_id <- target
    record$descriptor$expected_dimensions <- logical$dimensions
    record$descriptor$expected_feature_order_identity <- logical$feature_order_identity
    record$descriptor$expected_cell_order_identity <- logical$cell_order_identity
    record$descriptor$logical_matrix_grant <- logical
    record$descriptor$publication_grant <- publication
    record
}


.wb_operation_pack_v5_bind_matrix <- function(bundle,value,selection=NULL,features=NULL) {
  # Ordinary R copy-on-modify; do not serialize an owned numerical matrix merely
  # to bind its axes. A backed source remains a getter reference.
  out <- value
  available <- if (is.null(value$values)) wb_cells_with_matrix(bundle,value$matrix_id) else value$cell_id
  cells <- selection %||% available
  available_features <- if (is.null(value$values)) wb_feature_ids(bundle,value$matrix_id) else value$feature_id
  features <- features %||% available_features
  if (!length(cells) || anyNA(cells) || anyDuplicated(cells) || any(!cells %in% available) ||
      !length(features) || anyNA(features) || anyDuplicated(features) || any(!features %in% available_features))
    .wb_operation_pack_v3_error("PRIMITIVE_SELECTION_INVALID","Native source selection has invalid axes.","resolution")
  out$feature_id<-features;out$cell_id<-cells
  if (!is.null(value$values) && (!identical(cells,available) || !identical(features,available_features)))
    out$values <- value$values[match(features,available_features),match(cells,available),drop=FALSE]
  out$dimensions<-as.integer(c(length(features),length(cells)))
  out$storage_profile<-if(is.null(value$values)) "matrix_backed_chunked_v1" else "matrix_ordinary_v1"
  out
}

# ABI5 uses the same executor, ancestry owner, writers and retained-record audit.
.wb_operation_pack_v5_reference <- function(value, source_scope_identity) {
  if (is.null(value)) return(list(status = "unavailable", reason = "owned_or_unretained_input"))
  list(status = "verified", artifact_id = value$artifact_id,
    producer_occurrence = list(source_snapshot_id = value$source_snapshot_id,
      source_run_id = value$source_run_id), output_role = value$source_output_name,
    content_identity = value$source_output_content_identity,
    source_run_identity = value$source_run_identity,
    source_scope_identity = source_scope_identity)
}

# Bounded association facts come from the authenticated producer occurrence's
# existing output bindings. These are identities/status, never space coordinates.
.wb_operation_pack_v5_source_associations <- function(bundle,occurrence) {
  rows <- DBI::dbGetQuery(bundle$con,paste0(
    "SELECT DISTINCT entity_id,content_hash,content_identity_scheme ",
    "FROM prov_run_entity_bindings WHERE snapshot_id=? AND run_id=? ",
    "AND direction='output' AND entity_kind='space' ORDER BY entity_id,content_hash;"),
    params=list(occurrence$source_snapshot_id,occurrence$source_run_id))
  lapply(seq_len(nrow(rows)),function(i) {
    id <- as.character(rows$entity_id[[i]])
    original <- if (!is.na(rows$content_hash[[i]]) &&
      grepl("^[0-9a-f]{64}$",rows$content_hash[[i]]) &&
      !is.na(rows$content_identity_scheme[[i]]) && nzchar(rows$content_identity_scheme[[i]]))
      list(scheme=as.character(rows$content_identity_scheme[[i]]),sha256=as.character(rows$content_hash[[i]])) else NULL
    current <- tryCatch({
      payload <- .wb_space_payload_registry_row(bundle,id)
      .wb_read_path(bundle,as.character(payload$path[[1]]),expected_type="file",purpose="current source association")
      identity <- .wb_prov_payload_identity(bundle,wb_prim_space(id))
      list(scheme=identity$content_identity_scheme,sha256=identity$content_sha256)
    },error=function(error) NULL)
    life <- DBI::dbGetQuery(bundle$con,
      "SELECT lifecycle_state,provenance_bound FROM entity_lifecycle WHERE entity_kind='space' AND entity_id=?;",params=list(id))
    status <- if (is.null(original) || is.null(current)) "unavailable" else
      if (nrow(life)!=1L || life$lifecycle_state[[1]]!='current' ||
          life$provenance_bound[[1]]!=1L) "not_current" else
      if (identical(original,current)) "current" else "changed"
    list(kind="space",source_id=id,source_content_identity=original,
      current_content_identity=current,status=status)
  })
}

# Promotion-first checks belong before new private session/transition state.
# This helper is wired only for explicit ABI4 retained_matrix_axis declarations.
.wb_operation_pack_v4_matrix_sources_precheck <- function(session, bundle, op_name, inputs) {
  record <- .wb_operation_pack_registry$operations[[op_name]]
  operation <- if (is.null(record)) NULL else record$definition$current_definition
  if (is.null(operation)) return(list())
  declarations <- list()
  policies <- list()
  for (output in operation$outputs) {
    sources <- Filter(function(source) identical(source$selection_mode,
      "retained_matrix_axis"), output$axis_sources %||% list())
    if (!length(sources)) next
    policies[[length(policies) + 1L]] <- .wb_operation_pack_v4_graph_budgets(output$resource_budgets)
    declarations <- c(declarations, sources)
  }
  if (!length(declarations)) return(list())
  budgets <- policies[[1L]]
  if (length(policies) > 1L) for (policy in policies[-1L]) for (name in names(budgets)) {
    value <- min(as.numeric(budgets[[name]]), as.numeric(policy[[name]]))
    budgets[[name]] <- if (is.character(budgets[[name]])) format(value, scientific = FALSE,
      trim = TRUE) else value
  }
  connections <- list(bundle$con)
  if (!is.null(session$staging_bundle)) connections <- c(connections, list(session$staging_bundle$con))
  for (con in connections) budgets <- .wb_graph_effective_budgets(con, budgets)
  restore <- .wb_graph_aggregate_connection_budget(connections, budgets)
  on.exit(restore(), add = TRUE)
  selected <- list()
  for (source in declarations) {
    name <- source$input_name
    if (!is.null(selected[[name]])) next
    resolved <- .wb_resolve_input(bundle, session, name, "matrix", inputs)
    value <- resolved$value
    .wb_graph_require(identical(value$kind, "matrix") && is.null(value$values) &&
      .wb_graph_string(value$matrix_id), "GRAPH_SOURCE_AUTHORITY_REQUIRED",
      "Graph matrix binding requires a durable promoted matrix source; promote pending matrices first.")
    producer_ref <- NULL
    if (length(resolved$parents)) {
      .wb_graph_require(length(resolved$parents) == 1L, "GRAPH_SOURCE_AUTHORITY_REQUIRED",
        "Graph matrix source has ambiguous session producers.")
      run <- .wb_get_run(session, resolved$parents[[1L]])
      output_names <- names(run$outputs)[vapply(run$outputs, function(output)
        identical(output$kind, "matrix") && identical(output$matrix_id, value$matrix_id), logical(1))]
      explicit <- inputs[[name]] %||% inputs[[paste0(name, "_ref")]]
      if (is.list(explicit) && identical(explicit$ref_type, "run"))
        output_names <- intersect(output_names, explicit$output)
      .wb_graph_require(length(output_names) == 1L, "GRAPH_SOURCE_AUTHORITY_REQUIRED",
        "Graph matrix source must identify one exact producer output.")
      producer_ref <- wb_ref_run(run$run_id, output_names[[1L]])
    } else {
      # A direct primitive cannot bypass the promotion-first rule for an
      # otherwise known pending session output with the same logical ID.
      candidates <- .wb_session_output_refs_by_id(session, "matrix", value$matrix_id)
      .wb_graph_require(length(candidates) <= 1L, "GRAPH_SOURCE_AUTHORITY_REQUIRED",
        "Graph matrix source has ambiguous session producers.")
      if (length(candidates)) producer_ref <- candidates[[1L]]
    }
    selection <- .wb_graph_matrix_retained_selector(bundle, value$matrix_id, budgets, producer_ref)
    retained <- .wb_graph_matrix_retained_snapshot(bundle, selection, budgets)
    .wb_matrix_bounded_source_verify(bundle, value$matrix_id, budgets)
    actual <- .wb_graph_native_matrix_identity(bundle, value$matrix_id, budgets)
    .wb_graph_require(identical(actual, retained$source_payload_closure_identity),
      "GRAPH_SOURCE_AUTHORITY_INVALID", "Actual matrix differs from its retained producer before staging.")
    selected[[name]] <- list(matrix_id = value$matrix_id, producer_ref = producer_ref,
      selection = selection)
  }
  selected
}
