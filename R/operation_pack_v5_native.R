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
  # Stage-only predecessor results already have an existing reopened transition
  # seal. Read that seal; do not audit/copy/hash its numerical payload again.
  parts <- strsplit(as.character(row$path[[1]]),"/",fixed=TRUE)[[1]]
  at <- which(parts=="operation_calls")
  if (length(at)!=1L || length(parts)<at+4L || parts[[at+2L]]!='outputs')
    fail("Matrix source has neither an intake identity nor a retained transition seal.")
  transition <- parts[[at+1L]]; output <- parts[[at+3L]]
  relative <- paste(parts[seq_len(at+1L)],collapse="/")
  path <- .wb_bundle_path_require(bundle,relative,expected_type="directory",purpose="native source seal")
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
    return(list(source_kind = "transition_output", reference = paste0("matrix:", matrix_id),
      content_identity = value$fragment_manifest$fragments[[1]]$content_identity,
      state_identity = state, producer_occurrence = list(run_id = ledger$run_id, output = output)))
  }
  request <- jsonlite::read_json(file.path(path,"request.json"),simplifyVector=FALSE)
  receipt <- jsonlite::read_json(file.path(path,"receipt.json"),simplifyVector=FALSE)
  status <- jsonlite::read_json(file.path(path,"state.json"),simplifyVector=FALSE)
  if (!identical(status$state,"reopened")) fail("Matrix source transition is incomplete.")
  .wb_operation_pack_v3_assert_self_identity(request,"request_identity","PRIMITIVE_SOURCE_UNAVAILABLE","resolution")
  .wb_operation_pack_v3_assert_self_identity(receipt,"receipt_identity","PRIMITIVE_SOURCE_UNAVAILABLE","resolution")
  outputs <- Filter(function(x) identical(x$name,output) && identical(x$allocated_id,matrix_id),receipt$outputs)
  if (length(outputs)!=1L || !identical(receipt$request_identity,request$request_identity) ||
      !identical(status$receipt_identity,receipt$receipt_identity)) fail("Matrix source seal contradicts its occurrence.")
  list(source_kind="transition_output",reference=paste0("transition:",transition,"/",output),
    content_identity=outputs[[1]]$descriptor$content_identity,state_identity=state,
    authority_identity=.wb_operation_pack_v3_unscoped_identity(receipt$receipt_identity))
}

.wb_operation_pack_v5_matrix_input_descriptor <- function(bundle,name,value,declaration,stage_root) {
  if (!is.null(value$native_reference)) {
    source <- value$native_reference$source
  } else if (is.null(value$values)) {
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
    expected <- contract$reference$source_associations
    if (!length(expected)) next
    observed <- .wb_operation_pack_v5_source_associations(bundle,contract$reference$producer_occurrence)
    if (!identical(observed,expected)) .wb_operation_pack_v3_error(
      "PRIMITIVE_SOURCE_STALE","Producer source association changed after invocation binding.","execution")
  }
  for (record in request$inputs) {
    if (record$descriptor$kind!='matrix' || record$descriptor$source_reference$source_kind=='owned_intake') next
    value <- inputs[[record$name]]
    actual <- if (!is.null(value$native_reference))
      .wb_operation_pack_v5_resolve_intake(bundle,value$native_reference$ref)$native_reference$source else
      .wb_operation_pack_v5_matrix_source(bundle,value$matrix_id)
    if (!identical(actual,record$descriptor$source_reference))
      .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_STALE",
        "Matrix foundation changed after reference/selection binding.","execution")
  }
  invisible(TRUE)
}

.wb_operation_pack_v5_native_adapter <- function(adapter,request,operation,inputs,bundle,stage_root) {
  declarations <- attr(operation,"primitive_contract")$inputs
  for (record in request$inputs) {
    name <- record$name
    if (record$descriptor$kind!='matrix') next
    declaration <- Filter(function(x) identical(x$name,name),declarations)[[1]]
    contract <- Filter(function(x) identical(x$name,name),request$input_contracts)[[1]]
    value <- inputs[[name]]
    if (identical(declaration$value_policy, "nonnegative_integer_v1")) {
      info <- wb_matrix_info(bundle, value$matrix_id)
      .wb_operation_pack_assert(nrow(info) == 1L && identical(tolower(info$layer[[1L]]), "counts") &&
        !grepl("log|norm|scale|cp10k|tfidf", tolower(value$matrix_id)),
        "PYBENCH_INPUT_IDENTITY_MISMATCH", "Count-like typed input requires its original counts layer and source naming policy.")
    }
    if (isTRUE(request$current) && identical(declaration$read_mode, "metadata_only")) {
      reader_name <- declaration$reader_name %||% name
      adapter$readers[[name]] <- NULL
      adapter$readers[[reader_name]] <- local({ value <- value; name <- name
        function(...) {
          .wb_operation_pack_assert(!isTRUE(adapter$state$used) && !length(list(...)),
            "PRIMITIVE_READER_CLOSED", "Metadata reader accepts no numeric selection.")
          adapter$state$reader_calls[[length(adapter$state$reader_calls) + 1L]] <- list(category = "input", input = name)
          structure(.wb_operation_pack_v2_deep_copy(value[c("kind", "matrix_id", "dimensions",
            "feature_id", "cell_id", "storage_profile", "meta")]), class = "wb_primitive")
        }
      })
      next
    }
    plan <- if (is.null(value$values)) .wb_matrix_stream_reader(bundle,value$matrix_id,
      "cells",features=value$feature_id,cells=value$cell_id,
      .fragments=attr(value,"native_intake_fragments",exact=TRUE)) else NULL
    if (!is.null(plan)) adapter$state$matrix_reader_plans[[name]] <- plan
    adapter$state$native_readers[[name]] <- local({
      value <- value; plan <- plan; name <- name; declaration <- declaration
      cells <- value$cell_id; features <- value$feature_id; cursor <- 1L; calls <- 0L
      mode <- if (isTRUE(request$current)) declaration$read_mode %||% "ordered_cells" else "ordered_cells"
      observations <- list()
      width <- if (isTRUE(request$current) && is.null(declaration$block_size_parameter)) length(cells) else
        as.integer(request$params[[declaration$block_size_parameter]])
      read <- function(features_requested=NULL,cells_requested=NULL) {
        axis <- if (mode == "ordered_features") features else cells
        if (isTRUE(adapter$state$used) || (!mode %in% c("indexed_selection", "indexed_multipass") && cursor>length(axis)))
          .wb_operation_pack_v3_error("PRIMITIVE_READER_CLOSED","Native reader is complete or closed.","execution")
        f <- as.character(features_requested %||% if (mode == "ordered_features")
          features[seq.int(cursor,min(length(features),cursor+width-1L))] else features)
        selected <- as.character(cells_requested %||% if (mode == "ordered_cells")
          cells[seq.int(cursor,min(length(cells),cursor+width-1L))] else cells)
        end <- cursor + if (mode == "ordered_features") length(f)-1L else length(selected)-1L
        valid <- length(f) > 0L && length(selected) > 0L && !anyNA(f) && !anyNA(selected) &&
          !anyDuplicated(f) && !anyDuplicated(selected) && all(f %in% features) && all(selected %in% cells)
        valid <- valid && if (mode %in% c("indexed_selection", "indexed_multipass"))
          (mode == "indexed_multipass" || calls == 0L) && length(selected) <= width else
          if (mode == "ordered_features") identical(selected,cells) && length(f) <= width &&
            end <= length(features) && identical(f,features[seq.int(cursor,end)]) else
          identical(f,features) && length(selected) <= width && end <= length(cells) &&
            identical(selected,cells[seq.int(cursor,end)])
        if (!valid)
          .wb_operation_pack_v3_error("PRIMITIVE_SELECTION_INVALID",
            "Native read differs from its declared bounded selection discipline.","execution")
        values <- if (is.null(plan)) value$values[match(f,features),match(selected,cells),drop=FALSE] else plan$read(f,selected)
        numbers <- if (inherits(values, "sparseMatrix")) values@x else values
        if (identical(declaration$value_policy, "nonnegative_integer_v1") &&
            (any(!is.finite(numbers)) || any(numbers < 0) || any(abs(numbers - round(numbers)) > 1e-8)))
          .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH", "Typed matrix slice violates its nonnegative integer policy.", "execution")
        cursor <<- if (mode %in% c("indexed_selection", "indexed_multipass")) length(cells)+1L else end+1L
        calls <<- calls+1L
        observations[[calls]] <<- list(feature_count=length(f),cell_count=length(selected))
        result <- structure(list(kind="matrix",values=values,feature_id=f,cell_id=selected,
          dimensions=as.integer(dim(values)),storage_profile="matrix_ordinary_v1",meta=list()),class="wb_primitive")
        if (isTRUE(request$current)) result$matrix_id <- value$matrix_id
        result
      }
      list(read=read,completion=function() {
        if (cursor!=(if (mode == "ordered_features") length(features) else length(cells))+1L) .wb_operation_pack_v3_error("PRIMITIVE_READER_INCOMPLETE",
          "Native input selection was not completely consumed.","execution")
        result <- list(name=name,call_count=calls,cell_count=length(cells),completion="complete")
        if (isTRUE(request$current)) result <- c(result,list(selection_mode=mode,calls=observations))
        result
      })
    })
    reader_name <- if (isTRUE(request$current)) declaration$reader_name %||% name else name
    adapter$readers[[name]] <- NULL
    adapter$readers[[reader_name]] <- local({owned <- adapter$state$native_readers[[name]]$read
      function(features=NULL,cells=NULL) owned(features,cells)})
  }
  .wb_operation_pack_v5_matrix_writers(adapter,request,operation,stage_root)
}

# The new logical scheduling contract converges on the same continuous codec,
# output tree seals, registry materializer and publication transaction as ABI3.
.wb_operation_pack_v5_matrix_writers <- function(base,request,operation,stage_root) {
  records <- Filter(function(x) !is.null(x$descriptor$logical_matrix_grant),request$outputs)
  if (!length(records)) return(base)
  grants <- stats::setNames(records,vapply(records,`[[`,character(1),"name"))
  handles <- new.env(parent=emptyenv())
  open <- function(name) {
    record <- grants[[name]]
    if (is.null(record) || !is.null(handles[[name]]) || !is.null(base$state$writes[[name]]) || isTRUE(base$state$used))
      .wb_operation_pack_v3_error("PRIMITIVE_WRITER_UNAVAILABLE","Logical matrix writer is unavailable or already opened.","execution")
    grant <- record$descriptor$logical_matrix_grant
    features <- attr(grant,"features");cells <- attr(grant,"cells")
    state <- new.env(parent=emptyenv());state$cursor<-1L;state$parts<-list();state$finished<-FALSE
    write_block <- function(values,feature_ids=rownames(values),cell_ids=colnames(values)) {
      end <- state$cursor+length(cell_ids)-1L
      if (isTRUE(state$finished) || isTRUE(base$state$used) || !length(cell_ids) ||
          !identical(as.character(feature_ids),features) || end>length(cells) ||
          !identical(as.character(cell_ids),cells[seq.int(state$cursor,end)]))
        .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_AXIS_INVALID",
          "Matrix output requires complete feature order and next exact ordered cells.","audit")
      valid <- (is.matrix(values) && is.numeric(values) && !is.complex(values)) || inherits(values,"dMatrix")
      numbers <- if (inherits(values,"sparseMatrix")) values@x else values
      if (!valid || !identical(as.integer(dim(values)),as.integer(c(length(features),length(cell_ids)))) ||
          any(!is.finite(numbers))) .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_VALUES_INVALID",
            "Matrix output block must have declared dimensions and finite real values.","audit")
      ordinal <- length(state$parts)+1L
      hook <- getOption("scworkbench.operation_pack_v3_fragment_test_hook",NULL)
      if (is.function(hook)) hook(event="before_fragment_write",output=name,fragment_ordinal=ordinal)
      relative <- file.path("outputs",name,".logical_blocks",sprintf("part_%06d",ordinal))
      path <- file.path(stage_root,relative);dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
      dimnames(values) <- list(features,cell_ids)
      persisted <- .wb_matrix_write_continuous(values,path)
      if (!identical(rownames(persisted),features) || !identical(colnames(persisted),cell_ids))
        .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_AXIS_INVALID","Persisted matrix axes differ from the declared output.","audit")
      # Logical callback boundaries are transient. Physical registration and
      # output sealing happen once after complete ordered coverage.
      state$parts[[ordinal]] <- relative
      state$cursor <- end+1L
      if (is.function(hook)) hook(event="after_fragment_write",output=name,fragment_ordinal=ordinal)
      invisible(NULL)
    }
    finish <- function(semantic_metadata=list()) {
      if (isTRUE(state$finished) || isTRUE(base$state$used) || state$cursor!=length(cells)+1L)
        .wb_operation_pack_v3_error("PRIMITIVE_WRITER_INCOMPLETE","Matrix output coverage is incomplete or already closed.","audit")
      layer <- wb_matrix_layer_semantics(grant$layer)
      supplied <- semantic_metadata[[.wb_matrix_layer_field()]]
      if (!is.null(supplied) && !identical(supplied,layer))
        .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_LAYER_INVALID","Output layer contradicts its scientific declaration.","audit")
      semantic_metadata[[.wb_matrix_layer_field()]] <- layer
      relative <- file.path("outputs",name,"fragments","part_000001")
      path <- file.path(stage_root,relative)
      dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
      if (length(state$parts)==1L) {
        if (!file.rename(file.path(stage_root,state$parts[[1]]),path))
          stop("Could not finalize the logical matrix output.",call.=FALSE)
        persisted <- .wb_bp_open_matrix_dir(path)
      } else {
        blocks <- lapply(state$parts,function(part)
          .wb_bp_open_matrix_dir(file.path(stage_root,part)))
        joined <- Reduce(function(x,y) cbind(x,y),blocks)
        persisted <- .wb_matrix_write_continuous(joined,path)
      }
      if (!identical(rownames(persisted),features) || !identical(colnames(persisted),cells))
        .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_AXIS_INVALID",
          "Consolidated output axes differ from its logical grant.","audit")
      # Keep the existing scientific content scheme and bounded numerical scan.
      # No full output is materialized to compute this once-per-output seal.
      content <- .wb_operation_pack_matrix_stream_identity(features,cells,
        function(columns) methods::as(persisted[,columns,drop=FALSE],"dgCMatrix"),128L)
      unlink(file.path(stage_root,"outputs",name,".logical_blocks"),recursive=TRUE)
      state$parts <- list(list(ordinal=1L,cell_start=1L,cell_count=length(cells),
        dimensions=list(length(features),length(cells)),
        feature_order_identity=grant$feature_order_identity,
        cell_order_identity=grant$cell_order_identity,content_identity=content,
        payload_manifest_identity=.wb_operation_pack_v2_identity_scoped(
          "scworkbench.operation_pack.payload_manifest.v2","matrix fragment payload tree",
          list(path=relative,sha256=.wb_prov_file_tree_sha256(path)))))
      manifest <- list(schema="scworkbench.operation_pack.logical_matrix_manifest.v5",
        logical_grant_identity=.wb_operation_pack_v3_unscoped_identity(grant$grant_identity),
        dimensions=list(length(features),length(cells)),feature_order_identity=grant$feature_order_identity,
        cell_order_identity=grant$cell_order_identity,fragment_count=length(state$parts),fragments=unname(state$parts))
      manifest$fragment_manifest_identity <- .wb_operation_pack_v2_identity_scoped(
        "scworkbench.operation_pack.logical_matrix_manifest.v5","manifest excluding fragment_manifest_identity",manifest)
      value <- structure(list(kind="matrix",matrix_id=record$allocated_id,
        dimensions=as.integer(c(length(features),length(cells))),feature_id=features,cell_id=cells,
        storage_profile="matrix_backed_chunked_v1",fragment_manifest=manifest,
        publication_grant=record$descriptor$publication_grant,meta=semantic_metadata),class="wb_primitive")
      if (isTRUE(request$current)) {
        # Retain scientific axes, values/fragment seals and metadata, not an
        # administrative grant/manifest witness hierarchy in the payload.
        value$publication_grant <- NULL
        value$fragment_manifest$schema <- "scworkbench.matrix.fragments"
        value$fragment_manifest$logical_grant_identity <- NULL
        value$fragment_manifest$fragment_manifest_identity <- NULL
        value$fragment_manifest$feature_order_identity <- NULL
        value$fragment_manifest$cell_order_identity <- NULL
        value$fragment_manifest$fragments <- lapply(value$fragment_manifest$fragments, function(part) {
          part$feature_order_identity <- part$cell_order_identity <- NULL; part
        })
      }
      payload <- file.path(stage_root,"outputs",name,"payload.rds")
      saveRDS(value,payload,version=3L,compress=FALSE)
      base$state$writes[[name]] <- list(value=value,payload=payload,semantic_metadata=semantic_metadata,writer="write_matrix")
      state$finished<-TRUE;invisible(NULL)
    }
    handle <- list(write_block=write_block,finish=finish)
    handles[[name]] <- handle
    handle
  }
  base$writers$open_matrix <- open
  inherited <- base$writers$write_matrix
  base$writers$write_matrix <- function(name,value,semantic_metadata=list()) {
    if (is.null(grants[[name]])) return(inherited(name,value,semantic_metadata))
    if (!.wb_is_primitive(value) || value$kind!='matrix' || is.null(value$values))
      .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_VALUES_INVALID","Owned matrix write requires wb_prim_matrix_values().","execution")
    handle <- open(name)
    for (cells in wb_partition_axis(value$cell_id,128L)) handle$write_block(
      value$values[,match(cells,value$cell_id),drop=FALSE],value$feature_id,cells)
    handle$finish(utils::modifyList(value$meta %||% list(),semantic_metadata))
  }
  base
}

.wb_operation_pack_v5_matrix_output_grant <- function(bundle,request,operation,output,inputs,params,record) {
  source <- inputs[[output$axis_source]]
  target <- as.character(params[[output$matrix_id_parameter]])
  if (length(target)!=1L || is.na(target) || !nzchar(target) ||
      any(vapply(inputs,function(x) identical(x$matrix_id %||% NULL,target),logical(1))))
    .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_TARGET_INVALID","Output must name a distinct nonempty matrix identifier.","resolution")
  exists <- DBI::dbGetQuery(bundle$con,"SELECT 1 FROM matrices WHERE matrix_id=?;",params=list(target))
  if (nrow(exists) && (is.null(output$overwrite_parameter) || !isTRUE(params[[output$overwrite_parameter]])))
    .wb_operation_pack_v3_error("PRIMITIVE_OUTPUT_CONFLICT","Native matrix target already exists; replacement requires its declared overwrite parameter.","resolution")
  policy <- list(output=output$name,target_kind="matrix",target_id_parameter=output$matrix_id_parameter,
    overwrite_parameter=output$overwrite_parameter %||% ".native_add_only")
  publication <- .wb_operation_pack_v3_publication_grant(bundle,policy,operation,params,
    request$execution_capability$source_state_identity,inputs)
  features <- source$feature_id;cells <- source$cell_id
  type <- if (is.null(source$values) && is.null(source$native_reference))
    as.character(wb_matrix_info(bundle,source$matrix_id)$feature_type[[1]]) else "feature"
  if (length(type)!=1L || is.na(type) || !nzchar(type)) type <- "feature"
  logical <- list(schema="scworkbench.operation_pack.logical_matrix_grant.v5",
    source_input=output$axis_source,dimensions=list(length(features),length(cells)),
    feature_order_identity=.wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1",features),
    cell_order_identity=.wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1",cells),
    layer=if (isTRUE(request$current)) .wb_pack_matrix_layer(output,params) else output$layer,feature_type=type)
  logical$grant_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.logical_matrix_grant.v5","grant excluding grant_identity",logical)
  attr(logical,"features")<-features;attr(logical,"cells")<-cells
  record$allocated_id <- target
  record$descriptor$expected_dimensions <- logical$dimensions
  record$descriptor$expected_feature_order_identity <- logical$feature_order_identity
  record$descriptor$expected_cell_order_identity <- logical$cell_order_identity
  record$descriptor$logical_matrix_grant <- logical
  record$descriptor$publication_grant <- publication
  record
}

.wb_operation_pack_v5_native_record_assert <- function(request,receipt,path=NULL) {
  fail <- function(message) .wb_operation_pack_v3_error("PYBENCH_REOPEN_VALIDATION_FAILED",message,"native_record")
  matrix_inputs <- Filter(function(x) x$kind=="matrix",request$input_contracts)
  reads <- receipt$native_reads %||% list()
  if (!identical(vapply(matrix_inputs,`[[`,character(1),"name"),
      vapply(reads,`[[`,character(1),"name")) || length(reads)!=length(matrix_inputs))
    fail("Native read completion does not cover the input closure.")
  for (i in seq_along(reads)) {
    read <- reads[[i]];input <- matrix_inputs[[i]]
    if (!identical(read$completion,"complete") || read$cell_count!=input$cell_count ||
        read$call_count<ceiling(input$cell_count/input$max_block_cells) || read$call_count>input$cell_count)
      fail("Native read completion contradicts the bound selection.")
  }
  grants <- Filter(function(x) !is.null(x$descriptor$logical_matrix_grant),request$outputs)
  for (record in grants) {
    grant <- record$descriptor$logical_matrix_grant
    observed <- Filter(function(x) identical(x$name,record$name),receipt$outputs)
    if (length(observed)!=1L) fail("Logical output is absent.")
    manifest <- observed[[1]]$descriptor$matrix_fragment_manifest
    .wb_operation_pack_v3_assert_self_identity(grant,"grant_identity","PYBENCH_REOPEN_VALIDATION_FAILED","reopen")
    .wb_operation_pack_v3_assert_self_identity(manifest,"fragment_manifest_identity","PYBENCH_REOPEN_VALIDATION_FAILED","reopen")
    if (!identical(observed[[1]]$descriptor$feature_order_identity,grant$feature_order_identity) ||
        !identical(observed[[1]]$descriptor$cell_order_identity,grant$cell_order_identity))
      fail("Observed logical output axes differ from the issued selection.")
    if (!identical(manifest$logical_grant_identity,.wb_operation_pack_v3_unscoped_identity(grant$grant_identity)) ||
        !identical(manifest$dimensions,grant$dimensions) ||
        !identical(manifest$feature_order_identity,grant$feature_order_identity) ||
        !identical(manifest$cell_order_identity,grant$cell_order_identity) ||
        manifest$fragment_count!=length(manifest$fragments) || !length(manifest$fragments))
      fail("Logical output seal contradicts its issued axes.")
    cursor<-1L
    value <- if (!is.null(path)) readRDS(file.path(path,"outputs",record$name,"payload.rds")) else NULL
    if (!is.null(value) && (!is.null(value$values) || !identical(value$matrix_id,record$allocated_id) ||
        !identical(.wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1",value$feature_id),grant$feature_order_identity) ||
        !identical(.wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1",value$cell_id),grant$cell_order_identity)))
      fail("Retained logical matrix metadata contradicts its axes or target.")
    for (i in seq_along(manifest$fragments)) {
      part <- manifest$fragments[[i]]
      if (part$ordinal!=i || part$cell_start!=cursor || part$cell_count<1L ||
          part$dimensions[[1]]!=grant$dimensions[[1]] || part$dimensions[[2]]!=part$cell_count ||
          !identical(part$feature_order_identity,grant$feature_order_identity)) fail("Logical output parts have invalid coverage.")
      if (!is.null(value) && !identical(part$cell_order_identity,
          .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1",value$cell_id[seq.int(cursor,cursor+part$cell_count-1L)])))
        fail("Logical output part order contradicts its retained axis.")
      cursor<-cursor+part$cell_count
    }
    if (cursor!=grant$dimensions[[2]]+1L) fail("Logical output coverage is incomplete.")
  }
  if (!is.null(path)) for (record in request$inputs) {
    source <- record$descriptor$source_reference
    if (!identical(source$source_kind,"owned_intake")) next
    if (!identical(source$reference,paste0("inputs/",record$name,"/matrix")))
      fail("Native intake payload root differs from its declared input closure.")
    actual <- .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.native_intake.v5",
      list(relative_root=source$reference,sha256=.wb_prov_file_tree_sha256(file.path(path,source$reference))))
    if (!identical(actual,source$state_identity)) fail("Native owned intake payload differs from its retained identity.")
  }
  invisible(TRUE)
}

.wb_operation_pack_v5_bind_matrix <- function(bundle,value,selection=NULL,features=NULL) {
  # Ordinary R copy-on-modify; do not serialize an owned numerical matrix merely
  # to bind its axes. A backed source remains a getter reference.
  if (!is.null(value$native_reference))
    value <- .wb_operation_pack_v5_resolve_intake(bundle,value$native_reference$ref)
  out <- value
  native <- !is.null(value$native_reference)
  available <- if (is.null(value$values) && !native) wb_cells_with_matrix(bundle,value$matrix_id) else value$cell_id
  cells <- selection %||% available
  available_features <- if (is.null(value$values) && !native) wb_feature_ids(bundle,value$matrix_id) else value$feature_id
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

.wb_operation_pack_v5_resolve_intake <- function(bundle,ref) {
  ref <- .wb_validate_reference_shape(ref,"native intake reference")
  transition <- .wb_operation_pack_v2_safe_component(ref$transition_id,"transition_id")
  input <- .wb_operation_pack_v2_safe_component(ref$input,"input")
  relative <- file.path("operation_calls",transition)
  path <- .wb_bundle_path_require(bundle,relative,expected_type="directory",purpose="retained native intake")
  if (!all(file.exists(file.path(path,c("request.json","receipt.json","state.json")))))
    .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_UNAVAILABLE","Native intake invocation is incomplete or unavailable.","resolution")
  request <- jsonlite::read_json(file.path(path,"request.json"),simplifyVector=FALSE)
  receipt <- jsonlite::read_json(file.path(path,"receipt.json"),simplifyVector=FALSE)
  state <- jsonlite::read_json(file.path(path,"state.json"),simplifyVector=FALSE)
  .wb_operation_pack_v3_assert_self_identity(request,"request_identity","PRIMITIVE_SOURCE_UNAVAILABLE","resolution")
  .wb_operation_pack_v3_assert_self_identity(receipt,"receipt_identity","PRIMITIVE_SOURCE_UNAVAILABLE","resolution")
  record <- Filter(function(x) identical(x$name,input),request$inputs)
  contract <- Filter(function(x) identical(x$name,input),request$input_contracts %||% list())
  valid <- request$pack_abi_version %in% c("5") && identical(state$state,"reopened") &&
    identical(state$receipt_identity,receipt$receipt_identity) &&
    identical(receipt$request_identity,request$request_identity) &&
    identical(request$transition$run_id,ref$run_id) && length(record)==1L && length(contract)==1L &&
    identical(record[[1]]$descriptor$kind,"matrix") &&
    identical(record[[1]]$descriptor$source_reference$source_kind,"owned_intake") &&
    identical(.wb_operation_pack_canonical_json(record[[1]]$descriptor$descriptor_identity),
      .wb_operation_pack_canonical_json(ref$identity))
  if (!valid) .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_UNAVAILABLE",
    "Native intake reference does not match its retained invocation input.","resolution")
  original <- record[[1]]$descriptor$source_reference
  if (!identical(original$reference,paste0("inputs/",input,"/matrix")))
    .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_UNAVAILABLE","Native intake root is outside its declared input.","resolution")
  root <- file.path(relative,original$reference)
  .wb_bundle_path_require(bundle,root,expected_type="directory",purpose="native intake payload")
  payload <- .wb_bp_open_matrix_dir(file.path(bundle$dir,root))
  features <- rownames(payload);cells <- colnames(payload)
  if (length(features)!=contract[[1]]$feature_count || length(cells)!=contract[[1]]$cell_count ||
      !identical(.wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1",features),contract[[1]]$feature_order_identity) ||
      !identical(.wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1",cells),contract[[1]]$cell_order_identity))
    .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_UNAVAILABLE",
      "Retained native intake axes contradict its invocation input.","resolution")
  source <- list(source_kind="retained_intake",reference=paste0("transition:",transition,"/input/",input),
    content_identity=original$content_identity,state_identity=original$state_identity,
    authority_identity=.wb_operation_pack_v3_unscoped_identity(receipt$receipt_identity))
  value <- structure(list(kind="matrix",matrix_id=NULL,values=NULL,feature_id=features,cell_id=cells,
    dimensions=as.integer(c(length(features),length(cells))),storage_profile="matrix_native_intake_v1",
    native_reference=list(ref=ref,source=source),meta=list()),class="wb_primitive")
  attr(value,"native_intake_fragments") <- data.frame(path=root,
    feature_ids_json=.wb_matrix_fragment_axis_json(features),cell_ids_json=.wb_matrix_fragment_axis_json(cells),
    stringsAsFactors=FALSE)
  value
}
