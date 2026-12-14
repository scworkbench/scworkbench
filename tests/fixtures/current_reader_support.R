.current_space_reader <- function(b, cells, width) {
  input <- .wb_operation_pack_v7_bind_space(b, wb_prim_space("source"))
  op <- list(inputs = list(list(name = "source", kind = "space", participation = "selected")),
    outputs = list(), space_reads = list(list(name = "selected", input = "source",
      role = "query", selection = list(policy = "parameter_cell_selector_v1",
        parameter = "cells"), chunk_size_parameter = "width")))
  inputs <- list(source = input)
  request <- .wb_pack_prepare(b, list(), op, inputs, list(cells = cells, width = width),
    "transition", "session", "run", "ephemeral", list(), tempdir(), input$cell_id)
  state <- new.env(parent = emptyenv())
  adapter <- .wb_operation_pack_v7_adapter(list(state = state, readers = list()),
    request, op, inputs, b)
  list(request = request, adapter = adapter, input = input)
}

.current_matrix_reader <- function(input, width, mode = "indexed_multipass", bundle = NULL) {
  operation <- list()
  attr(operation, "primitive_contract") <- list(inputs = list(list(name = "counts",
    read_mode = mode, block_size_parameter = "width")))
  request <- list(inputs = list(list(name = "counts", descriptor = list(kind = "matrix"))),
    params = list(width = width), input_contracts = list(list(name = "counts")), outputs = list())
  state <- new.env(parent = emptyenv())
  .wb_operation_pack_v5_native_adapter(list(state = state, readers = list()), request,
    operation, list(counts = input), bundle, tempdir())
}
