source(if (dir.exists("tests/fixtures")) "tests/fixtures/current_reader_support.R" else
  "fixtures/current_reader_support.R", local = TRUE)

.wb_owned_block_fixture <- function(n = 16L, kind = "matrix") {
  structure(list(kind = kind, values = matrix(as.double(seq_len(n * n)), n,
    dimnames = list(paste0("f", seq_len(n)), paste0("c", seq_len(n)))),
    cell_id = paste0("c", seq_len(n)), feature_id = paste0("f", seq_len(n)),
    dimensions = c(n, n), meta = list(label = "owned block",
      nested = list(a = 1))), class = "wb_primitive")
}

test_engine_owned_block_copy_isolation_contract <- function() {
  original <- .wb_owned_block_fixture()
  expected <- unserialize(serialize(original, NULL))
  adapter <- .current_matrix_reader(original, 16L)
  read <- adapter$readers$counts
  first <- read()
  second <- read()
  first$values[1L, 1L] <- -1
  dimnames(first$values)[[1L]][1L] <- "changed"
  first$cell_id[1L] <- "foreign"
  first$meta$nested$a <- 999
  stopifnot(identical(original, expected), identical(second$values, expected$values),
    identical(second, read()))
  original$values[2L, 2L] <- -2
  stopifnot(identical(second$values, expected$values))
  TRUE
}

test_engine_owned_block_copy_fallback_contract <- function() {
  # The numeric reader now projects the block and drops private metadata.
  mutable <- new.env(parent = emptyenv())
  mutable$value <- 1
  for (value in list(mutable, structure(list(value = 1), class = "reference_like"),
      methods::new("externalptr"), methods::getRefClass("envRefClass")$new())) {
    original <- .wb_owned_block_fixture()
    original$meta$nested$value <- value
    attr(original$values, "hidden_mutable") <- mutable
    result <- .current_matrix_reader(original, 16L)$readers$counts()
    stopifnot(identical(result$meta, list()), is.null(attr(result$values, "hidden_mutable")),
      identical(as.numeric(original$values), as.numeric(result$values)))
  }
  TRUE
}

test_engine_owned_block_copy_identity_contract <- function() {
  value <- .wb_owned_block_fixture()
  identity <- .wb_operation_pack_v3_matrix_slice_content
  before <- identity(value$values, value$feature_id, value$cell_id)
  delivered <- .current_matrix_reader(value, 16L)$readers$counts()
  stopifnot(identical(before, identity(delivered$values, delivered$feature_id, delivered$cell_id)),
    identical(delivered$dimensions, value$dimensions),
    identical(delivered$values, value$values))
  TRUE
}

test_engine_owned_block_copy_resource_contract <- function() {
  # Deliver bounded columns. Copying the full parent for each call would
  # exceed the allocation ceiling even for the smaller fixture.
  for (size in c(512L, 2000L)) {
    value <- .wb_owned_block_fixture(size)
    read <- .current_matrix_reader(value, 8L)$readers$counts
    ids <- value$cell_id[1:8]
    stopifnot(identical(read(cells = ids)$values, value$values[, 1:8]))
    allocation <- tempfile("owned_block_alloc_")
    on.exit(unlink(allocation), add = TRUE)
    Rprofmem(allocation)
    tryCatch(for (i in seq_len(20L)) invisible(read(cells = ids)),
      finally = Rprofmem(NULL))
    lines <- readLines(allocation, warn = FALSE)
    bytes <- sum(as.numeric(sub(" .*", "", lines[grepl("^[0-9]+", lines)])))
    stopifnot(bytes > 0, bytes / 20 < 1024^2)
  }
  TRUE
}

test_engine_owned_block_copy_typed_space_reader_contract <- function() {
  root <- tempfile("space_copy_")
  b <- wb_init_bundle(root)
  on.exit({wb_close_bundle(b); unlink(root, recursive = TRUE)}, add = TRUE)
  values <- .wb_owned_block_fixture(4L, "space")$values
  cells <- rownames(values)
  wb_define_cells(b, cells)
  wb_add_space(b, "source", values)
  adapter <- .current_space_reader(b, cells, 2L)$adapter
  first <- adapter$readers$selected(cells[1:2])
  first$values[,] <- 0
  first$meta$nested$a <- -1
  second <- adapter$readers$selected(cells[3:4])
  again <- .current_space_reader(b, cells, 2L)$adapter$readers$selected(cells[1:2])
  stopifnot(identical(as.numeric(again$values), as.numeric(values[1:2, ])),
    identical(as.numeric(second$values), as.numeric(values[3:4, ])),
    identical(second$meta, again$meta), length(adapter$state$reader_calls) == 2L)
  for (selection in list(cells[1:2], "foreign", cells)) {
    error <- tryCatch(adapter$readers$selected(selection), error = identity)
    stopifnot(inherits(error, "wb_operation_pack_error"))
  }
  TRUE
}
