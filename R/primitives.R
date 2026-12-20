.wb_is_primitive <- function(x) {
  inherits(x, "wb_primitive") && is.list(x) && !is.null(x$kind)
}

.wb_assert_kind <- function(x, expected_kind, where = "") {
  .wb_assert(.wb_is_primitive(x), paste0("Expected primitive object", where, "."))
  .wb_assert(identical(as.character(x$kind), as.character(expected_kind)),
             paste0("Expected kind '", expected_kind, "'", where, ", got '", x$kind, "'."))
  invisible(TRUE)
}

#' Create a `cell_vector_family` Primitive
#'
#' Construct a cell-by-key numeric primitive from long vectors or a key-by-cell
#' double matrix with intrinsic ordered axes. Typical uses include
#' pseudotime, lineage weights, and per-cell signature families.
#'
#' @param key Family-member key for each row, or ordered matrix row keys.
#' @param cell_id Canonical cell id for each row, or ordered matrix column cells.
#' @param value Numeric value for each row, or a key-by-cell numeric matrix.
#'   Finite values and `NA_real_` are
#'   durably supported; `NaN` and infinite values are rejected at promotion.
#' @param value_type Semantic value type, usually `"continuous"`.
#' @param meta Optional named list of identity-bearing contract metadata. Its
#'   exact R representation is restored after durable promotion.
#'
#' @param row_order Logical row order for matrix carriers: `"cell_major"` or
#'   `"key_major"`. This preserves the existing long-family scientific identity.
#' @return A `wb_primitive` of kind `cell_vector_family`.
#' @export
wb_prim_cell_vector_family <- function(key, cell_id, value, value_type = "continuous", meta = list(),
    row_order = "cell_major") {
  if (is.null(meta)) meta <- list()
  if (is.matrix(value)) {
    .wb_assert(is.numeric(value) && !is.complex(value), "Family matrix must contain real numeric scores.")
    if (typeof(value) != "double") storage.mode(value) <- "double"
    out <- structure(list(kind = "cell_vector_family", key = as.character(key),
      cell_id = as.character(cell_id), value = value,
      value_type = as.character(value_type), meta = meta,
      rectangular = list(schema = "scworkbench.family.rectangular.v1", row_order = row_order)),
      class = "wb_primitive")
    .wb_family_validate(out, scan = TRUE)
    return(out)
  }

  structure(
    list(
      kind = "cell_vector_family",
      key = as.character(key),
      cell_id = as.character(cell_id),
      value = as.numeric(value),
      value_type = as.character(value_type),
      meta = meta
    ),
    class = "wb_primitive"
  )
}

#' Create a `relation_family` Primitive
#'
#' Sparse long-form relation family (edge-table-like shape).
#' Optional row-wise fields (`weight`, `value`, `distance`) must match the row count when provided.
#'
#' @param key Relation-family key for each row.
#' @param cell_id Canonical cell id for each row.
#' @param weight Optional numeric relation weight.
#' @param value Optional numeric relation value.
#' @param distance Optional numeric relation distance.
#' @param meta Optional named list of identity-bearing contract metadata. Its
#'   exact R representation is restored after durable promotion.
#'
#' @return A `wb_primitive` of kind `relation_family`.
#' @export
wb_prim_relation_family <- function(key, cell_id, weight = NULL, value = NULL, distance = NULL, meta = list()) {
  n <- length(key)
  .wb_assert(length(cell_id) == n, "relation_family: key/cell_id length mismatch")
  if (!is.null(weight)) .wb_assert(length(weight) == n, "relation_family: key/weight length mismatch")
  if (!is.null(value)) .wb_assert(length(value) == n, "relation_family: key/value length mismatch")
  if (!is.null(distance)) .wb_assert(length(distance) == n, "relation_family: key/distance length mismatch")
  if (is.null(meta)) meta <- list()

  structure(
    list(
      kind = "relation_family",
      key = as.character(key),
      cell_id = as.character(cell_id),
      weight = if (is.null(weight)) NULL else as.numeric(weight),
      value = if (is.null(value)) NULL else as.numeric(value),
      distance = if (is.null(distance)) NULL else as.numeric(distance),
      meta = meta
    ),
    class = "wb_primitive"
  )
}

#' Create a `space` Primitive
#'
#' @param space_id Registered space identifier.
#'
#' @return A `wb_primitive` of kind `space`.
#' @export
wb_prim_space  <- function(space_id)  structure(list(kind="space",  space_id=as.character(space_id)),  class="wb_primitive")
#' Create a `matrix` Primitive
#'
#' @param matrix_id Registered logical matrix identifier.
#'
#' @return A `wb_primitive` of kind `matrix`.
#' @export
wb_prim_matrix <- function(matrix_id) structure(list(kind="matrix", matrix_id=as.character(matrix_id)), class="wb_primitive")
#' Create a `space_2d` Primitive
#'
#' @param space_id Registered two-dimensional space identifier.
#'
#' @return A `wb_primitive` of kind `space_2d`.
#' @export
wb_prim_space_2d <- function(space_id) {
  structure(
    list(kind = "space_2d", space_id = as.character(space_id)),
    class = "wb_primitive"
  )
}


# Keep existing identity-bearing text where it already round-trips. The historical
# as.character(double) format can collapse adjacent pseudotimes into false ties.
.wb_cell_vector_text <- function(x, value_type) {
  text <- as.character(x)
  if (!identical(value_type, "continuous") || !is.double(x) || !is.numeric(x))
    return(text)
  value <- as.double(x)
  restored <- suppressWarnings(as.numeric(text))
  repair <- is.finite(value) & (is.na(restored) | restored != value |
    (value == 0 & 1 / value < 0))
  if (any(repair)) text[repair] <- sprintf("%.17g", value[repair])
  text
}

#' Create a `cell_vector` Primitive
#'
#' Continuous doubles use round-trip decimal text. Existing labels are kept
#' when they already preserve the value. Categorical labels are unchanged.
#'
#' @param x Named atomic vector. Names must be canonical cell ids.
#' @param value_type Semantic value type, such as `"categorical"` or
#'   `"continuous"`.
#' @param meta Optional named list of identity-bearing metadata. Its exact R
#'   representation is restored after durable promotion.
#'
#' @return A `wb_primitive` of kind `cell_vector`.
#' @export
wb_prim_cell_vector <- function(x, value_type = "categorical", meta = list()) {
  stopifnot(is.atomic(x), !is.null(names(x)))
  .wb_assert(is.null(meta) || is.list(meta),
             "cell_vector meta must be NULL or a named list.")
  payload <- list(
    kind = "cell_vector",
    cell_id = as.character(names(x)),
    value = .wb_cell_vector_text(x, as.character(value_type)),
    value_type = as.character(value_type)
  )
  # Preserve the historical no-metadata object shape and identity. A non-empty
  # metadata contract is explicit, durable, and identity-bearing.
  if (length(meta)) payload$meta <- meta
  structure(payload, class = "wb_primitive")
}

# Path rows retain their supplied order. Validate tuple equality directly rather
# than concatenating keys, since path names may contain any delimiter.
.wb_path_2d_family_validate <- function(prim) {
  fields <- c("key", "point", "x", "y")
  .wb_assert(all(fields %in% names(prim)) &&
    all(vapply(prim[fields], Negate(is.null), logical(1))),
    "path_2d_family missing fields")
  .wb_assert(length(unique(lengths(prim[fields]))) == 1L,
    "path_2d_family: length mismatch")
  .wb_assert(is.character(prim$key) && !anyNA(prim$key) &&
    all(nzchar(prim$key)), "path_2d_family: keys must be non-empty strings")
  .wb_assert(is.numeric(prim$point) && all(is.finite(prim$point)) &&
    all(prim$point == as.integer(prim$point)),
    "path_2d_family: points must be finite integers")
  .wb_assert(is.numeric(prim$x) && is.numeric(prim$y) &&
    all(is.finite(prim$x)) && all(is.finite(prim$y)),
    "path_2d_family: coordinates must be finite numbers")
  .wb_assert(!anyDuplicated(data.frame(key = prim$key, point = prim$point,
    stringsAsFactors = FALSE)), "path_2d_family: duplicate key/point tuple")
  invisible(TRUE)
}

#' Create a `path_2d_family` Primitive
#'
#' @param key Path-family key for each point, often a lineage or segment id.
#' @param point Integer point index along each path.
#' @param x,y Numeric display coordinates for each path point.
#' @param meta Optional named list of identity-bearing display and provenance
#'   metadata. Its exact R representation is restored after durable promotion.
#'
#' @return A `wb_primitive` of kind `path_2d_family`.
#' @export
wb_prim_path_2d_family <- function(key, point, x, y, meta = list()) {
  if (is.null(meta)) meta <- list()
  structure(
    list(
      kind  = "path_2d_family",
      key   = as.character(key),       # lineage_id
      point = as.integer(point),       # point index along curve
      x     = as.numeric(x),
      y     = as.numeric(y),
      meta  = meta
    ),
    class = "wb_primitive"
  )
}

#' Create a `space_path_family` Primitive
#'
#' @param space_id Registered space identifier for each path point.
#' @param path_id Path identifier for each point.
#' @param point Integer point index along each path.
#' @param dim Coordinate dimension for each value.
#' @param value Numeric coordinate value.
#' @param meta Optional named list of identity-bearing contract metadata. Its
#'   exact R representation is restored after durable promotion.
#'
#' @return A `wb_primitive` of kind `space_path_family`.
#' @export
wb_prim_space_path_family <- function(space_id, path_id, point, dim, value, meta = list()) {
  n <- length(path_id)
  .wb_assert(length(space_id) == n, "space_path_family: space_id/path_id length mismatch")
  .wb_assert(length(point) == n, "space_path_family: path_id/point length mismatch")
  .wb_assert(length(dim) == n, "space_path_family: path_id/dim length mismatch")
  .wb_assert(length(value) == n, "space_path_family: path_id/value length mismatch")
  if (is.null(meta)) meta <- list()

  structure(
    list(
      kind = "space_path_family",
      space_id = as.character(space_id),
      path_id = as.character(path_id),
      point = as.integer(point),
      dim = as.integer(dim),
      value = as.numeric(value),
      meta = meta
    ),
    class = "wb_primitive"
  )
}


#' Create a `model_ref` Primitive
#'
#' @param model_space_id Identifier of the space containing model coordinates.
#' @param in_space_id Identifier of the model input space.
#' @param engine Model engine name.
#' @param artifact_id Optional promoted model artifact id.
#'
#' @return A `wb_primitive` of kind `model_ref`.
#' @export
wb_prim_model_ref <- function(model_space_id, in_space_id, engine = "uwot", artifact_id = NULL) {
  structure(
    list(
      kind = "model_ref",
      engine = engine,
      model_space_id = as.character(model_space_id),
      in_space_id    = as.character(in_space_id),
      artifact_id    = artifact_id
    ),
    class = "wb_primitive"
  )
}

#' Create A `feature_table` Primitive
#'
#' Wrap a data frame as a canonical `feature_table` primitive. Use
#' `table_type` and `meta` to specialize the table contract while keeping the
#' primitive kind stable.
#'
#' @param table Data frame payload.
#' @param table_type Specialization label for downstream contracts, for example
#'   `"trajectory_de"` or `"markers"`.
#' @param meta Optional named list of additional contract metadata.
#'
#' @return A `wb_primitive` of kind `feature_table`.
#'
#' @export
wb_prim_feature_table <- function(table, table_type = "generic", meta = list()) {
  .wb_assert(is.data.frame(table), "table must be a data.frame")
  if (is.null(meta)) meta <- list()
  structure(
    list(
      kind = "feature_table",
      table_type = as.character(table_type)[1],
      table = table,
      meta = meta,
      table_storage = .wb_sql_table_declaration(table,meta)
    ),
    class = "wb_primitive"
  )
}

#' Create An `obs_table` Primitive
#'
#' Wrap a data frame as a canonical `obs_table` primitive. Use `table_type`,
#' `entity_kind`, and `meta` to describe specialized observation-style tables
#' without inventing new primitive kinds.
#'
#' @param table Data frame payload.
#' @param table_type Specialization label for downstream contracts, for example
#'   `"trajectory_smooth"` or `"trajectory_signature_smooth"`.
#' @param entity_kind Observation entity label used by downstream consumers.
#' @param meta Optional named list of additional contract metadata.
#'
#' @return A `wb_primitive` of kind `obs_table`.
#'
#' @export
wb_prim_obs_table <- function(table, table_type = "generic", entity_kind = "generic", meta = list()) {
  .wb_assert(is.data.frame(table), "table must be a data.frame")
  if (is.null(meta)) meta <- list()
  structure(
    list(
      kind = "obs_table",
      table_type = as.character(table_type)[1],
      entity_kind = as.character(entity_kind)[1],
      table = table,
      meta = meta,
      table_storage = .wb_sql_table_declaration(table,meta)
    ),
    class = "wb_primitive"
  )
}

#' Construct An Owned Matrix Primitive
#'
#' Supply a computed matrix to a native primitive writer, or an anonymous owned
#' input to a native operation. Core owns intake, storage and publication.
#' Symbolic registered matrices continue to use [wb_prim_matrix()].
#' @param values Numeric matrix or numeric sparse Matrix.
#' @param feature_ids Unique feature axis, defaulting to row names.
#' @param cell_ids Unique cell axis, defaulting to column names.
#' @param meta Scientific metadata.
#' @return An owned `wb_primitive` matrix, with no fabricated durable identifier.
#' @export
wb_prim_matrix_values <- function(values, feature_ids = rownames(values),
    cell_ids = colnames(values), meta = list()) {
  valid <- (is.matrix(values) && is.numeric(values) && !is.complex(values)) ||
    inherits(values, "dMatrix")
  .wb_assert(valid && length(dim(values)) == 2L,
    "Owned matrix values must be an ordinary numeric matrix or numeric Matrix.")
  axis <- function(ids, n) is.character(ids) && length(ids) == n && n > 0L &&
    !anyNA(ids) && all(nzchar(ids)) && !anyDuplicated(ids)
  .wb_assert(axis(feature_ids, nrow(values)) && axis(cell_ids, ncol(values)),
    "Owned matrix axes must be complete unique nonempty identifiers.")
  numbers <- if (inherits(values, "sparseMatrix")) values@x else values
  .wb_assert(all(is.finite(numbers)), "Owned matrix values must be finite.")
  dimnames(values) <- list(feature_ids, cell_ids)
  structure(list(kind = "matrix", values = values,
    dimensions = as.integer(dim(values)), feature_id = feature_ids,
    cell_id = cell_ids, storage_profile = "matrix_ordinary_v1",
    meta = meta %||% list()), class = "wb_primitive")
}

#' Create an owned computed space
#'
#' Current native writers allocate the durable identity and publish coordinates.
#' Register input foundations with `wb_add_space()` before passing a reference.
#' The two-dimensional constructor requires exactly two dimensions.
#' @param values Finite real matrix, cells by dimensions, with dimension labels.
#' @param cell_ids Ordered unique cell identifiers, defaulting to row names.
#' @param meta Scientific metadata.
#' @return A computed `wb_primitive` of kind `space` or `space_2d`.
#' @export
wb_prim_space_values <- function(values, cell_ids = rownames(values), meta = list()) {
  .wb_assert(is.matrix(values) && is.numeric(values) && !is.complex(values) &&
    all(is.finite(values)) && nrow(values) > 0L && ncol(values) > 0L,
    "Space values must be a nonempty finite real matrix.")
  .wb_assert(is.character(cell_ids) && length(cell_ids) == nrow(values) &&
    !anyNA(cell_ids) && all(nzchar(cell_ids)) && !anyDuplicated(cell_ids),
    "Space cells must be unique nonempty strings in row order.")
  labels <- colnames(values)
  .wb_assert(is.character(labels) && length(labels) == ncol(values) &&
    !anyNA(labels) && all(nzchar(labels)) && !anyDuplicated(labels),
    "Space dimension labels must be unique nonempty strings.")
  attributes(values) <- list(dim = dim(values), dimnames = list(cell_ids, labels))
  structure(list(kind = "space", values = values, cell_id = cell_ids,
    dimensions = as.integer(dim(values)), storage_profile = "space_dense_v1",
    meta = meta %||% list()), class = "wb_primitive")
}
#' @rdname wb_prim_space_values
#' @export
wb_prim_space_2d_values <- function(values, cell_ids = rownames(values), meta = list()) {
  out <- wb_prim_space_values(values, cell_ids, meta)
  .wb_assert(ncol(values) == 2L, "space_2d requires exactly two coordinate dimensions.")
  out$kind <- "space_2d"
  out
}
