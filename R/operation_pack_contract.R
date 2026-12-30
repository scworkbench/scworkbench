# Shared current declaration parsing, canonical identity and parameter helpers.
# Existing intrinsic identity formats and diagnostic classes retain their names.


.wb_operation_pack_v2_error <- function(code, message, phase, ...) {
  .wb_operation_pack_abort(code, message, phase = phase, ...,
    class = "wb_operation_pack_v2_error")
}

.wb_operation_pack_v2_id <- function(scheme, value, scope = NULL) {
  out <- list(scheme = scheme)
  if (!is.null(scope)) out$scope <- scope
  out$sha256 <- .wb_operation_pack_sha256(value)
  out
}

.wb_operation_pack_v2_file_sha256 <- function(path) {
  .wb_require_pkg("digest", "operation-pack v2 file identity")
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

# A small strict JSON grammar pass is intentionally performed before jsonlite.
# It rejects duplicate raw object keys, trailing content, and malformed values
# without ever constructing a last-key-wins object.
.wb_operation_pack_v2_assert_strict_json <- function(text) {
  text <- enc2utf8(as.character(text)[1])
  .wb_operation_pack_assert(!is.na(text) && !is.na(iconv(text, from = "UTF-8",
    to = "UTF-8", sub = NA_character_)), "OPERATION_PACK_MANIFEST_PARSE_INVALID",
    "Manifest source is not valid UTF-8.", class = "wb_operation_pack_v2_error")
  # Use one UTF-8 byte buffer; whole key tokens are decoded as UTF-8 below.
  # This avoids repeated Unicode-prefix traversal as well as suffix copies.
  bytes <- charToRaw(text)
  n <- length(bytes)
  # Pre-index lexical starts once. Repeated substr(text, i, n) copied and
  # rescanned the remaining snapshot for every field (quadratic work). These
  # positions use the byte buffer consistently; the grammar is unchanged.
  string_specials <- gregexpr('["\\\\\\x00-\\x1F]', text,
    perl = TRUE, useBytes = TRUE)[[1L]]
  scalar_starts <- gregexpr(
    "(?:true|false|null|-?(?:0|[1-9][0-9]*)(?:[.][0-9]+)?(?:[eE][+-]?[0-9]+)?)",
    text, perl = TRUE, useBytes = TRUE)[[1L]]
  scalar_ends <- scalar_starts + attr(scalar_starts, "match.length")
  floor_index <- if (exists("C_scwb_json_index_floor", inherits = TRUE))
    function(x, positions) .Call(C_scwb_json_index_floor, positions, x) else
      function(x, positions) {
        left <- 0L; right <- length(positions)
        while (left < right) {
          mid <- floor((as.double(left) + right + 1) / 2)
          if (positions[[mid]] <= x) left <- mid else right <- mid - 1L
        }
        left
      }
  byte <- function(i) if (i > n) "" else rawToChar(bytes[[i]])
  slice <- function(first, last) {
    out <- rawToChar(bytes[seq.int(first, last)])
    Encoding(out) <- "UTF-8"
    out
  }
  skip <- function(i) {
    while (i <= n && byte(i) %in% c(" ", "\t", "\r", "\n")) i <- i + 1L
    i
  }
  string_end <- function(i) {
    if (!identical(byte(i), '"')) stop("expected string")
    j <- i + 1L
    while (j <= n) {
      # Jump over ordinary UTF-8 bytes using the pre-indexed ASCII delimiters.
      # Escape and surrogate validation below is unchanged.
      hit <- floor_index(j - 1L, string_specials) + 1L
      if (hit > length(string_specials)) stop("unterminated string")
      j <- string_specials[[hit]]
      if (identical(byte(j), '"')) return(j + 1L)
      if (identical(byte(j), "\\")) {
        j <- j + 1L
        if (j > n) stop("unterminated escape")
        if (identical(byte(j), "u")) {
          if (j + 4L > n || !grepl("^[0-9A-Fa-f]{4}$", slice(j + 1L, j + 4L))) {
            stop("invalid unicode escape")
          }
          code <- strtoi(slice(j + 1L, j + 4L), 16L)
          if (code >= 0xD800 && code <= 0xDBFF) {
            if (j + 10L > n || slice(j + 5L, j + 6L) != "\\u" ||
                !grepl("^[0-9A-Fa-f]{4}$", slice(j + 7L, j + 10L)))
              stop("unpaired high surrogate")
            low <- strtoi(slice(j + 7L, j + 10L), 16L)
            if (low < 0xDC00 || low > 0xDFFF) stop("invalid surrogate pair")
            j <- j + 6L
          } else if (code >= 0xDC00 && code <= 0xDFFF) stop("unpaired low surrogate")
          j <- j + 4L
        } else if (!byte(j) %in% c('"', "\\", "/", "b", "f", "n", "r", "t")) {
          stop("invalid escape")
        }
      } else if (utf8ToInt(byte(j)) < 32L) stop("control byte in string")
      j <- j + 1L
    }
    stop("unterminated string")
  }
  parse_value <- NULL
  parse_object <- function(i) {
    i <- skip(i + 1L)
    keys <- character()
    if (identical(byte(i), "}")) return(i + 1L)
    repeat {
      start <- i
      i <- string_end(i)
      token <- slice(start, i - 1L)
      key <- jsonlite::fromJSON(token)
      if (key %in% keys) stop(paste0("duplicate object key: ", key))
      keys <- c(keys, key)
      i <- skip(i)
      if (!identical(byte(i), ":")) stop("expected colon")
      i <- parse_value(skip(i + 1L))
      i <- skip(i)
      if (identical(byte(i), "}")) return(i + 1L)
      if (!identical(byte(i), ",")) stop("expected object separator")
      i <- skip(i + 1L)
    }
  }
  parse_array <- function(i) {
    i <- skip(i + 1L)
    if (identical(byte(i), "]")) return(i + 1L)
    repeat {
      i <- parse_value(i)
      i <- skip(i)
      if (identical(byte(i), "]")) return(i + 1L)
      if (!identical(byte(i), ",")) stop("expected array separator")
      i <- skip(i + 1L)
    }
  }
  parse_value <- function(i) {
    ch <- byte(i)
    if (identical(ch, "{")) return(parse_object(i))
    if (identical(ch, "[")) return(parse_array(i))
    if (identical(ch, '"')) return(string_end(i))
    hit <- floor_index(i, scalar_starts)
    if (hit < 1L || scalar_starts[[hit]] != i) stop("expected JSON value")
    scalar_ends[[hit]]
  }
  error <- tryCatch({
    end <- skip(parse_value(skip(1L)))
    if (end != n + 1L) stop("trailing JSON content")
    NULL
  }, error = identity)
  if (!is.null(error)) .wb_operation_pack_v2_error(
    "OPERATION_PACK_MANIFEST_PARSE_INVALID",
    paste0("Operation-pack v2 manifest is not strict JSON: ", conditionMessage(error)),
    phase = "parse")
  invisible(TRUE)
}


.wb_operation_pack_manifest_input_any <- function(manifest) {
  if (is.character(manifest) && length(manifest) == 1L && !is.na(manifest))
    return(.wb_operation_pack_v3_read_manifest(manifest))
  .wb_operation_pack_assert(is.list(manifest), "OPERATION_PACK_MANIFEST_INVALID",
    "manifest must be a parsed JSON object or a path to one.")
  manifest
}

.wb_json_schema_instance_type <- function(x) {
  if (is.null(x)) return("null")
  if (is.logical(x) && length(x) == 1L) return("boolean")
  if ((is.integer(x) || is.numeric(x)) && length(x) == 1L) {
    if (is.finite(x) && identical(as.numeric(x), trunc(as.numeric(x)))) return(c("integer", "number"))
    return("number")
  }
  if (is.character(x) && length(x) == 1L) return("string")
  if (is.list(x)) {
    if (!is.null(names(x)) && (length(x) || length(names(x)))) return("object")
    return(c("array", "object")) # empty JSON arrays/objects are indistinguishable after jsonlite
  }
  "unknown"
}

.wb_json_schema_pointer <- function(root, ref) {
  .wb_operation_pack_assert(startsWith(ref, "#/"), "OPERATION_PACK_MANIFEST_SCHEMA_INVALID",
    paste0("Only local JSON Schema references are supported: ", ref),
    class = "wb_operation_pack_v2_error")
  parts <- strsplit(sub("^#/", "", ref), "/", fixed = FALSE)[[1]]
  parts <- gsub("~1", "/", gsub("~0", "~", parts, fixed = TRUE), fixed = TRUE)
  out <- root
  for (part in parts) {
    if (!is.list(out) || is.null(out[[part]])) return(NULL)
    out <- out[[part]]
  }
  out
}

# Native R validator for the frozen Draft 2020-12 feature subset used by the
# live ABI records and embedded closed parameter-schema profile.
.wb_json_schema_validate_2020 <- function(instance, schema, root = schema, path = "$") {
  fail <- function(message) list(ok = FALSE, path = path, message = message)
  pass <- function() list(ok = TRUE, path = path, message = "")
  if (is.logical(schema) && length(schema) == 1L) return(if (isTRUE(schema)) pass() else fail("false schema"))
  if (!is.list(schema)) return(fail("schema is neither object nor boolean"))
  if (!is.null(schema[["$ref"]])) {
    target <- .wb_json_schema_pointer(root, as.character(schema[["$ref"]])[1])
    if (is.null(target)) return(fail("unresolved local reference"))
    return(.wb_json_schema_validate_2020(instance, target, root, path))
  }
  evaluate <- function(child) .wb_json_schema_validate_2020(instance, child, root, path)
  if (!is.null(schema$allOf)) for (child in schema$allOf) {
    result <- evaluate(child); if (!isTRUE(result$ok)) return(result)
  }
  if (!is.null(schema$anyOf)) {
    results <- lapply(schema$anyOf, evaluate)
    if (!any(vapply(results, `[[`, logical(1), "ok"))) return(fail("no anyOf branch matched"))
  }
  if (!is.null(schema$oneOf)) {
    results <- lapply(schema$oneOf, evaluate)
    if (sum(vapply(results, `[[`, logical(1), "ok")) != 1L) return(fail("oneOf did not match exactly one branch"))
  }
  if (!is.null(schema$not) && isTRUE(evaluate(schema$not)$ok)) return(fail("not schema matched"))
  if (!is.null(schema[["if"]])) {
    branch <- if (isTRUE(evaluate(schema[["if"]])$ok)) schema[["then"]] else schema[["else"]]
    if (!is.null(branch)) { result <- evaluate(branch); if (!isTRUE(result$ok)) return(result) }
  }
  # Thousands of column type choices are plain ASCII strings. Their JSON
  # equality is exactly string equality. Preserve canonical handling for
  # mixed types, attributes, non-ASCII encodings and missing values.
  canonical_equal <- function(a, b) {
    if (is.character(a) && is.character(b) && length(a) == 1L && length(b) == 1L &&
        is.null(attributes(a)) && is.null(attributes(b)) && !is.na(a) && !is.na(b) &&
        !grepl("[^ -~]", a, useBytes = TRUE) && !grepl("[^ -~]", b, useBytes = TRUE))
      return(identical(a, b))
    identical(.wb_operation_pack_canonical_json(a), .wb_operation_pack_canonical_json(b))
  }
  if (!is.null(schema$const) && !canonical_equal(instance, schema$const)) return(fail("const mismatch"))
  if (!is.null(schema$enum) && !any(vapply(schema$enum,
      function(choice) canonical_equal(instance, choice), logical(1)))) return(fail("enum mismatch"))
  if (!is.null(schema$type)) {
    accepted <- as.character(unlist(schema$type, use.names = FALSE))
    if (!length(intersect(.wb_json_schema_instance_type(instance), accepted))) return(fail(paste0("expected type ", paste(accepted, collapse = "|"))))
  }
  types <- .wb_json_schema_instance_type(instance)
  if ("string" %in% types) {
    length_chars <- nchar(instance, type = "chars")
    if (!is.null(schema$minLength) && length_chars < as.integer(schema$minLength)) return(fail("minLength"))
    if (!is.null(schema$maxLength) && length_chars > as.integer(schema$maxLength)) return(fail("maxLength"))
    if (!is.null(schema$pattern)) {
      # JSON Schema uses ECMAScript Unicode escapes; PCRE uses \x{HHHH}.
      # Keep the shared schema bytes and their character semantics unchanged.
      pattern <- gsub("\\\\u([0-9A-Fa-f]{4})", "\\\\x{\\1}", schema$pattern, perl = TRUE)
      if (!grepl(pattern, instance, perl = TRUE)) return(fail("pattern"))
    }
  }
  if ("number" %in% types) {
    value <- as.numeric(instance)
    if (!is.null(schema$minimum) && value < as.numeric(schema$minimum)) return(fail("minimum"))
    if (!is.null(schema$maximum) && value > as.numeric(schema$maximum)) return(fail("maximum"))
    if (!is.null(schema$exclusiveMinimum) && value <= as.numeric(schema$exclusiveMinimum)) return(fail("exclusiveMinimum"))
    if (!is.null(schema$exclusiveMaximum) && value >= as.numeric(schema$exclusiveMaximum)) return(fail("exclusiveMaximum"))
    if (!is.null(schema$multipleOf) && abs(value / as.numeric(schema$multipleOf) - round(value / as.numeric(schema$multipleOf))) > 1e-12) return(fail("multipleOf"))
  }
  object_like <- is.list(instance) && (!is.null(names(instance)) || !length(instance))
  array_like <- is.list(instance) && (is.null(names(instance)) || !length(instance))
  if (object_like && any(c("properties", "required", "additionalProperties", "minProperties", "maxProperties") %in% names(schema))) {
    keys <- names(instance) %||% character()
    if (!is.null(schema$required)) {
      missing <- setdiff(as.character(unlist(schema$required, use.names = FALSE)), keys)
      if (length(missing)) return(fail(paste0("missing required property ", missing[[1]])))
    }
    properties <- schema$properties %||% list()
    for (key in intersect(keys, names(properties))) {
      result <- .wb_json_schema_validate_2020(instance[[key]], properties[[key]], root, paste0(path, "/", key))
      if (!isTRUE(result$ok)) return(result)
    }
    extras <- setdiff(keys, names(properties))
    if (length(extras) && identical(schema$additionalProperties, FALSE)) return(fail(paste0("unknown property ", extras[[1]])))
    if (length(extras) && is.list(schema$additionalProperties)) for (key in extras) {
      result <- .wb_json_schema_validate_2020(instance[[key]], schema$additionalProperties, root, paste0(path, "/", key))
      if (!isTRUE(result$ok)) return(result)
    }
    if (!is.null(schema$minProperties) && length(keys) < as.integer(schema$minProperties)) return(fail("minProperties"))
    if (!is.null(schema$maxProperties) && length(keys) > as.integer(schema$maxProperties)) return(fail("maxProperties"))
  }
  if (array_like && any(c("items", "prefixItems", "minItems", "maxItems", "uniqueItems") %in% names(schema))) {
    if (!is.null(schema$minItems) && length(instance) < as.integer(schema$minItems)) return(fail("minItems"))
    if (!is.null(schema$maxItems) && length(instance) > as.integer(schema$maxItems)) return(fail("maxItems"))
    # Plain ID lists dominate large axis selectors. For printable ASCII
    # strings equality is identical before and after canonical JSON quoting.
    # Fall through for complex schemas, encodings and attributed values.
    item <- schema[["items"]]
    if (length(instance) >= 16L && is.null(attributes(instance)) &&
        !length(schema$prefixItems) && is.list(item) &&
        identical(item$type, "string") &&
        all(names(item) %in% c("type", "minLength", "maxLength")) &&
        all(vapply(instance, function(x) is.character(x) && length(x) == 1L &&
          is.null(attributes(x)) && !is.na(x), logical(1)))) {
      ids <- unlist(instance, use.names = FALSE)
      if (!any(grepl("[^ -~]", ids, useBytes = TRUE))) {
        if (isTRUE(schema$uniqueItems) && anyDuplicated(ids)) return(fail("uniqueItems"))
        size <- nchar(ids, type = "bytes")
        invalid <- rep(FALSE, length(ids))
        if (!is.null(item$minLength)) invalid <- size < as.integer(item$minLength)
        if (!is.null(item$maxLength)) invalid <- invalid | size > as.integer(item$maxLength)
        if (!any(invalid)) return(pass())
        i <- which(invalid)[1L]
        return(.wb_json_schema_validate_2020(instance[[i]], item, root, paste0(path, "/", i - 1L)))
      }
    }
    if (isTRUE(schema$uniqueItems) && anyDuplicated(vapply(instance, .wb_operation_pack_canonical_json, character(1)))) return(fail("uniqueItems"))
    prefix <- schema$prefixItems %||% list()
    if (length(prefix)) for (i in seq_len(min(length(prefix), length(instance)))) {
      result <- .wb_json_schema_validate_2020(instance[[i]], prefix[[i]], root, paste0(path, "/", i - 1L))
      if (!isTRUE(result$ok)) return(result)
    }
    if (!is.null(schema$items)) for (i in seq_along(instance)) {
      if (i <= length(prefix)) next
      result <- .wb_json_schema_validate_2020(instance[[i]], schema$items, root, paste0(path, "/", i - 1L))
      if (!isTRUE(result$ok)) return(result)
    }
  }
  pass()
}


.wb_operation_pack_v2_read_schema <- function(path) {
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}


.wb_operation_pack_v2_catalog_param_type <- function(schema) {
  types <- as.character(unlist(schema$type %||% "list", use.names = FALSE))
  if ("integer" %in% types) return("int")
  if ("number" %in% types) return("dbl")
  if ("boolean" %in% types) return("bool")
  if ("string" %in% types) return(if (is.null(schema$enum)) "string" else "choice")
  if ("array" %in% types && identical(as.character(schema$items$type %||% "")[1], "string")) return("string_vec")
  "list"
}


.wb_operation_pack_v2_content_identity <- function(installed_path) {
  root <- normalizePath(installed_path, winslash = "/", mustWork = TRUE)
  paths <- list.files(root, recursive = TRUE, all.files = TRUE, full.names = TRUE,
    include.dirs = FALSE, no.. = TRUE)
  paths <- sort(normalizePath(paths, winslash = "/", mustWork = TRUE), method = "radix")
  links <- Sys.readlink(paths)
  if (any(nzchar(links))) .wb_operation_pack_v2_error("OPERATION_PACK_DISTRIBUTION_IDENTITY_MISMATCH",
    "Installed v2 pack content may not contain symbolic links.", "authentication")
  rel <- substring(paths, nchar(root) + 2L)
  entries <- lapply(seq_along(paths), function(i) list(
    path = rel[[i]], size = as.numeric(file.info(paths[[i]])$size),
    sha256 = .wb_operation_pack_v2_file_sha256(paths[[i]])))
  value <- list(scheme = "scworkbench.operation_pack.content_manifest.v1", files = entries)
  .wb_operation_pack_v2_id("scworkbench.operation_pack.content.v1", value)
}


.wb_operation_pack_v2_params_to_catalog <- function(schema, public = NULL) {
  properties <- schema$properties %||% list()
  required <- as.character(unlist(schema$required %||% character(), use.names = FALSE))
  lapply(names(properties) %||% character(), function(name) {
    item <- properties[[name]]
    public_index <- if (is.null(public)) NA_integer_ else match(name,
      vapply(public, `[[`, character(1), "name"))
    metadata <- if (is.na(public_index)) NULL else public[[public_index]]
    type <- as.character(metadata$type %||% .wb_operation_pack_v2_catalog_param_type(item))[1]
    # JSON array parameters cross the protocol as lists, while the public R
    # operator boundary should retain ordinary integral-vector ergonomics.
    # This is a catalog projection only; wire validation remains schema-owned.
    if (identical(type, "list") && "array" %in% as.character(unlist(
        item$type %||% character(), use.names = FALSE)) &&
        identical(as.character(item$items$type %||% "")[1], "integer"))
      type <- "int_range"
    out <- list(name = name, type = type, schema = item)
    if (identical(type, "string_vec") &&
        as.numeric(item$minItems %||% 0) == 0) out$allow_empty <- TRUE
    if ("default" %in% names(item)) out["default"] <- list(if (!is.null(item$default) && type %in% c("int", "dbl"))
      as.numeric(item$default) else item$default)
    if (!is.null(out$default) && type %in% c("string_vec", "int_range"))
      out$default <- if (type == "string_vec") as.character(unlist(out$default, use.names = FALSE)) else
        as.integer(unlist(out$default, use.names = FALSE))
    if (!is.null(item$minimum)) out$min <- as.numeric(item$minimum)
    if (!is.null(item$maximum)) out$max <- as.numeric(item$maximum)
    if (!is.null(item$enum)) {
      # A mixed choice such as "auto", TRUE, FALSE must retain its scalar types.
      out$choices <- as.character(unlist(item$enum, use.names = FALSE))
      if (identical(type, "choice") && all(c("boolean", "string") %in% unlist(item$type)) &&
          any(vapply(item$enum, is.logical, logical(1))))
        out$typed_choices <- item$enum
    }
    out$help <- as.character(metadata$help %||% item$description %||% paste0("ABI v2 parameter ", name))[1]
    out$required <- name %in% required
    out
  })
}

.wb_operation_pack_v2_catalog_definition <- function(op) {
    required <- op$inputs[vapply(op$inputs, function(x) isTRUE(x$required), logical(1))]
    optional <- op$inputs[!vapply(op$inputs, function(x) isTRUE(x$required), logical(1))]
    requires <- stats::setNames(lapply(required, `[[`, "kind"), vapply(required, `[[`, character(1), "name"))
    optional_requires <- stats::setNames(lapply(optional, `[[`, "kind"), vapply(optional, `[[`, character(1), "name"))
    ordinary <- Filter(function(x) !identical(as.character(x$category)[1], "core_registry_request"), op$outputs)
    produces <- stats::setNames(lapply(ordinary, `[[`, "kind"), vapply(ordinary, `[[`, character(1), "name"))
    terminals <- vapply(Filter(function(x) as.character(x$category)[1] %in% c("terminal_artifact", "terminal_materialization"),
        ordinary), `[[`, character(1), "name")
    public <- op$public_interface %||% NULL
    public_inputs <- if (is.null(public))
        list()
    else stats::setNames(public$inputs, vapply(public$inputs, `[[`, character(1), "name"))
    public_outputs <- if (is.null(public))
        list()
    else stats::setNames(public$outputs, vapply(public$outputs, `[[`, character(1), "name"))
    inputs <- stats::setNames(lapply(op$inputs, function(x) {
        metadata <- public_inputs[[as.character(x$name)[1]]] %||% list()
        value <- list(required = x$required, kind = x$kind)
        if (!is.null(x$matrix_contract)) value$matrix_contract <- x$matrix_contract
        if (!is.null(x$graph_contract)) value$graph_contract <- x$graph_contract
        if (!is.null(x$table_contract)) value$table_contract <- x$table_contract
        if (!is.null(x$vector_selection)) value$vector_selection <- x$vector_selection
        if (!is.null(x$column_parameters)) value$column_parameters <- x$column_parameters
        if (!is.null(x$table_selection)) value$table_selection <- x$table_selection
        if (!is.null(x$vector_contract)) value$vector_contract <- x$vector_contract
        if (!is.null(metadata$label))
            value$label <- metadata$label
        if (!is.null(metadata$help))
            value$help <- metadata$help
        if (!is.null(x$paired_matrix)) value$paired_matrix <- x$paired_matrix
        if (isTRUE(attr(op,"current_contract")) && !isTRUE(x$required)) {
            value$help <- trimws(paste(value$help %||% "", "Optional. Active session aliases are ignored."))
        }
        value
    }), vapply(op$inputs, `[[`, character(1), "name"))
    interface_produces <- stats::setNames(lapply(ordinary, function(x) {
        metadata <- public_outputs[[as.character(x$name)[1]]]
        value <- list(kind = x$kind, description = metadata$description %||% NULL)
        if (!is.null(metadata$columns))
            value$columns <- stats::setNames(metadata$columns, vapply(metadata$columns, `[[`, "", "name"))
        if (!is.null(x$measurement)) value$measurement <- x$measurement
        if (!is.null(x$vector_role)) value$vector_role <- x$vector_role
        if (!is.null(x$value_kind)) value$value_kind <- x$value_kind
        if (x$kind %in% c("obs_table", "feature_table")) {
            for (field in c("table_type", "entity_kind", "table_semantics"))
                if (!is.null(x[[field]])) value[[field]] <- x[[field]]
        }
        value
    }), vapply(ordinary, `[[`, character(1), "name"))
    definition <- list(name = op$qualified_name, op_name = op$qualified_name, title = op$title, description = op$description,
        intent = public$intent %||% "operation_pack_v2_reference", requires = requires, optional_requires = optional_requires,
        inputs = inputs, params = .wb_operation_pack_v2_params_to_catalog(op$params_schema, public$parameters %||% NULL),
        produces = produces, interface_produces = interface_produces, promotable = terminals, replay_equivalence = op$replay_equivalence[names(produces)],
        coverage = list())
    if (!is.null(op$chunking)) {
        size <- op$params_schema$properties[[as.character(op$chunking$size_parameter)[1]]]
        definition$chunking <- list(chunkable = TRUE, axis = op$chunking$axis, chunk_size_param = op$chunking$size_parameter,
            chunk_size_default = as.integer(size$default), merge = as.list(stats::setNames("row_bind_feature_table", op$chunking$output)),
            status = "implemented_generic")
    }
    definition
}

# Operation-pack ABI v3: consolidated bounded-output, typed-slice, and
# core-attested ancestry contracts. ABI v1/v2 readers remain frozen.


.wb_operation_pack_v3_error <- function(code, message, phase, ...) {
  .wb_operation_pack_abort(code, message, phase = phase, ...,
    class = "wb_operation_pack_v3_error")
}

.wb_operation_pack_v3_read_manifest <- function(path, text = NULL) {
  path <- normalizePath(.wb_operation_pack_scalar(path, "manifest"),
    winslash = "/", mustWork = TRUE)
  if (is.null(text)) text <- readChar(path, nchars = file.info(path)$size, useBytes = TRUE)
  .wb_operation_pack_v2_assert_strict_json(text)
  parsed <- tryCatch(.wb_operation_pack_parse_canonical_json(text),
    error = identity)
  if (inherits(parsed, "error")) .wb_operation_pack_v3_error(
    "OPERATION_PACK_MANIFEST_PARSE_INVALID", conditionMessage(parsed), "parse")
  attr(parsed, "operation_pack_v3_source_path") <- path
  attr(parsed, "operation_pack_v3_source_sha256") <-
    .wb_operation_pack_v2_file_sha256(path)
  parsed
}


.wb_operation_pack_v3_assert_self_identity <- function(value, field,
                                                         code, phase) {
  identity <- value[[field]] %||% list()
  preimage <- value
  preimage[[field]] <- NULL
  .wb_operation_pack_assert(
    identical(as.character(identity$sha256 %||% "")[1],
      .wb_operation_pack_sha256(preimage)), code,
    paste0("ABI v3 self-identity differs at ", field, "."),
    phase = phase, class = "wb_operation_pack_v3_error")
  invisible(TRUE)
}


.wb_operation_pack_v3_param_is <- function(properties, name, type,
                                             nullable = FALSE) {
  schema <- properties[[as.character(name %||% "")[1]]]
  if (is.null(schema)) return(FALSE)
  types <- as.character(unlist(schema$type %||% character(),
    use.names = FALSE))
  type %in% types && (!nullable || "null" %in% types)
}


# ABI7 preserves the selected legacy operation contract and adds only native
# table/space declarations. It uses the existing registry and executor.

# Shared catalog/promotion classification; legacy matrix behavior is unchanged.
.wb_operation_pack_direct_materialization <- function(definition, name, kind) {
  !is.null(definition$current_definition) && kind %in% c("matrix", "space", "space_2d")
}
