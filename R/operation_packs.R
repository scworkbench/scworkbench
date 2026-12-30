# Operation-pack v1 process-local registry and public R author boundary.

.wb_operation_pack_protocol_version <- function() "1"


.wb_operation_pack_registry <- local({
  e <- new.env(parent = emptyenv())
  e$packs <- list()
  e$operations <- list()
  e$registration_context <- NULL
  e
})

.wb_operation_pack_abort <- function(code, message, ..., class = "wb_operation_pack_error") {
  fields <- list(...)
  condition <- structure(
    c(list(message = as.character(message)[1], call = NULL, code = as.character(code)[1]), fields),
    class = c(class, "wb_operation_pack_error", "error", "condition")
  )
  stop(condition)
}

.wb_operation_pack_assert <- function(ok, code, message, ..., class = "wb_operation_pack_validation_error") {
  if (!isTRUE(ok)) .wb_operation_pack_abort(code, message, ..., class = class)
  invisible(TRUE)
}

.wb_operation_pack_scalar <- function(x, label, pattern = NULL) {
  .wb_operation_pack_assert(
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x),
    "OPERATION_PACK_MANIFEST_INVALID", paste0(label, " must be one non-empty string."), field = label
  )
  if (!is.null(pattern)) {
    .wb_operation_pack_assert(
      grepl(pattern, x, perl = TRUE), "OPERATION_PACK_MANIFEST_INVALID",
      paste0(label, " has an invalid value: ", x, "."), field = label
    )
  }
  as.character(x)[1]
}


.wb_operation_pack_canonical_number <- function(token) {
  token <- as.character(token)[1]
  match <- regexec(
    "^(-)?(0|[1-9][0-9]*)(?:[.]([0-9]+))?(?:[eE]([+-]?[0-9]+))?$",
    token, perl = TRUE
  )
  parts <- regmatches(token, match)[[1]]
  .wb_operation_pack_assert(length(parts) == 5L,
    "OPERATION_PACK_CANONICAL_NUMBER_INVALID",
    paste0("Canonical identity received a malformed JSON number: ", token, "."),
    number = token, class = "wb_operation_pack_identity_error")
  negative <- identical(parts[[2]], "-")
  integer <- parts[[3]]
  fraction <- parts[[4]]
  exponent_text <- parts[[5]]
  exponent <- if (nzchar(exponent_text)) suppressWarnings(as.numeric(exponent_text)) else 0
  .wb_operation_pack_assert(is.finite(exponent) && abs(exponent) <= 10000,
    "OPERATION_PACK_CANONICAL_NUMBER_RANGE",
    paste0("Canonical identity number exponent is outside the parsing boundary: ", token, "."),
    number = token, class = "wb_operation_pack_identity_error")

  digits <- paste0(integer, fraction)
  first <- regexpr("[1-9]", digits, perl = TRUE)[1]
  if (identical(first, -1L)) return("0")
  last <- max(gregexpr("[1-9]", digits, perl = TRUE)[[1]])
  significant <- substr(digits, first, last)
  .wb_operation_pack_assert(nchar(significant, type = "bytes") <= 15L,
    "OPERATION_PACK_CANONICAL_NUMBER_PRECISION",
    paste0("Canonical identity numbers may contain at most 15 significant decimal digits: ", token, "."),
    number = token, class = "wb_operation_pack_identity_error")
  adjusted <- exponent + nchar(integer, type = "bytes") - first
  .wb_operation_pack_assert(adjusted >= -307 && adjusted <= 308,
    "OPERATION_PACK_CANONICAL_NUMBER_RANGE",
    paste0("Canonical identity number is outside the adjusted exponent range [-307, 308]: ", token, "."),
    number = token, class = "wb_operation_pack_identity_error")
  coefficient <- if (nchar(significant, type = "bytes") == 1L) significant else {
    paste0(substr(significant, 1L, 1L), ".", substr(significant, 2L, nchar(significant)))
  }
  paste0(if (negative) "-" else "", coefficient, "e", format(adjusted, scientific = FALSE, trim = TRUE))
}

.wb_operation_pack_number_token <- function(x) {
  token <- attr(x, "operation_pack_json_number", exact = TRUE)
  if (!is.null(token)) return(as.character(token)[1])
  .wb_operation_pack_assert(length(x) == 1L && !is.na(x) && is.finite(x),
    "OPERATION_PACK_CANONICAL_NUMBER_INVALID",
    "Canonical identity numbers must be finite scalar values.",
    class = "wb_operation_pack_identity_error")
  if (identical(as.numeric(x), 0)) return("0")
  if (is.integer(x)) return(as.character(x))
  trimws(formatC(as.numeric(x), digits = 15L, format = "g", flag = ""))
}

.wb_operation_pack_canonical_string <- function(x) {
  .wb_operation_pack_assert(length(x) == 1L && !is.na(x),
    "OPERATION_PACK_CANONICAL_STRING_INVALID",
    "Canonical identity strings must be non-missing UTF-8 scalar values.",
    class = "wb_operation_pack_identity_error")
  value <- iconv(as.character(x), from = "", to = "UTF-8", sub = NA_character_)
  .wb_operation_pack_assert(!is.na(value), "OPERATION_PACK_CANONICAL_STRING_INVALID",
    "Canonical identity strings must be valid UTF-8.",
    class = "wb_operation_pack_identity_error")
  # Preserve canonical string bytes with the existing compiled JSON string
  # writer. Validation above retains the established diagnostic precedence;
  # numbers/objects still use their existing canonical owners. In particular,
  # embedded fragment-axis JSON must not dispatch R once per character.
  if (!grepl('["\\\\\\x00-\\x1F]', value, perl = TRUE)) return(paste0('"', value, '"'))
  as.character(jsonlite::toJSON(value, auto_unbox = TRUE))
}

.wb_operation_pack_canonical_string_tokens <- function(ids) {
  # Same canonical array bytes, without one R callback/iconv per ordinary ID.
  # The scalar encoder remains authoritative for escapes and diagnostics.
  if (!is.character(ids) || is.object(ids))
    stop("Canonical string-array encoder requires ordinary character values.", call. = FALSE)
  if (!length(ids)) return(character())
  missing <- is.na(ids)
  utf8 <- iconv(ids, from = "", to = "UTF-8", sub = NA_character_)
  invalid <- which(!missing & is.na(utf8))
  if (length(invalid)) .wb_operation_pack_canonical_string(ids[[invalid[[1L]]]])
  escaped <- !missing & grepl('["\\\\\\x00-\\x1F]', utf8, perl = TRUE)
  tokens <- paste0('"', utf8, '"')
  tokens[missing] <- "null"
  if (any(escaped)) tokens[escaped] <- vapply(utf8[escaped],
    .wb_operation_pack_canonical_string, character(1), USE.NAMES = FALSE)
  tokens
}

.wb_operation_pack_canonical_string_array <- function(ids) {
  if (!is.character(ids) || is.object(ids))
    stop("Canonical string-array encoder requires ordinary character values.", call. = FALSE)
  utf8 <- iconv(ids, from = "", to = "UTF-8", sub = NA_character_)
  invalid <- which(!is.na(ids) & is.na(utf8))
  if (length(invalid)) .wb_operation_pack_canonical_string(ids[[invalid[[1L]]]])
  # Encode the whole ordinary string array in the existing compiled writer.
  # In particular, do not quote/copy a large embedded axis-JSON scalar twice
  # or invoke an R JSON conversion once per fragment. Nulls and array shape
  # retain the existing canonical bytes; no encoded values are retained.
  as.character(jsonlite::toJSON(unname(utf8), auto_unbox = FALSE, na = "null"))
}

# Ordinary homogeneous object rows share an immutable shape, not encoded
# values. Everything is checked nonthrowingly before optimized assembly; the
# caller retains the original encoder and its row-major error precedence.
.wb_operation_pack_canonical_object_rows <- function(value, numeric_tokens) {
  tryCatch({
    if (!is.list(value) || !length(value) || !is.null(attributes(value)) || is.object(value)) return(NULL)
    limit <- getOption("scworkbench.max_dense_materialize_mb",256)*1024^2
    if (!is.numeric(limit) || length(limit)!=1L || !is.finite(limit) || limit<=0) return(NULL)
    limit <- min(32*1024^2,limit)
    state <- new.env(parent=emptyenv());state$keys<-0L;state$nodes<-0L;state$structure<-0
    plain_object <- function(node) is.list(node) && !is.object(node) &&
      !is.null(names(node)) && identical(names(attributes(node)),"names")
    compile <- function(node,depth=1L) {
      if(depth>8L)return(NULL)
      state$nodes<-state$nodes+1L
      if(plain_object(node)) {
        names<-names(node)
        if(anyNA(names)||anyDuplicated(names))return(NULL)
        state$keys<-state$keys+length(names)
        if(state$keys>128L || 32*sum(nchar(names,type="bytes"))>limit)return(NULL)
        keys<-iconv(names,from="",to="UTF-8",sub=NA_character_)
        if(anyNA(keys))return(NULL)
        state$structure<-state$structure+2+max(0,length(keys)-1L)+
          sum(6*nchar(keys,type="bytes")+3)
        children<-lapply(node,function(child)compile(child,depth+1L))
        if(any(vapply(children,is.null,logical(1))))return(NULL)
        return(list(kind="object",names=names,keys=keys,order=order(keys,method="radix"),children=children))
      }
      if(is.null(node))return(list(kind="null"))
      if(!is.null(attributes(node)) || is.object(node) || length(node)!=1L ||
          !typeof(node)%in%c("integer","double","logical","character"))return(NULL)
      kind<-if(is.numeric(node))"numeric" else typeof(node)
      if(kind=="numeric" && !numeric_tokens)return(NULL)
      list(kind=kind,type=typeof(node))
    }
    template<-compile(value[[1L]])
    if(is.null(template)||template$kind!="object")return(NULL)
    # This bounds temporary carriers even for many empty/narrow scalar leaves.
    batch_rows<-min(1000L,max(0,floor((limit-65536)/(256*state$nodes+8*state$structure))))
    if(batch_rows<1L)return(NULL)
    batch_rows<-as.integer(batch_rows)
    inspect <- function(nodes,plan) {
      n<-length(nodes)
      if(plan$kind=="object") {
        if(!all(vapply(nodes,function(node)plain_object(node)&&identical(names(node),plan$names),logical(1))))return(NULL)
        bytes<-rep(0,n)
        for(j in seq_along(plan$children)) {
          child<-inspect(lapply(nodes,`[[`,j),plan$children[[j]])
          if(is.null(child))return(NULL)
          bytes<-bytes+child
        }
        return(bytes)
      }
      if(plan$kind=="null")return(if(all(vapply(nodes,is.null,logical(1))))rep(4,n) else NULL)
      if(!all(vapply(nodes,function(node)is.null(attributes(node))&&!is.object(node)&&length(node)==1L,
          logical(1))))return(NULL)
      types<-vapply(nodes,typeof,character(1))
      # Keep exact ordinary scalar carrier types; do not implicitly broaden
      # eligibility through unlist's integer-to-double coercion.
      if(!all(types==plan$type))return(NULL)
      column<-unlist(nodes,recursive=FALSE,use.names=FALSE)
      if(plan$kind=="numeric") {
        if(!all((is.finite(column)|is.na(column)) &
            (is.na(column)|column==0|abs(column)>=1e-307)))return(NULL)
        return(rep(32,n))
      }
      if(plan$kind=="logical")return(rep(5,n))
      # Admit conversion before iconv; UTF8 can use at most four bytes per
      # original byte. The later ledger uses actual converted UTF8 lengths.
      if(32*sum(nchar(column,type="bytes"),na.rm=TRUE)+256*state$nodes*n>limit)return(NULL)
      converted<-iconv(column,from="",to="UTF-8",sub=NA_character_)
      if(any(!is.na(column)&is.na(converted)))return(NULL)
      ifelse(is.na(converted),4,6*nchar(converted,type="bytes")+2)
    }
    starts<-seq.int(1L,length(value),by=batch_rows)
    # ALL rows, including late invalid leaves, are eligible before any fast
    # framing. A fallback therefore preserves the old first error exactly.
    for(start in starts) {
      selected<-seq.int(start,min(length(value),start+batch_rows-1L))
      bytes<-inspect(value[selected],template)
      if(is.null(bytes)||65536+256*state$nodes*length(selected)+
          8*sum(bytes+state$structure)>limit)return(NULL)
    }
    prefixes<-function(plan) {
      if(plan$kind=="object") {
        plan$prefixes<-vapply(plan$order,function(j)paste0(
          .wb_operation_pack_canonical_string(plan$keys[[j]]),":"),character(1))
        plan$children<-lapply(plan$children,prefixes)
      }
      plan
    }
    template<-prefixes(template)
    emit <- function(nodes,plan) {
      n<-length(nodes)
      if(plan$kind=="object") {
        rows<-rep("{",n)
        for(k in seq_along(plan$order)) {
          j<-plan$order[[k]]
          tokens<-emit(lapply(nodes,`[[`,j),plan$children[[j]])
          rows<-paste0(rows,if(k==1L)"" else ",",plan$prefixes[[k]],tokens)
        }
        return(paste0(rows,"}"))
      }
      if(plan$kind=="null")return(rep("null",n))
      column<-unlist(nodes,recursive=FALSE,use.names=FALSE)
      if(plan$kind=="character")return(.wb_operation_pack_canonical_string_tokens(column))
      if(plan$kind=="logical")return(ifelse(is.na(column),"null",ifelse(column,"true","false")))
      tokens<-.Call(C_scwb_canonical_numeric_tokens,column)
      if(is.null(tokens))stop("Numeric object-row eligibility changed.")
      tokens
    }
    batches<-vapply(starts,function(start) {
      selected<-seq.int(start,min(length(value),start+batch_rows-1L))
      paste(emit(value[selected],template),collapse=",")
    },character(1))
    paste0("[",paste(batches,collapse=","),"]")
  },error=function(e)NULL)
}


.wb_operation_pack_canonical_json <- function(x) {
  # A single invocation-local last-name plan. Never reuse encoded values;
  # nested objects can replace this plan and merely cause a later cache miss.
  last_key_plan <- NULL
  fast_numeric <- exists("C_scwb_canonical_numeric", inherits = TRUE) &&
    identical(getOption("OutDec", "."), ".") &&
    identical(Sys.localeconv()[["decimal_point"]], ".")
  fast_numeric_tokens <- fast_numeric &&
    exists("C_scwb_canonical_numeric_tokens", inherits = TRUE)
  fast_numeric_array <- fast_numeric &&
    exists("C_scwb_canonical_numeric_array", inherits = TRUE)
  encode <- function(value) {
    if (is.null(value)) return("null")
    if (is.factor(value)) value <- as.character(value)
    if (is.data.frame(value)) {
      # Ordinary table rows share one key shape. Assemble the SAME canonical
      # row objects in bounded token batches, not one recursively built R list
      # per row. Questionable inputs fall back before emitting anything, so the
      # original row-major typed diagnostics retain precedence.
      plain <- identical(class(value), "data.frame") && nrow(value) > 0L &&
        ncol(value) > 0L && !anyNA(names(value)) && !anyDuplicated(names(value)) &&
        all(vapply(value, function(column) is.null(attributes(column)) &&
          typeof(column) %in% c("integer", "double", "logical", "character"), logical(1)))
      keys <- NULL
      if (plain) {
        keys <- tryCatch(iconv(names(value), from = "", to = "UTF-8",
          sub = NA_character_), error = function(e) NULL)
        plain <- !is.null(keys) && !anyNA(keys) && all(vapply(value,
          function(column) {
            if (is.numeric(column)) return(all((is.finite(column) | is.na(column)) &
              (is.na(column) | column == 0 | abs(column) >= 1e-307)))
            if (!is.character(column)) return(TRUE)
            converted <- tryCatch(iconv(column, from = "", to = "UTF-8",
              sub = NA_character_), error = function(e) NULL)
            !is.null(converted) && !any(!is.na(column) & is.na(converted))
          }, logical(1)))
      }
      if (plain) {
        ord <- order(keys, method = "radix")
        prefixes <- vapply(ord, function(i)
          paste0(.wb_operation_pack_canonical_string(keys[[i]]), ":"), character(1))
        batches <- vapply(seq.int(1L, nrow(value), by = 1000L), function(start) {
          selected <- seq.int(start, min(nrow(value), start + 999L))
          rows <- rep("", length(selected))
          for (j in seq_along(ord)) {
            column <- value[[ord[[j]]]][selected]
            tokens <- if (is.character(column)) {
              .wb_operation_pack_canonical_string_tokens(column)
            } else {
              batch <- if (fast_numeric_tokens && is.numeric(column))
                .Call(C_scwb_canonical_numeric_tokens, column) else NULL
              if (!is.null(batch)) batch else
                vapply(seq_along(column), function(i) encode(column[[i]]), character(1))
            }
            rows <- paste0(rows, if (j == 1L) "" else ",", prefixes[[j]], tokens)
          }
          paste(paste0("{", rows, "}"), collapse = ",")
        }, character(1))
        return(paste0("[", paste(batches, collapse = ","), "]"))
      }
      value <- lapply(seq_len(nrow(value)), function(i) as.list(value[i, , drop = FALSE]))
    }
    if (is.atomic(value) && length(value) != 1L) {
      if (is.character(value) && is.null(attributes(value)))
        return(.wb_operation_pack_canonical_string_array(value))
      if (fast_numeric_array) {
        array <- .Call(C_scwb_canonical_numeric_array, value, FALSE)
        if (!is.null(array)) return(array)
        if (length(value) > 1L &&
            exists("C_scwb_canonical_numeric_partitionable", inherits = TRUE) &&
            isTRUE(.Call(C_scwb_canonical_numeric_partitionable, value))) {
          # The same flat column-major bytes, with bounded ordinary slices;
          # never unclass/coerce an entire numeric carrier or force ALTREP.
          # Unsupported late values discard ALL private text and retain the
          # original scalar fallback and its first diagnostic below.
          parts <- vector("list", ceiling(length(value) / 65536))
          admitted <- TRUE
          for (part in seq_along(parts)) {
            start <- (as.double(part) - 1) * 65536 + 1
            block <- unname(value[seq.int(start, min(length(value), start + 65535))])
            text <- .Call(C_scwb_canonical_numeric_array, block, FALSE)
            if (is.null(text)) { admitted <- FALSE; break }
            parts[[part]] <- substr(text, 2L, nchar(text, type = "bytes") - 1L)
          }
          if (admitted) return(paste0("[", paste(parts, collapse = ","), "]"))
        }
      }
      if (fast_numeric_tokens) {
        batch <- .Call(C_scwb_canonical_numeric_tokens, value)
        if (!is.null(batch)) return(paste0("[",paste(batch,collapse=","),"]"))
      }
      return(paste0("[", paste(vapply(seq_along(value), function(i) encode(value[[i]]), character(1)), collapse = ","), "]"))
    }
    if (is.atomic(value) && length(value) == 1L && is.na(value)) return("null")
    if (is.list(value)) {
      nms <- names(value)
      if (is.null(nms)) {
        if (fast_numeric_array) {
          array <- .Call(C_scwb_canonical_numeric_array, value, FALSE)
          if (!is.null(array)) return(array)
        }
        if (fast_numeric_tokens) {
          batch <- .Call(C_scwb_canonical_numeric_tokens, value)
          if (!is.null(batch)) return(paste0("[",paste(batch,collapse=","),"]"))
        }
        if (length(value) && all(vapply(value, function(item)
            is.character(item) && length(item) == 1L &&
              is.null(attributes(item)), logical(1))))
          return(.wb_operation_pack_canonical_string_array(
            vapply(value, identity, character(1), USE.NAMES = FALSE)))
        rows <- .wb_operation_pack_canonical_object_rows(value,fast_numeric_tokens)
        if(!is.null(rows))return(rows)
        return(paste0("[", paste(vapply(value, encode, character(1)), collapse = ","), "]"))
      }
      encoding <- Encoding(nms)
      locale <- Sys.getlocale("LC_CTYPE")
      plan <- last_key_plan
      if (is.null(plan) || !identical(plan$names, nms) ||
          !identical(plan$encoding, encoding) || !identical(plan$locale, locale)) {
        .wb_operation_pack_assert(!anyNA(nms) && !anyDuplicated(nms),
          "OPERATION_PACK_CANONICAL_OBJECT_INVALID",
          "Canonical identity objects require unique UTF-8 keys.",
          class = "wb_operation_pack_identity_error")
        keys <- iconv(nms, from = "", to = "UTF-8", sub = NA_character_)
        .wb_operation_pack_assert(!anyNA(keys),
          "OPERATION_PACK_CANONICAL_STRING_INVALID",
          "Canonical identity object keys must be valid UTF-8.",
          class = "wb_operation_pack_identity_error")
        ord <- order(keys, method = "radix")
        plan <- list(names = nms, encoding = encoding, locale = locale,
          order = ord, prefixes = vapply(ord, function(i)
            paste0(.wb_operation_pack_canonical_string(keys[[i]]), ":"),
            character(1)))
        last_key_plan <<- plan
      }
      fields <- vapply(seq_along(plan$order), function(i)
        paste0(plan$prefixes[[i]], encode(value[[plan$order[[i]]]])), character(1))
      return(paste0("{", paste(fields, collapse = ","), "}"))
    }
    if (is.logical(value)) {
      .wb_operation_pack_assert(length(value) == 1L && !is.na(value),
        "OPERATION_PACK_CANONICAL_VALUE_INVALID", "Canonical identity booleans must be scalar and non-missing.",
        class = "wb_operation_pack_identity_error")
      return(if (isTRUE(value)) "true" else "false")
    }
    if (is.integer(value) || is.numeric(value)) {
      if (fast_numeric && !is.object(value) &&
          is.null(attr(value, "operation_pack_json_number", exact = TRUE))) {
        encoded <- .Call(C_scwb_canonical_numeric, value)
        if (!is.null(encoded)) return(encoded)
      }
      return(.wb_operation_pack_canonical_number(.wb_operation_pack_number_token(value)))
    }
    if (is.character(value) && length(value) == 1L) return(.wb_operation_pack_canonical_string(value))
    .wb_operation_pack_abort("OPERATION_PACK_CANONICAL_VALUE_INVALID",
      paste0("Unsupported canonical identity value type: ", paste(class(value), collapse = "/"), "."),
      class = "wb_operation_pack_identity_error")
  }
  enc2utf8(encode(x))
}

.wb_operation_pack_sha256 <- function(x) {
  .wb_require_pkg("digest", "operation-pack canonical identity")
  digest::digest(.wb_operation_pack_canonical_json(x), algo = "sha256", serialize = FALSE)
}

# The operation/semantic catalogs predate the cross-language pack identity
# scheme and retain their accepted v1 serializer. Pack identities embedded in
# those catalogs still carry their new explicit scheme and digests.
.wb_operation_catalog_canonicalize_v1 <- function(x) {
  if (is.factor(x)) return(as.character(x))
  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), function(i) {
      .wb_operation_catalog_canonicalize_v1(as.list(x[i, , drop = FALSE]))
    }))
  }
  if (is.list(x)) {
    out <- lapply(x, .wb_operation_catalog_canonicalize_v1)
    nms <- names(x)
    if (!is.null(nms)) {
      ord <- order(nms, method = "radix")
      out <- out[ord]
      names(out) <- nms[ord]
    }
    return(out)
  }
  if (is.integer(x) || is.logical(x) || is.character(x)) return(x)
  if (is.numeric(x)) return(as.numeric(x))
  x
}

.wb_operation_catalog_sha256_v1 <- function(x) {
  .wb_require_pkg("jsonlite", "operation catalog identity")
  .wb_require_pkg("digest", "operation catalog identity")
  bytes <- as.character(jsonlite::toJSON(
    .wb_operation_catalog_canonicalize_v1(x), auto_unbox = TRUE, null = "null",
    na = "null", digits = NA, pretty = FALSE
  ))
  digest::digest(bytes, algo = "sha256", serialize = FALSE)
}

.wb_operation_pack_manifest_path <- function(package, lib.loc = NULL) {
  package <- .wb_operation_pack_scalar(package, "package", "^[A-Za-z][A-Za-z0-9.]*$")
  path <- system.file("scworkbench", "operation-pack.json", package = package, lib.loc = lib.loc)
  .wb_operation_pack_assert(nzchar(path) && file.exists(path), "OPERATION_PACK_MANIFEST_NOT_FOUND",
    paste0("Installed package '", package, "' has no inst/scworkbench/operation-pack.json manifest."),
    package = package)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

.wb_operation_pack_json_number_tokens <- function(text) {
  # Called after JSON parsing. Skip complete quoted tokens in compiled PCRE,
  # preserving original numeric lexemes without a per-byte R masking loop.
  # Possessive runs avoid recursive matching per character of large strings.
  pattern <- paste0('"(?:[^"\\\\]++|\\\\.)*+"(*SKIP)(*F)|',
    "-?(?:0|[1-9][0-9]*)(?:[.][0-9]+)?(?:[eE][+-]?[0-9]+)?")
  unname(regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1L]])
}

.wb_operation_pack_decorate_numbers <- function(value, tokens) {
  index <- 0L
  decorate <- function(x) {
    if (is.list(x)) return(lapply(x, decorate))
    if (is.integer(x) || is.numeric(x)) {
      index <<- index + 1L
      .wb_operation_pack_assert(index <= length(tokens),
        "OPERATION_PACK_MANIFEST_INVALID",
        "Operation-pack JSON numeric token accounting failed.",
        class = "wb_operation_pack_validation_error")
      canonical <- .wb_operation_pack_canonical_number(tokens[[index]])
      attr(x, "operation_pack_json_number") <- tokens[[index]]
      attr(x, "operation_pack_canonical_number") <- canonical
    }
    x
  }
  out <- decorate(value)
  .wb_operation_pack_assert(index == length(tokens),
    "OPERATION_PACK_MANIFEST_INVALID",
    "Operation-pack JSON numeric token accounting failed.",
    class = "wb_operation_pack_validation_error")
  out
}

.wb_operation_pack_parse_canonical_json <- function(text) {
  .wb_require_pkg("jsonlite", "operation-pack manifest")
  parsed <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = identity)
  .wb_operation_pack_assert(!inherits(parsed, "error"),
    "OPERATION_PACK_MANIFEST_INVALID",
    paste0("Operation-pack input is not valid JSON: ",
           if (inherits(parsed, "error")) conditionMessage(parsed) else "unknown parse failure"),
    class = "wb_operation_pack_validation_error")
  .wb_operation_pack_decorate_numbers(
    parsed, .wb_operation_pack_json_number_tokens(text))
}


.wb_operation_pack_reserved_namespaces <- function() {
  c("scworkbench", "core", "wb", "internal", "base", "stats", "utils",
    "methods", "graphics", "grDevices", "datasets")
}

.wb_operation_pack_version_satisfies <- function(version, requirement) {
  version <- as.character(version)[1]
  requirement <- trimws(as.character(requirement)[1])
  clauses <- strsplit(requirement, "[[:space:],]+", perl = TRUE)[[1]]
  clauses <- clauses[nzchar(clauses)]
  if (!length(clauses)) return(FALSE)
  all(vapply(clauses, function(clause) {
    m <- regexec("^(>=|<=|==|=|>|<)([0-9]+(?:[.][0-9A-Za-z-]+)*)$", clause, perl = TRUE)
    hit <- regmatches(clause, m)[[1]]
    if (length(hit) != 3L) return(FALSE)
    cmp <- utils::compareVersion(version, hit[3])
    switch(hit[2], ">=" = cmp >= 0L, "<=" = cmp <= 0L, ">" = cmp > 0L,
           "<" = cmp < 0L, "=" = cmp == 0L, "==" = cmp == 0L, FALSE)
  }, logical(1)))
}


.wb_operation_pack_distribution_key <- function(identity) {
  paste(as.character(identity$backend %||% "")[[1L]], as.character(identity$package$name %||% "")[[1L]], sep = ":")
}

#' Structurally Validate an Operation-Pack Manifest
#'
#' Validate the current R declaration without loading package code or activating
#' operations. Installed identity authentication occurs at explicit load.
#' @param manifest Parsed current manifest list or JSON path.
#' @return Non-activating structural report with the normalized manifest.
#' @export
wb_operation_pack_manifest_validate <- function(manifest) {
  input <- .wb_operation_pack_manifest_input_any(manifest)
  value <- .wb_pack_normalize(input)
  list(ok = TRUE, activated = FALSE, manifest = value)
}

#' Explicitly Activate an Operation Pack From Its Manifest
#'
#' Authenticate the current declaration against its explicitly named installed R
#' package and activate its operations through [wb_operation_pack_load()].
#' @param manifest Parsed current manifest list or JSON path.
#' @param lib.loc Optional R library location.
#' @return The activated pack inspection record invisibly.
#' @export
wb_operation_pack_activate <- function(manifest, lib.loc = NULL) {
  input <- .wb_operation_pack_manifest_input_any(manifest)
  .wb_pack_normalize(input)
  registration <- .wb_pack_invoke(input$package$name, lib.loc)
  .wb_operation_pack_assert(identical(.wb_operation_pack_canonical_json(input),
    .wb_operation_pack_canonical_json(registration$manifest)),
    "OPERATION_PACK_MANIFEST_IDENTITY_MISMATCH", "Activation differs from the installed declaration.")
  .wb_operation_pack_publish(registration)
}

#' Register an R Operation-Pack Definition
#'
#' This is the public pack-author boundary called by a package's exported
#' manifest entry point. It validates and returns a registration object; it
#' does not activate operations by itself. Users activate an installed package
#' explicitly with [wb_operation_pack_load()]. Pack code is trusted executable
#' R code, not a host sandbox.
#'
#' @param manifest Path to the installed canonical `operation-pack.json`.
#' @param operations Named list of runner functions. Names must exactly match
#'   the fully qualified operation names declared by the manifest. Every runner
#'   has formals `readers, writers, params, context`, consumes issued readers,
#'   and publishes every declared output through issued writers.
#' @param plot_notes Optional display guidance keyed by existing plot type.
#'   Each record supplies title, description, use_when and compatible_refs as
#'   character vectors. Only a unique active provider supplies guidance.
#' @return A validated `wb_operation_pack_registration` object.
#' @export
wb_operation_pack_register <- function(manifest, operations, plot_notes = NULL) {
  context <- .wb_operation_pack_registry$registration_context
  .wb_operation_pack_assert(is.environment(context) && isTRUE(context$current),
    "OPERATION_PACK_REGISTRATION_CONTEXT_REQUIRED",
    "Register through the installed current entry point using wb_operation_pack_validate() or wb_operation_pack_load().")
  path <- normalizePath(.wb_operation_pack_scalar(manifest, "manifest"), winslash = "/", mustWork = TRUE)
  .wb_operation_pack_assert(identical(path, context$manifest_path), "OPERATION_PACK_MANIFEST_IDENTITY_MISMATCH",
    "Entry point attempted to register a manifest other than the installed manifest.")
  validated <- .wb_pack_declaration(path, context$package, context$package_description,
                                     context$declaration)$manifest
  registration <- .wb_pack_registration(validated, operations, context)
  .wb_operation_pack_assert(is.null(context$result), "OPERATION_PACK_ENTRY_POINT_INVALID",
    "Operation-pack entry point called wb_operation_pack_register() more than once.")
  if (!is.null(plot_notes)) {
    fields <- c("title", "description", "use_when", "compatible_refs")
    .wb_operation_pack_assert(is.list(plot_notes) && !is.null(names(plot_notes)) &&
      !anyDuplicated(names(plot_notes)) && all(names(plot_notes) %in% names(.wb_plot_contracts())) &&
      all(vapply(plot_notes, function(x) is.list(x) && identical(sort(names(x)), sort(fields)) &&
        length(x$title) == 1L && length(x$description) == 1L &&
        all(vapply(x, function(y) is.character(y) && !anyNA(y) && all(nzchar(y)), logical(1))),
        logical(1))), "OPERATION_PACK_PLOT_NOTES_INVALID", "Invalid plot guidance.")
    registration$plot_notes <- plot_notes
  }
  context$result <- registration
  registration
}


#' Validate an Installed R Operation Pack Without Activating It
#'
#' By default validation is read-only with respect to bundles and the process-local
#' operation registry, but it loads and executes the package's declared entry
#' point. Treat it as an explicit trust decision. Passing conformance means the
#' pack matches engine contracts; it is not scientific validation of a method.
#'
#' @param package Installed R package name.
#' @param lib.loc Optional R library location.
#' @param manifest_only Preview the installed declaration and method records
#'   without loading or running the pack. This does not authenticate the runner.
#' @return With manifest_only, a list of namespace, package, declared interfaces and input contracts for preflight.
#'   Otherwise a machine-readable conformance report containing canonical pack,
#'   manifest, and operation-definition identities.
#' @export
wb_operation_pack_validate <- function(package, lib.loc = NULL, manifest_only = FALSE) {
  if (!identical(manifest_only, FALSE)) {
    stopifnot(identical(manifest_only, TRUE))
    path <- .wb_operation_pack_manifest_path(package, lib.loc)
    desc <- as.list(read.dcf(file.path(dirname(dirname(path)), "DESCRIPTION"))[1, ])
    manifest <- .wb_pack_normalize(.wb_operation_pack_v3_read_manifest(path), package, desc)
    methods <- .wb_pack_methods(dirname(dirname(path)), manifest)
    defs <- .wb_pack_definitions(manifest, methods)
    names(defs) <- vapply(manifest$operations, `[[`, "", "qualified_name")
    interfaces <- .wb_interfaces_from_catalog(defs, defs, function(id) defs[[id]])
    return(list(namespace = manifest$namespace, package = package,
      interfaces = lapply(interfaces, .wb_complete_interface),
      contracts = lapply(defs, `[[`, "current_definition")))
  }
  registration <- .wb_pack_invoke(package, lib.loc)
  structure(list(ok = TRUE, activated = FALSE, identity = registration$identity,
    operations = names(registration$definitions)), class = c("wb_operation_pack_conformance", "list"))
}

.wb_operation_pack_runner <- function(op_name, runner) {
  force(op_name); force(runner)
  function(bundle, resolved, effective_cells, inputs, ...) {
    rec <- .wb_operation_pack_registry$operations[[op_name]]
    .wb_operation_pack_assert(!is.null(rec), "OPERATION_PACK_REQUIRED",
      paste0("Operation pack required for '", op_name, "' is not loaded."), operation = op_name,
      class = "wb_operation_pack_unavailable")
    rec$execution_depth <- as.integer(rec$execution_depth %||% 0L) + 1L
    .wb_operation_pack_registry$operations[[op_name]] <- rec
    on.exit({
      current <- .wb_operation_pack_registry$operations[[op_name]]
      if (!is.null(current)) {
        current$execution_depth <- max(0L, as.integer(current$execution_depth %||% 1L) - 1L)
        current$used <- TRUE
        .wb_operation_pack_registry$operations[[op_name]] <- current
        pack <- .wb_operation_pack_registry$packs[[current$namespace]]
        if (!is.null(pack)) {
          pack$used <- TRUE
          .wb_operation_pack_registry$packs[[current$namespace]] <- pack
        }
      }
    }, add = TRUE)
    runner(bundle = bundle, resolved = resolved, effective_cells = effective_cells, inputs = inputs, ...)
  }
}

.wb_operation_pack_publish <- function(registration) {
    identity <- registration$identity
    namespace <- identity$namespace
    op_names <- names(identity$operation_definition_sha256)
    core_names <- names(.wb_op_catalog())
    existing <- .wb_operation_pack_registry$packs[[namespace]]
    if (!is.null(existing) && identical(as.character(existing$identity$pack_identity$sha256 %||% existing$identity$pack_sha256)[1],
        as.character(identity$pack_identity$sha256 %||% identity$pack_sha256)[1])) {
        return(invisible(wb_operation_pack_inspect(namespace)))
    }
    .wb_operation_pack_assert(!namespace %in% names(.wb_operation_pack_registry$packs), "OPERATION_PACK_NAMESPACE_DUPLICATE",
        paste0("Operation-pack namespace '", namespace, "' is already loaded."), namespace = namespace)
    loaded_packages <- vapply(.wb_operation_pack_registry$packs, function(x) .wb_operation_pack_distribution_key(x$identity),
        character(1))
    .wb_operation_pack_assert(!.wb_operation_pack_distribution_key(identity) %in% loaded_packages, "OPERATION_PACK_PACKAGE_DUPLICATE",
        paste0("Operation-pack package '", identity$package$name, "' is already loaded."), package = identity$package$name)
    .wb_operation_pack_assert(!length(intersect(op_names, core_names)), "OPERATION_PACK_CORE_SHADOW", "Operation pack attempts to shadow a core operation.")
    .wb_operation_pack_assert(!length(intersect(op_names, names(.wb_operation_pack_registry$operations))), "OPERATION_PACK_OPERATION_DUPLICATE",
        "Operation pack duplicates an already loaded operation.")
    operations <- list()
    definitions <- registration$definitions
    for (op_name in sort(op_names, method = "radix")) {
        definition <- definitions[[op_name]]
        definition$runner <- .wb_operation_pack_runner(op_name, .wb_pack_runner(op_name))
        definition$source_pack <- identity
        operations[[op_name]] <- list(namespace = namespace, definition = definition, execution_depth = 0L, used = FALSE)
    }
    pack <- list(identity = identity, manifest = registration$manifest, runtime_attestation = registration$runtime_attestation,
        registration = registration, operation_names = sort(op_names, method = "radix"), used = FALSE)
    preimage_packs <- .wb_operation_pack_registry$packs
    preimage_operations <- .wb_operation_pack_registry$operations
    published <- FALSE
    on.exit(if (!published) {
        .wb_operation_pack_registry$packs <- preimage_packs
        .wb_operation_pack_registry$operations <- preimage_operations
    }, add = TRUE)
    tryCatch({
        .wb_operation_pack_v2_fault("catalog_before_pack", namespace = namespace)
        .wb_operation_pack_registry$packs[[namespace]] <- pack
        .wb_operation_pack_v2_fault("catalog_pack_installed", namespace = namespace)
        for (op_name in names(operations)) {
            .wb_operation_pack_registry$operations[[op_name]] <- operations[[op_name]]
            .wb_operation_pack_v2_fault("catalog_operation_installed", namespace = namespace, operation = op_name)
        }
        .wb_operation_pack_v2_fault("catalog_before_commit", namespace = namespace)
    }, error = function(error) {
        .wb_operation_pack_registry$packs <- preimage_packs
        .wb_operation_pack_registry$operations <- preimage_operations
        if (inherits(error, "wb_operation_pack_error"))
            stop(error)
        .wb_operation_pack_v2_error("OPERATION_PACK_CATALOG_PUBLICATION_FAILED", paste0("Atomic operation-pack catalog publication failed: ",
            conditionMessage(error)), "catalog_publication")
    })
    published <- TRUE
    invisible(wb_operation_pack_inspect(namespace))
}

#' Explicitly Load and Activate an Installed R Operation Pack
#'
#' Installing a package is inert. This function is the explicit process-local
#' trust and activation boundary; no installed-package scan is performed.
#'
#' @param package Installed R package name.
#' @param lib.loc Optional R library location.
#' @return The inspected activated pack record, invisibly.
#' @export
wb_operation_pack_load <- function(package, lib.loc = NULL) {
  registration <- .wb_pack_invoke(package, lib.loc = lib.loc)
  .wb_operation_pack_publish(registration)
}

#' List Explicitly Loaded Operation Packs
#'
#' @return A data frame with process-local pack identities and usage state.
#' @export
wb_operation_packs <- function() {
  packs <- .wb_operation_pack_registry$packs
  if (!length(packs)) return(data.frame(
    namespace = character(), package = character(), version = character(), backend = character(),
    manifest_sha256 = character(), pack_sha256 = character(), operation_count = integer(), used = logical(),
    stringsAsFactors = FALSE))
  namespaces <- sort(names(packs), method = "radix")
  do.call(rbind, lapply(namespaces, function(namespace) {
    x <- packs[[namespace]]
    data.frame(namespace = namespace, package = x$identity$package$name,
      version = x$identity$package$version, backend = x$identity$backend,
      manifest_sha256 = x$identity$manifest_sha256, pack_sha256 = x$identity$pack_sha256,
      operation_count = length(x$operation_names), used = isTRUE(x$used), stringsAsFactors = FALSE)
  }))
}

#' Inspect One Loaded Operation Pack
#'
#' @param pack Loaded namespace or package name.
#' @return A JSON-friendly record containing exact identity, canonical manifest,
#'   operation definitions, runtime attestation, and usage state. Runner
#'   functions are deliberately omitted.
#' @export
wb_operation_pack_inspect <- function(pack) {
  key <- .wb_operation_pack_scalar(pack, "pack")
  packs <- .wb_operation_pack_registry$packs
  if (!key %in% names(packs)) {
    hits <- names(packs)[vapply(packs, function(x) identical(x$identity$package$name, key), logical(1))]
    .wb_operation_pack_assert(length(hits) == 1L, "OPERATION_PACK_NOT_LOADED",
                              paste0("Operation pack '", key, "' is not loaded."), pack = key,
                              class = "wb_operation_pack_unavailable")
    key <- hits[[1]]
  }
  x <- packs[[key]]
  definitions <- stats::setNames(x$manifest$operations, vapply(x$manifest$operations, function(z) z$name, character(1)))
  structure(list(contract = x$manifest$schema_version,
    identity = x$identity, manifest = x$manifest, operations = definitions,
    runtime_attestation = x$runtime_attestation, used = isTRUE(x$used)),
    class = c("wb_operation_pack", "list"))
}

#' Safely Unload a Process-Local Operation Pack
#'
#' A pack can be unloaded only before any contributed operation has executed in
#' the process. This conservative rule ensures no ephemeral or durable staged
#' session can lose the contract needed for promotion. Package namespaces may
#' remain loaded by R; only scworkbench activation is removed.
#'
#' @param pack Loaded namespace or package name.
#' @return Invisibly `TRUE` on success.
#' @export
wb_operation_pack_unload <- function(pack) {
  inspected <- wb_operation_pack_inspect(pack)
  namespace <- inspected$identity$namespace
  current <- .wb_operation_pack_registry$packs[[namespace]]
  active <- any(vapply(current$operation_names, function(op) {
    x <- .wb_operation_pack_registry$operations[[op]]
    as.integer(x$execution_depth %||% 0L) > 0L
  }, logical(1)))
  .wb_operation_pack_assert(!active && !isTRUE(current$used), "OPERATION_PACK_IN_USE",
    paste0("Operation pack '", namespace, "' cannot be unloaded after execution because active or staged session state may depend on it."),
    namespace = namespace, class = "wb_operation_pack_in_use")
  for (op in current$operation_names) .wb_operation_pack_registry$operations[[op]] <- NULL
  .wb_operation_pack_registry$packs[[namespace]] <- NULL
  invisible(TRUE)
}

.wb_operation_pack_definitions <- function() {
  records <- .wb_operation_pack_registry$operations
  if (!length(records)) return(list())
  names_sorted <- sort(names(records), method = "radix")
  stats::setNames(lapply(names_sorted, function(name) records[[name]]$definition), names_sorted)
}

.wb_operation_catalog <- function() {
  core <- .wb_op_catalog()
  external <- .wb_operation_pack_definitions()
  if (!length(external)) return(core)
  c(core, external)
}

.wb_operation_pack_identity_for_op <- function(op_name) {
  rec <- .wb_operation_pack_registry$operations[[as.character(op_name)[1]]]
  if (is.null(rec)) return(NULL)
  rec$definition$source_pack %||% NULL
}

#' Canonical Identity of the Runtime Operation Catalog
#'
#' The identity covers core operation interfaces plus explicitly loaded pack
#' identities and is independent of pack load order and process identifiers.
#'
#' @return A list containing the identity scheme, SHA-256, core operation count,
#'   and sorted loaded pack identities.
#' @export
wb_operation_catalog_identity <- function() {
  catalog <- .wb_operation_catalog()
  definitions <- lapply(names(catalog), function(name) {
    x <- catalog[[name]]
    list(op_name = name, title = x$title %||% "", description = x$description %||% "",
      intent = x$intent %||% character(), requires = x$requires %||% list(),
      optional_requires = x$optional_requires %||% list(), inputs = x$inputs %||% list(),
      params = x$params %||% list(), produces = x$produces %||% list(),
      promotable = x$promotable %||% character(), replay_equivalence = x$replay_equivalence %||% list(),
      source_pack = x$source_pack %||% NULL)
  })
  names(definitions) <- names(catalog)
  packs <- .wb_operation_pack_registry$packs
  pack_names <- if (length(packs)) sort(names(packs), method = "radix") else character(0)
  pack_ids <- lapply(pack_names, function(namespace) packs[[namespace]]$identity)
  names(pack_ids) <- pack_names
  payload <- list(protocol_version = .wb_operation_pack_protocol_version(),
                  definitions = definitions, loaded_packs = pack_ids)
  list(scheme = "scworkbench-operation-catalog-v1",
       sha256 = .wb_operation_catalog_sha256_v1(payload),
       core_operation_count = length(.wb_op_catalog()), loaded_packs = pack_ids)
}
