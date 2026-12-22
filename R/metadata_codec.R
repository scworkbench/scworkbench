# A data-only wire format for primitive metadata. Base64 transports the bytes
# through text fields. Type, length, values and attributes all enter identity.
# XDR byte order, signed int32 counts, UTF-8 strings (-1 means missing).
.scwb_meta_types <- c("NULL", "list", "character", "logical", "integer",
                      "double", "complex", "raw")

.scwb_metadata_encode <- function(x) {
  con <- rawConnection(raw(), "wb")
  on.exit(close(con))
  put <- function(v) writeBin(v, con, endian = "big")
  string <- function(s) {
    if (is.na(s)) return(put(-1L))
    bytes <- charToRaw(enc2utf8(s))
    put(length(bytes))
    put(bytes)
  }
  node <- function(v) {
    tag <- match(typeof(v), .scwb_meta_types)
    if (is.na(tag) || isS4(v)) stop("Unsupported primitive metadata type: ", typeof(v))
    put(as.raw(tag))
    if (is.null(v)) return(invisible(NULL))
    attrs <- attributes(v)
    attributes(v) <- NULL
    put(length(v))
    if (is.list(v)) {
      for (item in v) node(item)
    } else if (is.character(v)) {
      for (s in v) string(s)
    } else put(v)
    put(length(attrs))
    for (key in names(attrs)) {
      string(key)
      node(attrs[[key]])
    }
  }
  put(charToRaw("SCM1"))
  node(x)
  as.character(openssl::base64_encode(rawConnectionValue(con)))
}

.scwb_metadata_decode <- function(x) {
  check <- function(ok) if (!isTRUE(ok)) stop("Invalid typed primitive metadata.")
  check(is.character(x) && length(x) == 1L && !is.na(x))
  buf <- openssl::base64_decode(x)
  con <- rawConnection(buf, "rb")
  on.exit(close(con))
  getn <- function(type, n, size) {
    check(!is.na(n) && n >= 0L && n <= (length(buf) - seek(con)) / size)
    value <- readBin(con, type, n = n, endian = "big")
    check(length(value) == n)
    value
  }
  count <- function() getn("integer", 1L, 4L)
  string <- function() {
    n <- count()
    if (identical(n, -1L)) return(NA_character_)
    s <- rawToChar(getn("raw", n, 1L))
    check(validUTF8(s))
    Encoding(s) <- "UTF-8"
    s
  }
  node <- function() {
    tag <- as.integer(getn("raw", 1L, 1L))
    check(tag %in% seq_along(.scwb_meta_types))
    if (tag == 1L) return(NULL)
    type <- .scwb_meta_types[tag]
    n <- count()
    check(!is.na(n) && n >= 0L && n <= length(buf) - seek(con))
    v <- switch(type,
      list = lapply(seq_len(n), function(i) node()),
      character = vapply(seq_len(n), function(i) string(), character(1)),
      getn(type, n, switch(type, raw = 1L, double = 8L, complex = 16L, 4L)))
    k <- count()
    check(!is.na(k) && k >= 0L && k <= (length(buf) - seek(con)) / 5L)
    if (k) {
      attrs <- vector("list", k)
      keys <- character(k)
      for (i in seq_len(k)) {
        keys[i] <- string()
        attrs[i] <- list(node())
      }
      names(attrs) <- keys
      attributes(v) <- attrs
    }
    v
  }
  check(identical(getn("raw", 4L, 1L), charToRaw("SCM1")))
  result <- node()
  check(seek(con) == length(buf) && identical(.scwb_metadata_encode(result), x))
  result
}
