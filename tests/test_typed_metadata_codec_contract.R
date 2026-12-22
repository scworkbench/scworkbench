test_typed_metadata_codec_contract <- function() {
  encode <- getFromNamespace(".scwb_metadata_encode", "scworkbench")
  decode <- getFromNamespace(".scwb_metadata_decode", "scworkbench")
  reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
  cases <- list(
    NULL, list(), structure(list(), names = character()), c(A = "a", B = "b"),
    list(missing = NA_character_, text = c("NA", "雪", "", "a\nb"), empty = NULL),
    list(values = c(-0, 0, pi, NA_real_, NaN, Inf, -Inf, .Machine$double.xmin),
         labels = c(NA_integer_, 0L), logical = c(TRUE, FALSE, NA)),
    list(x = complex(), y = c(1i, NA_complex_), z = as.raw(0:255)),
    list(a = matrix(1:4, 2), b = data.frame(f = factor(c("a", "b"))),
         nested = list(c(d = 1), as.Date("2001-01-01"))))
  for (x in cases) {
    code <- encode(x)
    stopifnot(length(code) == 1L, !grepl("[[:space:]]", code),
              identical(x, decode(code), num.eq = FALSE, single.NA = FALSE))
  }
  variants <- list(1, 1 + .Machine$double.eps, 1L, TRUE, c(a = 1), c(b = 1),
                   list(1), list(x = 1), numeric(1), -numeric(1), NA_real_, NaN)
  stopifnot(!anyDuplicated(vapply(variants, encode, character(1))))
  reject(encode(list(x = new.env())))
  reject(encode(list(fn = identity)))
  reject(decode("not metadata"))
  code <- encode(pi)
  reject(decode(substr(code, 1L, nchar(code) - 4L)))
  reject(decode(openssl::base64_encode(c(openssl::base64_decode(code), as.raw(1)))))
  TRUE
}
