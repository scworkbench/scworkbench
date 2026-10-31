# Exact runtime tuples qualified against the literal serializer expressions.
# This admits existing formatters only; their shape/encoding/budget guards and
# every unsupported-carrier fallback remain authoritative. No observation cache.
.wb_literal_json_runtime_supported <- function(runtime, serializer) {
  runtime <- as.character(runtime)
  serializer <- as.character(serializer)
  (identical(runtime, "4.4.1") && identical(serializer, "1.8.8")) ||
    (identical(runtime, "4.5.2") && identical(serializer, "2.0.0"))
}
