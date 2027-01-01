packages <- installed.packages(
  noCache = TRUE,
  fields = c("License_is_FOSS", "License_restricts_use", "URL")
)
columns <- c("Package", "Version", "License", "LibPath",
             "License_is_FOSS", "License_restricts_use", "URL")
inventory <- as.data.frame(packages[, columns], stringsAsFactors = FALSE)
inventory$notices <- vapply(seq_len(nrow(packages)), function(i) {
  path <- file.path(packages[i, "LibPath"], packages[i, "Package"])
  notices <- list.files(path, pattern = "licen[cs]e|notice|copyright|copying",
                        ignore.case = TRUE)
  paste(notices, collapse = "|")
}, character(1))
write.table(inventory, "r.tsv", sep = "\t", row.names = FALSE, quote = TRUE, na = "")
