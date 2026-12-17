# An indexed pack opts into the documentation contract. Static inspection
# parses example syntax but never evaluates code from a pack.
.wb_sdk_help_check <- function(path, manifest) {
  index <- file.path(path, "inst", "scworkbench", "examples.tsv")
  if (!file.exists(index)) stop("Missing inst/scworkbench/examples.tsv.")
  read_local <- function(file) {
    resolved <- normalizePath(file, mustWork = TRUE)
    if (!startsWith(resolved, paste0(normalizePath(path), "/")) || !utils::file_test("-f", resolved))
      stop("Expected an ordinary file within the pack.")
    readLines(resolved, warn = FALSE, encoding = "UTF-8")
  }
  rows <- read_local(index)
  if (length(rows) < 2L || rows[1] != "operation\tfile\targuments")
    stop("Expected tab-separated operation, file and arguments.")
  entries <- strsplit(rows[-1], "\t", fixed = TRUE)
  if (any(lengths(entries) != 3L)) stop("Invalid example row.")
  ids <- vapply(entries, `[[`, "", 1L)
  names_of <- function(items) vapply(items, `[[`, "", "name")
  if (anyDuplicated(ids) || !setequal(ids, vapply(manifest$operations, `[[`, "", "qualified_name")))
    stop("Index each qualified operation exactly once.")
  parsed <- character()
  problems <- character()
  for (op in manifest$operations) {
    id <- op$qualified_name
    flag <- function(message) problems <<- c(problems, paste(id, message))
    check <- function(key, text) {
      normalize <- function(s) gsub("[^a-z0-9]", "", tolower(s))
      if (!is.character(text) || length(text) != 1L || is.na(text) ||
          !nzchar(trimws(text)) || normalize(key) == normalize(text) ||
          grepl("^(ABI v[0-9]+ parameter|Fixed scoring parameter|Trajectory GSEA parameter|Typed .* input[.]|Declared .* terminal[.]|Reference-map .* artifact[.]|TODO|TBD|MISSING)|^[[:alnum:] _-]+ parameter[.]$", trimws(text), ignore.case = TRUE))
        flag(paste("needs specific help for", key))
    }
    check(op$name, op$description)
    public <- op$public_interface
    if (!length(public$intent)) flag("needs search intent")
    for (role in c("inputs", "outputs")) {
      fields <- public[[role]]
      if (anyDuplicated(names_of(fields)) || !setequal(names_of(fields), names_of(op[[role]])))
        flag(paste("help must cover all", role))
      for (item in fields)
        check(item$name, if (role == "inputs") item$help else item$description)
    }
    params <- op$params_schema$properties
    keys <- names_of(public$parameters)
    if (anyDuplicated(keys) || !all(keys %in% names(params))) flag("unknown or duplicate help key")
    for (key in names(params)) {
      i <- match(key, keys)
      text <- if (is.na(i)) params[[key]]$description else public$parameters[[i]]$help
      check(key, text)
    }
    entry <- entries[[match(id, ids)]]
    file <- entry[2]
    if (!grepl("^[A-Za-z0-9_-]+[.]R$", file)) stop("Invalid example filename for ", id)
    if (!file %in% parsed) {
      parse(text = read_local(file.path(path, "inst", "examples", file)))
      parsed <- c(parsed, file)
    }
    args <- if (entry[3] == "-") character() else strsplit(entry[3], ",", fixed = TRUE)[[1]]
    if (anyDuplicated(args) || !all(args %in% c(names(params), names_of(op$inputs))))
      flag("unknown or duplicate example argument")
  }
  if (length(problems)) stop(paste(problems, collapse = "\n"), call. = FALSE)
  list(passed = TRUE, operations = length(ids), examples = length(parsed))
}
