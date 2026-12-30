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

# Read declarative method notes at static check and registration, without
# executing pack code or extending the executable operation contract.
.wb_pack_methods <- function(root, manifest) {
  path <- file.path(root, "scworkbench", "methods.json")
  if (!file.exists(path)) return(list())
  local_file <- function(file) {
    resolved <- normalizePath(file, winslash = "/", mustWork = TRUE)
    if (!startsWith(resolved, paste0(normalizePath(root, winslash = "/"), "/")) ||
        !utils::file_test("-f", resolved))
      stop("Expected an ordinary method documentation file inside the pack.")
    resolved
  }
  path <- local_file(path)
  text <- readChar(path, nchars = file.info(path)$size, useBytes = TRUE)
  .wb_operation_pack_v2_assert_strict_json(text)
  notes <- jsonlite::parse_json(text, simplifyVector = FALSE)
  ids <- vapply(manifest$operations, `[[`, "", "qualified_name")
  if (!is.list(notes) || !length(notes) || is.null(names(notes)) ||
      !all(names(notes) %in% ids))
    stop("methods.json must map qualified pack operations to method records.")
  index <- file.path(root, "scworkbench", "examples.tsv")
  if (!file.exists(index))
    stop("methods.json requires inst/scworkbench/examples.tsv with operation, file and arguments ",
         "separated by tabs and an installed script under inst/examples/.")
  index <- local_file(index)
  entries <- strsplit(readLines(index, warn = FALSE, encoding = "UTF-8"), "\t", fixed = TRUE)
  fields <- c("purpose", "assumptions", "algorithm", "definition", "outputs",
              "computation", "reproducibility", "compatibility", "limitations", "references")
  scalar <- function(s) is.character(s) && length(s) == 1L && !is.na(s) &&
    nzchar(trimws(s)) && !grepl("^(TODO|TBD|MISSING)\\b", trimws(s), ignore.case = TRUE)
  for (id in names(notes)) {
    record <- notes[[id]]
    if (!is.list(record) || !setequal(setdiff(names(record), "validation"), c(fields, "capabilities")) ||
        !all(vapply(record[fields], scalar, logical(1))))
      {
        bad <- if (is.list(record)) fields[!vapply(record[fields], scalar, logical(1))] else fields
        if (!is.list(record) || is.null(record$capabilities)) bad <- c(bad, "capabilities")
        extra <- setdiff(names(record), c(fields, "capabilities", "validation"))
        stop("Invalid or missing method documentation fields for ", id,
             ". Check methods.json fields: ", paste(c(bad, extra), collapse = ", "),
             ". Use nonblank text and a named capabilities object.")
      }
    if ("validation" %in% names(record)) {
      evidence <- record$validation
      required <- c("reference", "scope", "check", "result")
      allowed <- c(required, "tolerance", "limitations")
      valid <- function(item) is.list(item) && all(required %in% names(item)) &&
        all(names(item) %in% allowed) && all(vapply(item, scalar, logical(1)))
      if (!is.list(evidence) || !length(evidence) || !is.null(names(evidence)) ||
          !all(vapply(evidence, valid, logical(1))) ||
          anyDuplicated(vapply(evidence, `[[`, "", "check")))
        stop("Invalid method validation evidence for ", id,
             ". Supply an array with distinct check names, reference, scope and result.")
    }
    caps <- record$capabilities
    if (!is.list(caps) || !length(caps) || is.null(names(caps)) ||
        !all(grepl("^[a-z][a-z0-9_]*$", names(caps))) ||
        !all(vapply(caps, scalar, logical(1))))
      stop("Invalid method capabilities for ", id)
    entry <- Filter(function(row) length(row) == 3L && row[[1L]] == id, entries)
    if (length(entry) != 1L || !grepl("^[A-Za-z0-9_-]+[.]R$", entry[[1L]][2L]))
      stop("Index exactly one installed method example for ", id)
    file <- entry[[1L]][2L]
    local_file(file.path(root, "examples", file))
    notes[[id]]$example <- file
  }
  notes
}


# Static metadata describes a claim. Only a complete contract run can link a
# declaration to passing cases in that invocation. Do not execute check names.
.wb_pack_method_coverage <- function(manifest, notes, passed = character()) {
  ids <- vapply(manifest$operations, `[[`, "", "qualified_name")
  checks <- lapply(ids, function(id) vapply(notes[[id]]$validation, `[[`, "", "check"))
  documented <- ids %in% names(notes)
  verified <- vapply(checks, function(x) length(x) > 0L && all(x %in% passed), logical(1))
  data.frame(operation = ids, documented = documented,
    declared_checks = lengths(checks), verified_checks = vapply(checks, function(x)
      as.integer(sum(x %in% passed)), integer(1)),
    level = ifelse(verified, "validated", ifelse(documented, "documented", "interface")),
    stringsAsFactors = FALSE, row.names = NULL)
}
