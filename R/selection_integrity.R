# The live registry remains authoritative for reads. Keep immutable revisions
# separately so a corrected explanation never overwrites a previous claim.
.wb_selection_tx <- function(con, code) {
  DBI::dbExecute(con, "SAVEPOINT wb_selection_write")
  done <- FALSE
  on.exit({
    if (!done) DBI::dbExecute(con, "ROLLBACK TO wb_selection_write")
    DBI::dbExecute(con, "RELEASE wb_selection_write")
  })
  value <- force(code)
  done <- TRUE
  value
}

.wb_selection_text <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[[1]])) "" else as.character(x[[1]])
}

.wb_selection_head <- function(b, name, matrix_id = NULL) {
  if (!.wb_table_exists(b$con, "selection_revisions")) return(NULL)
  r <- DBI::dbGetQuery(b$con, paste(
    "SELECT * FROM selection_revisions WHERE name=? AND matrix_id=?",
    "ORDER BY rowid DESC LIMIT 1"), params = list(name, matrix_id %||% ""))
  if (nrow(r)) as.list(r[1,,drop = FALSE]) else NULL
}

.wb_selection_members <- function(b, revision) {
  DBI::dbGetQuery(b$con, paste(
    "SELECT member FROM selection_members WHERE revision=? ORDER BY ordinal"),
    params = list(revision))$member
}

#' Inspect the exact membership and source of a named selection
#'
#' @param bundle Open bundle.
#' @param set Name of the selection. Cell names accept the set: prefix.
#' @param matrix_id Matrix identifier for a feature set, otherwise NULL.
#' @return List of revisions from latest through its parents. Older bundles
#'   without recorded revisions return an empty list.
#' @export
wb_selection_history <- function(bundle, set, matrix_id = NULL) {
  if (is.null(matrix_id)) set <- .wb_normalize_cell_set(set)
  r <- .wb_selection_head(bundle, set, matrix_id)
  history <- list()
  while (!is.null(r)) {
    .wb_assert(!r$revision %in% names(history), "Cyclic selection parentage.")
    r$members <- .wb_selection_members(bundle, r$revision)
    .wb_assert(identical(.wb_prov_sha256_object(as.character(r$members)), r$membership_sha256),
      "Recorded selection membership fails its digest check.")
    history[[r$revision]] <- r
    if (!nzchar(r$parent)) break
    row <- DBI::dbGetQuery(bundle$con, "SELECT * FROM selection_revisions WHERE revision=?",
      params = list(r$parent))
    .wb_assert(nrow(row) == 1L, "Missing selection parent.")
    r <- as.list(row)
  }
  history
}

.wb_selection_store <- function(b, rec, ids) {
  con <- b$con
  .wb_assert(identical(rec$membership_sha256, .wb_prov_sha256_object(as.character(ids))),
    "Selection membership differs from verified IDs.")
  DBI::dbExecute(con, paste(
    "CREATE TABLE IF NOT EXISTS selection_revisions (revision TEXT PRIMARY KEY,",
    "name TEXT NOT NULL, matrix_id TEXT NOT NULL, parent TEXT NOT NULL,",
    "origin TEXT NOT NULL, created_by TEXT, description TEXT, source_id TEXT,",
    "source_content_sha256 TEXT, universe_sha256 TEXT, membership_sha256 TEXT,",
    "recipe_json TEXT, verified INTEGER, references_json TEXT)"))
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS selection_names ON selection_revisions(name,matrix_id)")
  DBI::dbExecute(con, paste(
    "CREATE TABLE IF NOT EXISTS selection_members (revision TEXT, ordinal INTEGER,",
    "member TEXT NOT NULL, PRIMARY KEY(revision,ordinal))"))
  DBI::dbAppendTable(con, "selection_revisions", as.data.frame(rec, stringsAsFactors=FALSE))
  if (length(ids)) DBI::dbAppendTable(con, "selection_members",
    data.frame(revision=rec$revision, ordinal=seq_along(ids), member=as.character(ids)))
  invisible(rec)
}

.wb_selection_parse <- function(x) {
  if (is.character(x) && length(x)==1L && !is.na(x) && nzchar(x))
    return(jsonlite::fromJSON(x, simplifyVector=FALSE))
  if (is.list(x)) x else NULL
}

.wb_selection_verify_cell <- function(b, recipe) {
  steps <- .wb_cell_set_recipe_steps(recipe)
  .wb_assert(length(steps)>0L, "Derived cell selection requires executable steps.")
  current <- NULL
  for (step in steps) {
    current <- .wb_replay_selector_step(b, current, step)
    .wb_assert(!is.null(current), paste0("Cannot verify selector step ", step$sel, "."))
  }
  as.character(current)
}

.wb_selection_ranked <- function(b, recipe, matrix_id) {
  ref <- recipe$ranking
  .wb_assert(.wb_is_ref_artifact(ref), "Ranked selection requires wb_ref_artifact().")
  hit <- DBI::dbGetQuery(b$con,
    "SELECT 1 FROM prov_run_outputs WHERE artifact_id=? AND output_name=? LIMIT 1",
    params=list(ref$artifact_id,ref$output))
  .wb_assert(nrow(hit)==1L, "Ranking output does not match retained artifact.")
  prim <- wb_art_load(b, ref$artifact_id, expected_kind="feature_table")
  x <- prim$table
  .wb_assert(identical(prim$meta$matrix_id,matrix_id) &&
    (is.null(x$matrix_id) || all(x$matrix_id==matrix_id)),
    "Ranking and registered selection must use the same matrix.")
  .wb_assert(identical(prim$table_type,"feature_selection_table") &&
    is.character(x$feature_id) && !anyNA(x$feature_id) && !anyDuplicated(x$feature_id) &&
    is.numeric(x$rank) && identical(sort(as.numeric(x$rank)),as.numeric(seq_len(nrow(x)))),
    "Ranking needs a complete ranked feature selection table.")
  ids <- x$feature_id[order(x$rank)]
  if (!is.null(recipe$n)) {
    n <- recipe$n
    .wb_assert(is.numeric(n) && length(n)==1L && is.finite(n) && n==floor(n) &&
      n>0 && n<=length(ids), "Invalid top-n ranking selection.")
    return(ids[seq_len(n)])
  }
  .wb_assert(is.logical(x$selected) && !anyNA(x$selected), "Ranking lacks selected flags.")
  ids[x$selected[order(x$rank)]]
}

.wb_selection_refs <- function(b, recipe) {
  refs <- list()
  if (identical(recipe$type,"ranked")) return(list(recipe$ranking))
  collect <- function(recipe) {
    for (step in recipe$steps) {
      if (step$sel %in% c("wb_sel_vector","wb_sel_vector_values","wb_sel_vector_family")) {
        vector <- step$args$vector_id
        if (startsWith(vector,"artifact:")) {
          id <- sub("^artifact:", "", vector)
          # A save-and-continue overlay can predate the retained artifact.
          # Match wb_art_load's fallback only when that artifact is absent.
          lookup <- function(bundle) DBI::dbGetQuery(bundle$con,
            "SELECT DISTINCT output_name FROM prov_run_outputs WHERE artifact_id=?",
            params=list(id))$output_name
          out <- lookup(b)
          if (!length(out) && nzchar(b$staging_source_dir %||% "") &&
              !nrow(wb_art_list(b, artifact_id=id))) {
            out <- .wb_art_staging_source_observe(b, b$staging_source_dir, lookup)
          }
          .wb_assert(length(out)==1L, "Cannot identify retained selector source.")
          refs[[id]] <<- wb_ref_artifact(id, out)
        }
      }
      if (step$sel %in% c("wb_sel_and","wb_sel_or"))
        for (parent in step$parents) collect(parent)
    }
  }
  collect(recipe)
  unname(refs)
}

.wb_selection_prepare <- function(b, name, ids, matrix_id=NULL, origin=NULL, recipe=NULL,
    parent_set=NULL, created_by=NULL, description=NULL, source_id=NULL, source_content_sha256=NULL) {
  cell <- is.null(matrix_id)
  universe <- if (cell) wb_cells(b,cell_set="all") else wb_feature_ids(b,matrix_id)
  ids <- as.character(ids)
  .wb_assert(!anyNA(ids) && all(ids %in% universe), "Selection contains unknown members.")
  if (cell) ids <- universe[universe %in% ids]
  parent <- .wb_selection_head(b, parent_set %||% name, matrix_id)
  if (!is.null(parent_set)) .wb_assert(!is.null(parent), "Parent selection has no recorded revision.")
  recipe <- .wb_selection_parse(recipe)
  if (cell && !is.null(recipe)) {
    .wb_assert(length(recipe$steps)>0 || identical(recipe$type,"exclude") ||
      identical(recipe$derivation_type,"explicit_cell_ids_from_run_inputs"),
      "Cannot verify the supplied cell selection recipe.")
  }
  claimed <- length(recipe$steps)>0 || isTRUE(recipe$type %in% c("exclude","ranked","feature_plan"))
  origin <- origin %||% if (claimed) "derived" else "manual"
  .wb_assert(!claimed || identical(origin,"derived"),
    "Executable selection recipe conflicts with the declared origin.")
  if (origin=="derived") {
    .wb_assert(!anyDuplicated(ids), "Duplicate derived membership IDs.")
    expected <- if (identical(recipe$type,"exclude")) {
      .wb_assert(!is.null(parent), "Exclusion needs a recorded parent.")
      prior <- .wb_selection_members(b,parent$revision)
      remove <- as.character(unlist(recipe$ids,use.names=FALSE))
      .wb_assert(length(remove)>0 && all(remove %in% prior), "Exclusions must be members of the parent.")
      setdiff(prior,remove)
    } else if (cell) .wb_selection_verify_cell(b,recipe)
    else if (identical(recipe$type,"ranked")) .wb_selection_ranked(b,recipe,matrix_id)
    else if (identical(recipe$type,"feature_plan")) {
      .wb_assert(identical(recipe$plan$universe,matrix_id), "Feature plan universe differs.")
      wb_exec_feature_selection_plan(b,recipe$plan)
    } else stop("Derived features require an executable selection recipe.",call.=FALSE)
    .wb_assert(identical(as.character(expected),ids),
      "Selection recipe disagrees with the exact submitted membership or order.")
  }
  who <- .wb_selection_text(created_by)
  if (!nzchar(trimws(who))) who <- paste0("account:", Sys.info()[["user"]])
  digest <- .wb_selection_text(source_content_sha256)
  .wb_assert(!nzchar(digest) || grepl("^[0-9a-fA-F]{64}$",digest), "Invalid source content SHA-256.")
  src <- .wb_selection_text(source_id)
  if (origin=="imported") .wb_assert((nzchar(trimws(src)) &&
    !src %in% c("selector_recipe","rule","manual")) || nzchar(digest),
    "Imported selection requires a source identity.")
  if (origin=="derived") {
    .wb_assert(!nzchar(digest), "Derived identity is determined by the recorded sources.")
    if (cell) {
      sources <- list()
      visit <- function(r) {
        for (step in r$steps) {
          args <- step$args
          if (step$sel=="wb_sel_meta") {
            field <- .wb_metadata_resolve(b,args$col,allow_core=TRUE)
            id <- field$field_id[[1]]
            sources[[id]] <<- .wb_metadata_field_content_identity(b$con,id)$content_sha256
          } else if (step$sel %in% c("wb_sel_set","wb_sel_all")) {
            for (id in as.character(args$sets %||% args$cell_set)) {
              sources[[id]] <<- .wb_selection_head(b,id)$revision %||%
                .wb_prov_sha256_object(as.character(wb_cells(b,cell_set=id)))
            }
          }
          if (step$sel %in% c("wb_sel_and","wb_sel_or"))
            for (parent in step$parents) visit(parent)
        }
      }
      visit(recipe)
      if (length(sources)) recipe$verified_sources <- sources
    }
    if (identical(recipe$type,"feature_plan")) {
      for (rule in recipe$plan$rules) if (identical(rule$type,"feature_set")) {
        for (set in as.character(rule$sets)) {
          rev <- .wb_selection_head(b,set,matrix_id)
          .wb_assert(!is.null(rev), "Feature plan requires recorded source selections.")
          recipe$verified_sources[[set]] <- rev$revision
        }
      }
    }
    digest <- .wb_prov_sha256_object(list(recipe=recipe,parent=parent$revision))
  }
  refs <- if (origin=="derived") .wb_selection_refs(b,recipe) else list()
  record <- list(name=name, matrix_id=matrix_id %||% "", parent=parent$revision %||% "",
    origin=origin, created_by=who, description=.wb_selection_text(description),
    source_id=src, source_content_sha256=digest, universe_sha256=.wb_prov_sha256_object(as.character(universe)),
    membership_sha256=.wb_prov_sha256_object(ids), recipe_json=if (origin=="derived")
      as.character(.wb_recipe_to_json(recipe)) else "", verified=as.integer(origin=="derived"),
    references_json=as.character(jsonlite::toJSON(refs,auto_unbox=TRUE)))
  record$revision <- .wb_prov_sha256_object(record)
  record
}

# A replacement without a new rule is a new revision. Direct membership writes
# must also remove the previous live recipe, including append and partial delete.
.wb_cell_revision <- function(b, name, created_by, description, selection=NULL) {
  ids <- as.character(wb_cells(b,cell_set=name))
  rec <- selection %||% .wb_selection_prepare(b,name,ids,
    created_by=created_by,description=description)
  .wb_selection_store(b,rec,ids)
  if (.wb_table_exists(b$con,"cell_set_recipes"))
    DBI::dbExecute(b$con,"DELETE FROM cell_set_recipes WHERE cell_set=?",params=list(name))
  rec
}

#' Refer to a registered feature membership on a feature ID parameter
#'
#' @param matrix_id Matrix whose feature registry owns the set.
#' @param feature_set Exact registered set name.
#' @return An explicit selection reference for a features or feature_ids
#'   character-vector argument. The session resolves IDs in registry order.
#' @export
wb_ref_feature_set <- function(matrix_id, feature_set) {
  .wb_assert_nonempty_character(matrix_id, "matrix_id", scalar=TRUE)
  .wb_assert_nonempty_character(feature_set, "feature_set", scalar=TRUE)
  list(ref_type="feature_set",matrix_id=matrix_id,feature_set=feature_set)
}

.wb_expand_feature_refs <- function(b, op_name, inputs) {
  refs <- list()
  for (key in intersect(names(inputs), c("features","feature_ids"))) {
    x <- inputs[[key]]
    if (!is.list(x) || !identical(x$ref_type,"feature_set")) next
    .wb_assert(.wb_symbolic_param_types(op_name)[key] %in% c("string_vec","string_array"),
      "Selection references require a feature IDs parameter.")
    ref <- wb_ref_feature_set(x$matrix_id,x$feature_set)
    .wb_assert(identical(x,ref), "Invalid feature-set reference.")
    ids <- wb_feature_set_get(b,ref$feature_set,ref$matrix_id)
    .wb_assert(length(ids)>0, "Empty or unavailable feature selection.")
    refs[[key]] <- ref
    inputs[[key]] <- ids
  }
  list(inputs=inputs,refs=refs)
}

# Collect only actual set selectors, never every set in a snapshot just because
# its registry was read. The registry receipt still covers the full snapshot.
.wb_selection_inputs <- function(b, run_inputs, inputs, resolved, operation, refs) {
  selections <- list()
  bind <- function(name, key, matrix_id=NULL) {
    r <- .wb_selection_head(b,name,matrix_id)
    if (is.null(r)) return(invisible(NULL)) # Pre-history membership.
    live <- if (is.null(matrix_id)) wb_cells(b,cell_set=name) else
      wb_feature_set_get(b,name,matrix_id)
    .wb_assert(identical(r$membership_sha256,.wb_prov_sha256_object(as.character(live))),
      "Live selection differs from the recorded revision.")
    entry <- list(binding=key,name=name,
      matrix_id=matrix_id,revision=r$revision,origin=r$origin,
      membership_sha256=r$membership_sha256,universe_sha256=r$universe_sha256)
    # A prior manual edit has a historical parent, but does not claim that its
    # membership was computed by the parent's method.
    seen <- character()
    while (!is.null(r)) {
      .wb_assert(!r$revision %in% seen, "Cyclic selection parentage.")
      seen <- c(seen,r$revision)
      rr <- jsonlite::fromJSON(r$references_json,simplifyVector=FALSE)
      entry$lineage <- c(entry$lineage, list(list(name=r$name, origin=r$origin,
        revision=r$revision, artifacts=lapply(rr, function(x) x$artifact_id))))
      if (length(seen)==1L) run_inputs$provenance_refs <<- c(run_inputs$provenance_refs,rr)
      if (!nzchar(r$parent)) break
      row <- DBI::dbGetQuery(b$con,"SELECT * FROM selection_revisions WHERE revision=?",
        params=list(r$parent))
      .wb_assert(nrow(row)==1L, "Missing selection parent.")
      r <- as.list(row)
    }
    selections[[length(selections)+1L]] <<- entry
  }
  for (x in run_inputs$cell_set_resolutions) bind(x$entity_id,x$binding_name)
  for (x in run_inputs$registry_dependencies)
    if (identical(x$entity_kind,"cell_set")) bind(x$entity_id,x$name)
  for (key in names(refs)) {
    ref <- refs[[key]]
    matrices <- Filter(function(x) identical(x$kind,"matrix"),resolved)
    .wb_assert(length(matrices)>0L && any(vapply(matrices,function(x)
      identical(x$matrix_id,ref$matrix_id),logical(1))),
      "The registered selection requires its owning matrix.")
    bind(ref$feature_set,key,ref$matrix_id)
    if (!is.null(run_inputs$scientific_arguments[[key]])) {
      run_inputs$scientific_arguments[[key]]$origin <- "registered"
      run_inputs$scientific_arguments[[key]]$author <- NULL
      run_inputs$scientific_arguments[[key]]$author_source <- NULL
    }
  }
  for (read in operation$registry_reads) if (read$kind=="feature_set_registry") {
    mid <- resolved[[read$matrix_input]]$matrix_id
    if (is.null(mid)) next
    names <- as.character(unlist(c(inputs[["feature_set"]],inputs[["feature_sets"]]),use.names=FALSE))
    ns <- as.character(unlist(c(inputs[["namespace"]],inputs[["namespaces"]]),use.names=FALSE))
    if (length(ns) || !is.null(read$namespace_parameter)) {
      info <- wb_feature_sets(b,matrix_id=mid)
      if (length(ns)) info <- info[info$namespace %in% ns,,drop=FALSE]
      names <- if (length(names)) intersect(names,info$feature_set) else info$feature_set
    }
    for (name in unique(names)) bind(name,read$name,mid)
  }
  if (length(selections)) run_inputs$selection_bindings <- selections
  run_inputs
}

#' Register a named feature selection on an open bundle
#'
#' @param bundle Open writable bundle.
#' @param feature_set Name to register.
#' @param matrix_id Owning matrix.
#' @param feature_ids Ordered member IDs.
#' @param recipe Optional executable selection recipe. Use
#'   `list(type="ranked", ranking=wb_ref_artifact(id, output))` to take the
#'   selected rows in rank order, or add `n` to take the first n ranks.
#'   Use `list(type="exclude", ids=...)` to exclude IDs from a parent.
#' @param parent_set Existing parent name for a revision.
#' @param created_by Author. Defaults to the current account.
#' @param description Optional rationale.
#' @param origin Derived for executable recipes, manual otherwise.
#' @return Registered feature set metadata.
#' @export
wb_feature_set_register <- function(bundle, feature_set, matrix_id, feature_ids,
                                    recipe=NULL, parent_set=NULL, created_by=NULL,
                                    description=NULL, origin=NULL) {
  .wb_with_mutation_context(bundle=bundle, route="ingestion", code={
    DBI::dbWithTransaction(bundle$con, {
      wb_feature_set_replace(bundle, feature_set, matrix_id, feature_ids,
        recipe=recipe, parent_set=parent_set, created_by=created_by,
        description=description, origin=origin)
      result <- wb_feature_set_info(bundle,feature_set,matrix_id)
      .wb_record_declared_ingestion(bundle=bundle, transaction_name="feature_set_register",
        source="registered_selection", created_by=result$created_by[[1]],
        additional_outputs=list(registry_manifest=wb_prim_obs_table(result,
          table_type="feature_set_registration", entity_kind="feature_set")),
        transaction_open=TRUE)
      result
    })
  })
}
