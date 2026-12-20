# R/feature_sets.R

.wb_feature_set_cols <- function() {
  c(
    "set_id",
    "namespace",
    "organism",
    "source_id",
    "source_version",
    "origin",
    "recipe_json",
    "is_readonly",
    "updated_at"
  )
}

.wb_ensure_feature_set_tables <- function(con) {
  if (.wb_schema_component_is_current(
    con, c("feature_sets", "feature_set_membership"),
    list(feature_sets = .wb_feature_set_cols())
  )) return(invisible(TRUE))
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS feature_sets (
      feature_set  TEXT NOT NULL,
      matrix_id    TEXT NOT NULL,
      created_at   TEXT NOT NULL,
      created_by   TEXT,
      description  TEXT,
      PRIMARY KEY(feature_set, matrix_id)
    );
  ")

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS feature_set_membership (
      feature_set  TEXT NOT NULL,
      matrix_id    TEXT NOT NULL,
      feature_id   TEXT NOT NULL,
      rank         INTEGER NOT NULL,
      created_at   TEXT NOT NULL,
      created_by   TEXT,
      description  TEXT,
      PRIMARY KEY(feature_set, matrix_id, feature_id)
    );
  ")

  have <- DBI::dbListFields(con, "feature_sets")
  add_col <- function(name, type, default = NULL) {
    if (name %in% have) return(invisible(NULL))
    sql <- paste0("ALTER TABLE feature_sets ADD COLUMN ", name, " ", type)
    if (!is.null(default)) sql <- paste0(sql, " DEFAULT ", default)
    DBI::dbExecute(con, paste0(sql, ";"))
  }

  add_col("set_id", "TEXT")
  add_col("namespace", "TEXT")
  add_col("organism", "TEXT")
  add_col("source_id", "TEXT")
  add_col("source_version", "TEXT")
  add_col("origin", "TEXT")
  add_col("recipe_json", "TEXT")
  add_col("is_readonly", "INTEGER", "0")
  add_col("updated_at", "TEXT")

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_fset_set_matrix ON feature_set_membership(feature_set, matrix_id);")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_fset_matrix ON feature_set_membership(matrix_id);")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_fset_feature ON feature_set_membership(feature_id);")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_fsets_namespace ON feature_sets(namespace);")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_fsets_source ON feature_sets(source_id);")
  .wb_ensure_registry_mutation_events_table(con)
  invisible(TRUE)
}

.wb_feature_set_make_id <- function(feature_set, matrix_id, con = NULL) {
  .wb_allocate_db_identifier(
    con, "feature_sets", "set_id", "fset_", n = 16L,
    purpose = "feature-set registry identifier"
  )
}

.wb_feature_set_recipe_json <- function(recipe) {
  if (is.null(recipe)) return(NULL)
  if (is.character(recipe) && length(recipe) == 1) return(as.character(recipe))
  jsonlite::toJSON(recipe, auto_unbox = TRUE, null = "null")
}

#' List Feature Sets
#'
#' Query registered feature sets in the bundle with optional metadata filters.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param matrix_id Optional `matrix_id` filter.
#' @param namespace Optional namespace filter.
#' @param organism Optional organism filter.
#' @param origin Optional origin filter.
#' @param include_history Include ephemeral, superseded, rejected, and retracted identities.
#'
#' @return A data frame with feature-set metadata and member counts.
#'
# pybench-parity: yes
# pybench-counterpart: pybench.getters.feature_sets
# contract-note: grouped count query + filter semantics should stay aligned
#' @export
wb_feature_sets <- function(bundle,
                            matrix_id = NULL,
                            namespace = NULL,
                            organism = NULL,
                            origin = NULL,
                            include_history = FALSE) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  con <- bundle$con
  .wb_ensure_feature_set_tables(con)

  q <- "
    SELECT
      fs.feature_set,
      fs.matrix_id,
      COALESCE(COUNT(fsm.feature_id), 0) AS n_features,
      fs.set_id,
      fs.namespace,
      fs.organism,
      fs.source_id,
      fs.source_version,
      fs.origin,
      fs.recipe_json,
      fs.is_readonly,
      fs.created_at,
      fs.updated_at,
      fs.created_by,
      fs.description
    FROM feature_sets fs
    LEFT JOIN feature_set_membership fsm
      ON fs.feature_set = fsm.feature_set
     AND fs.matrix_id = fsm.matrix_id
  "

  where <- character(0)
  params <- list()
  if (!is.null(matrix_id)) {
    where <- c(where, "fs.matrix_id = ?")
    params <- c(params, list(as.character(matrix_id)[1]))
  }
  if (!is.null(namespace)) {
    where <- c(where, "fs.namespace = ?")
    params <- c(params, list(as.character(namespace)[1]))
  }
  if (!is.null(organism)) {
    where <- c(where, "fs.organism = ?")
    params <- c(params, list(as.character(organism)[1]))
  }
  if (!is.null(origin)) {
    where <- c(where, "fs.origin = ?")
    params <- c(params, list(as.character(origin)[1]))
  }
  if (!isTRUE(include_history) && .wb_table_exists(con, "entity_lifecycle")) {
    where <- c(where, "NOT EXISTS (SELECT 1 FROM entity_lifecycle el WHERE el.entity_kind = 'feature_set' AND el.entity_id = (fs.matrix_id || '::' || fs.feature_set) AND el.lifecycle_state <> 'current')")
  }
  if (length(where)) {
    q <- paste0(q, " WHERE ", paste(where, collapse = " AND "))
  }

  q <- paste0(q, "
    GROUP BY
      fs.feature_set, fs.matrix_id, fs.set_id, fs.namespace, fs.organism,
      fs.source_id, fs.source_version, fs.origin, fs.recipe_json, fs.is_readonly,
      fs.created_at, fs.updated_at, fs.created_by, fs.description
    ORDER BY fs.namespace, fs.feature_set, fs.matrix_id;
  ")

  out <- if (length(params) == 0L) {
    DBI::dbGetQuery(con, q)
  } else {
    DBI::dbGetQuery(con, q, params = params)
  }
  if (!nrow(out)) return(out)

  chr_cols <- c("feature_set", "matrix_id", "set_id", "namespace", "organism", "source_id",
                "source_version", "origin", "recipe_json", "created_at", "updated_at",
                "created_by", "description")
  for (nm in intersect(chr_cols, names(out))) out[[nm]] <- as.character(out[[nm]])
  out$n_features <- as.integer(out$n_features)
  out$is_readonly <- as.integer(out$is_readonly)
  out
}

#' Read Feature Set Metadata
#'
#' Fetch the metadata row for one `(feature_set, matrix_id)` pair.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param feature_set Feature-set name.
#' @param matrix_id Matrix id.
#'
#' @return A one-row data frame, or an empty data frame when the set is not
#'   present.
#'
#' @export
wb_feature_set_info <- function(bundle, feature_set, matrix_id) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_assert(is.character(feature_set) && length(feature_set) == 1 && nzchar(feature_set), "feature_set invalid")
  .wb_assert(is.character(matrix_id) && length(matrix_id) == 1 && nzchar(matrix_id), "matrix_id invalid")
  out <- wb_feature_sets(bundle = bundle, matrix_id = matrix_id)
  out[out$feature_set == as.character(feature_set), , drop = FALSE]
}

#' Get Feature IDs From A Feature Set
#'
#' Return feature membership in saved order for one `(feature_set, matrix_id)`
#' pair.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param feature_set Feature-set name.
#' @param matrix_id Matrix id.
#'
#' @return Character vector of `feature_id` values in stored rank order.
#'
# pybench-parity: yes
# pybench-counterpart: pybench.getters.feature_set_get
# contract-note: preserve saved order via rank ASC
#' @export
wb_feature_set_get <- function(bundle, feature_set, matrix_id) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_assert(is.character(feature_set) && length(feature_set) == 1 && nzchar(feature_set), "feature_set invalid")
  .wb_assert(is.character(matrix_id) && length(matrix_id) == 1 && nzchar(matrix_id), "matrix_id invalid")

  con <- bundle$con
  .wb_ensure_feature_set_tables(con)

  out <- DBI::dbGetQuery(
    con,
    "
      SELECT feature_id
      FROM feature_set_membership
      WHERE feature_set = ? AND matrix_id = ?
      ORDER BY rank ASC;
    ",
    params = list(as.character(feature_set), as.character(matrix_id))
  )$feature_id

  out <- as.character(out)
  out[nzchar(out)]
}

#' Replace A Feature Set
#'
#' Overwrite membership and metadata for one `(feature_set, matrix_id)` pair.
#' This is the canonical write path for user-defined, imported, and derived
#' feature sets.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param feature_set Feature-set name.
#' @param matrix_id Matrix id.
#' @param feature_ids Character vector of feature ids.
#' @param created_by Optional author.
#' @param description Optional description.
#' @param strict If `TRUE`, error when any `feature_ids` are absent from the
#'   matrix; otherwise drop unknown ids.
#' @param set_id Optional stable identifier. Generated automatically when
#'   creating a new set.
#' @param namespace Optional namespace such as `"user"` or `"msigdb_h"`.
#' @param organism Optional organism label.
#' @param source_id Optional source identifier.
#' @param source_version Optional source release/version label.
#' @param origin Optional origin label such as `"manual"`, `"imported"`, or
#'   `"derived"`.
#' @param recipe Optional list or JSON string capturing derivation recipe.
#' @param is_readonly Optional flag for imported/library sets.
#'
#' @return Invisibly returns a small summary list describing the updated set.
#'
#' @param parent_set Optional registered parent. For a replacement the current revision is the default parent.
#' @param source_content_sha256 Optional SHA-256 identity of the external source. Import helpers hash their input when omitted.
#' @export
wb_feature_set_replace <- function(bundle,
                                   feature_set,
                                   matrix_id,
                                   feature_ids,
                                   created_by = NULL,
                                   description = NULL,
                                   strict = TRUE,
                                   set_id = NULL,
                                   namespace = NULL,
                                   organism = NULL,
                                   source_id = NULL,
                                   source_version = NULL,
                                   origin = NULL,
                                   recipe = NULL,
                                   is_readonly = NULL,
                                   parent_set = NULL, source_content_sha256 = NULL) {
  .wb_feature_set_replace(bundle,feature_set,matrix_id,feature_ids,created_by,
    description,strict,set_id,namespace,organism,source_id,source_version,origin,
    recipe,is_readonly,parent_set,source_content_sha256)
}

.wb_feature_set_replace <- function(bundle,
                                   feature_set,
                                   matrix_id,
                                   feature_ids,
                                   created_by = NULL,
                                   description = NULL,
                                   strict = TRUE,
                                   set_id = NULL,
                                   namespace = NULL,
                                   organism = NULL,
                                   source_id = NULL,
                                   source_version = NULL,
                                   origin = NULL,
                                   recipe = NULL,
                                   is_readonly = NULL,
                                   parent_set = NULL, source_content_sha256 = NULL, selection = NULL) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_assert_mutation_context(bundle = bundle, action = "Feature-set registry mutation",
    allowed = c("assembly", "session_execution", "promotion", "ingestion"),
    replacement = "the registered feature_set_import operation through wb_session_run_op() and promotion")
  .wb_assert(is.character(feature_set) && length(feature_set) == 1 && nzchar(feature_set), "feature_set invalid")
  .wb_assert(is.character(matrix_id) && length(matrix_id) == 1 && nzchar(matrix_id), "matrix_id invalid")
  .wb_assert(is.character(feature_ids), "feature_ids must be character (can be empty)")

  con <- bundle$con
  .wb_ensure_feature_set_tables(con)

  if (identical(origin,"derived") || !is.null(recipe) &&
      isTRUE(.wb_selection_parse(recipe)$type %in% c("feature_plan","ranked","exclude"))) {
    .wb_assert(!anyNA(feature_ids) && all(nzchar(feature_ids)) && !anyDuplicated(feature_ids),
      "Derived membership must contain unique nonempty feature IDs.")
    strict <- TRUE
  }
  feature_ids <- unique(as.character(feature_ids))
  feature_ids <- feature_ids[nzchar(feature_ids)]

  if (length(feature_ids) > 0) {
    valid <- wb_feature_ids(bundle, matrix_id = matrix_id)
    missing <- setdiff(feature_ids, valid)
    if (isTRUE(strict) && length(missing) > 0) {
      stop("Some feature_ids do not exist in matrix_id='", matrix_id, "'. First few: ",
           paste(head(missing, 10), collapse = ", "),
           call. = FALSE)
    }
    feature_ids <- intersect(feature_ids, valid)
  }

  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  old <- DBI::dbGetQuery(
    con,
    "SELECT * FROM feature_sets WHERE feature_set = ? AND matrix_id = ?;",
    params = list(as.character(feature_set), as.character(matrix_id))
  )
  feature_entity_id <- .wb_feature_set_entity_id(feature_set, matrix_id)
  if (nrow(old) && .wb_entity_is_provenance_bound(bundle, "feature_set", feature_entity_id)) {
    old_members <- DBI::dbGetQuery(con,
      "SELECT feature_id FROM feature_set_membership WHERE feature_set = ? AND matrix_id = ? ORDER BY rank, feature_id;",
      params = list(feature_set, matrix_id))$feature_id
    replay_noop <- isTRUE(getOption("scworkbench.provenance_registry_replay")) && identical(as.character(old_members), as.character(feature_ids))
    if (!replay_noop) .wb_entity_assert_replaceable(bundle, "feature_set", feature_entity_id, action = "replace")
  }
  one_or <- function(new_val, old_col, default = NULL) {
    if (!is.null(new_val)) return(as.character(new_val)[1])
    if (nrow(old) == 1 && old_col %in% names(old) && !is.na(old[[old_col]][1]) && nzchar(as.character(old[[old_col]][1]))) {
      return(as.character(old[[old_col]][1]))
    }
    if (is.null(default)) return(NULL)
    as.character(default)[1]
  }
  int_or <- function(new_val, old_col, default = 0L) {
    if (!is.null(new_val)) return(as.integer(isTRUE(new_val)))
    if (nrow(old) == 1 && old_col %in% names(old) && !is.na(old[[old_col]][1])) return(as.integer(old[[old_col]][1]))
    as.integer(default)
  }

  set_id <- one_or(set_id, "set_id", .wb_feature_set_make_id(feature_set, matrix_id, con))
  namespace <- one_or(namespace, "namespace", "user")
  organism <- one_or(organism, "organism", NULL)
  # Source, version, authorship and recipe belong to this particular write.
  if (is.null(selection)) {
    selection <- .wb_selection_prepare(bundle, feature_set, feature_ids, matrix_id,
      origin, recipe, parent_set, created_by, description,
      source_id %||% source_version, source_content_sha256)
  }
  origin <- selection$origin
  created_by <- selection$created_by
  recipe_json <- if (!is.null(recipe)) .wb_feature_set_recipe_json(recipe) else NULL
  is_readonly <- int_or(is_readonly, "is_readonly", 0L)
  .na_chr <- function(x) if (is.null(x) || !length(x) || is.na(x) || !nzchar(as.character(x)[1])) NA_character_ else as.character(x)[1]

  write_replace <- function() {
    DBI::dbExecute(
      con,
      "
        INSERT INTO feature_sets(
          feature_set, matrix_id, created_at, created_by, description,
          set_id, namespace, organism, source_id, source_version, origin, recipe_json, is_readonly, updated_at
        )
        VALUES(?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
        ON CONFLICT(feature_set, matrix_id) DO UPDATE SET
          created_by = excluded.created_by,
          description = excluded.description,
          set_id = excluded.set_id,
          namespace = excluded.namespace,
          organism = excluded.organism,
          source_id = excluded.source_id,
          source_version = excluded.source_version,
          origin = excluded.origin,
          recipe_json = excluded.recipe_json,
          is_readonly = excluded.is_readonly,
          updated_at = excluded.updated_at;
      ",
      params = list(
        as.character(feature_set), as.character(matrix_id), now, .na_chr(created_by), .na_chr(description),
        .na_chr(set_id), .na_chr(namespace), .na_chr(organism), .na_chr(source_id), .na_chr(source_version),
        .na_chr(origin), .na_chr(recipe_json), as.integer(is_readonly), now
      )
    )

    DBI::dbExecute(
      con,
      "DELETE FROM feature_set_membership WHERE feature_set = ? AND matrix_id = ?;",
      params = list(as.character(feature_set), as.character(matrix_id))
    )

    if (length(feature_ids) > 0) {
      stmt <- DBI::dbSendStatement(
        con,
        "
          INSERT OR IGNORE INTO feature_set_membership
          (feature_set, matrix_id, feature_id, rank, created_at, created_by, description)
          VALUES(?, ?, ?, ?, ?, ?, ?);
        "
      )
      tryCatch(
        {
          for (i in seq_along(feature_ids)) {
            DBI::dbBind(
              stmt,
              list(
                as.character(feature_set),
                as.character(matrix_id),
                as.character(feature_ids[[i]]),
                as.integer(i),
                now,
                .na_chr(created_by),
                .na_chr(description)
              )
            )
          }
        },
        finally = {
          DBI::dbClearResult(stmt)
        }
      )
    }
  }
  .wb_selection_tx(con, {
    write_replace()
    .wb_selection_store(bundle,selection,feature_ids)
  })

  row <- wb_feature_set_info(bundle, feature_set = feature_set, matrix_id = matrix_id)
  members <- wb_feature_set_get(bundle, feature_set = feature_set, matrix_id = matrix_id)
  .wb_journal_registry_mutation(
    bundle, "feature_set", "replace",
    key = list(feature_set = feature_set, matrix_id = matrix_id),
    payload = list(metadata = row[1, , drop = FALSE], feature_ids = members, selection = selection)
  )

  .wb_entity_lifecycle_upsert(con, "feature_set", feature_entity_id, state = "current",
    bound = .wb_entity_is_provenance_bound(bundle, "feature_set", feature_entity_id))

  invisible(list(
    feature_set = as.character(feature_set),
    matrix_id = as.character(matrix_id),
    n = length(feature_ids),
    namespace = namespace,
    origin = origin
  ))
}

#' Import Feature Sets From A Table
#'
#' Accepts either:
#' - long format: columns `feature_set`, `feature_id` (+ optional metadata columns)
#' - list format: columns `feature_set`, `feature_ids` where `feature_ids` is a list-column
#'   or comma-separated string.
#'
#' Optional metadata columns recognized per set:
#' `namespace`, `organism`, `source_id`, `source_version`, `origin`, `description`.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param matrix_id Target matrix id.
#' @param table Data frame with set definitions.
#' @param created_by Optional author.
#' @param strict If `TRUE`, fail on unknown features; otherwise drop unknowns.
#' @param is_readonly Mark imported sets read-only by default.
#'
#' @return A data frame with one summary row per imported feature set.
#'
#' @param source_content_sha256 Optional SHA-256 identity of the external source. Import helpers hash their input when omitted.
#' @export
wb_feature_set_import_table <- function(bundle,
                                        matrix_id,
                                        table,
                                        created_by = NULL,
                                        strict = FALSE,
                                        is_readonly = TRUE, source_content_sha256 = NULL) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_assert(is.character(matrix_id) && length(matrix_id) == 1 && nzchar(matrix_id), "matrix_id invalid")
  .wb_assert(is.data.frame(table), "table must be data.frame")
  .wb_assert("feature_set" %in% names(table), "table must include feature_set column")

  .wb_with_mutation_context(bundle = bundle, route = "ingestion", code = {
  old_transaction_option <- getOption("scworkbench.registry_replay_transaction_open")
  options(scworkbench.registry_replay_transaction_open = TRUE)
  on.exit(options(scworkbench.registry_replay_transaction_open = old_transaction_option), add = TRUE)
  DBI::dbWithTransaction(bundle$con, {
  source_content_sha256 <- source_content_sha256 %||% .wb_prov_sha256_object(table)
  tab <- table
  tab$feature_set <- as.character(tab$feature_set)
  tab <- tab[nzchar(tab$feature_set), , drop = FALSE]
  .wb_assert(nrow(tab) > 0, "No non-empty feature_set rows found in table")

  has_long <- "feature_id" %in% names(tab)
  has_list <- "feature_ids" %in% names(tab)
  .wb_assert(has_long || has_list, "table must include feature_id (long) or feature_ids (list)")

  set_names <- sort(unique(tab$feature_set))
  out <- vector("list", length(set_names))

  for (i in seq_along(set_names)) {
    nm <- set_names[[i]]
    sub <- tab[tab$feature_set == nm, , drop = FALSE]

    fids <- character(0)
    if (has_long) {
      fids <- c(fids, as.character(sub$feature_id))
    }
    if (has_list) {
      vals <- sub$feature_ids
      for (v in vals) {
        if (is.null(v) || (length(v) == 1 && is.na(v))) next
        if (is.list(v)) {
          fids <- c(fids, as.character(unlist(v, use.names = FALSE)))
        } else if (is.character(v) && length(v) == 1 && grepl(",", v, fixed = TRUE)) {
          fids <- c(fids, trimws(strsplit(v, ",", fixed = TRUE)[[1]]))
        } else {
          fids <- c(fids, as.character(v))
        }
      }
    }
    fids <- unique(fids[nzchar(fids)])

    .meta1 <- function(col, default = NULL) {
      if (!(col %in% names(sub))) return(default)
      v <- as.character(sub[[col]])
      v <- v[!is.na(v) & nzchar(v)]
      if (!length(v)) return(default)
      v[1]
    }

    wb_feature_set_replace(
      bundle = bundle,
      feature_set = nm,
      matrix_id = matrix_id,
      feature_ids = fids,
      created_by = created_by %||% .meta1("created_by", NULL),
      description = .meta1("description", NULL),
      strict = strict,
      namespace = .meta1("namespace", "imported"),
      organism = .meta1("organism", NULL),
      source_id = .meta1("source_id", NULL),
      source_version = .meta1("source_version", NULL),
      origin = .meta1("origin", "imported"),
      source_content_sha256 = source_content_sha256,
      is_readonly = is_readonly
    )

    row <- wb_feature_set_info(bundle, feature_set = nm, matrix_id = matrix_id)
    out[[i]] <- if (nrow(row)) row[1, , drop = FALSE] else data.frame(feature_set = nm, matrix_id = matrix_id)
  }

  result <- do.call(rbind, out)
  .wb_record_declared_ingestion(
    bundle = bundle, transaction_name = "feature_set_import_table",
    source = "feature_set_table", created_by = created_by,
    additional_outputs = list(registry_manifest = wb_prim_obs_table(
      result, table_type = "feature_set_import_manifest", entity_kind = "feature_set"
    )), transaction_open = TRUE
  )
  result
  })
  })
}

#' Import Feature Sets From A Named List
#'
#' This is the fastest ingestion contract for large curated libraries:
#' provide a named list where each name is the feature-set name and each
#' element is a character vector of feature IDs.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param matrix_id Target matrix id.
#' @param sets Named list of character vectors of feature ids.
#' @param namespace Required namespace label for the whole import.
#' @param organism Optional organism label.
#' @param source_version Optional source release/version label.
#' @param created_by Optional author.
#' @param strict If `TRUE`, fail on unknown features; otherwise drop unknowns.
#' @param origin Origin label, defaults to `"imported"`.
#' @param is_readonly Mark imported sets read-only by default.
#'
#' @return A data frame with one summary row per imported feature set.
#'
#' @param source_content_sha256 Optional SHA-256 identity of the external source. Import helpers hash their input when omitted.
#' @export
wb_feature_set_import_list <- function(bundle,
                                       matrix_id,
                                       sets,
                                       namespace,
                                       organism = NULL,
                                       source_version = NULL,
                                       created_by = NULL,
                                       strict = FALSE,
                                       origin = "imported",
                                       is_readonly = TRUE, source_content_sha256 = NULL) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_assert(is.character(matrix_id) && length(matrix_id) == 1 && nzchar(matrix_id), "matrix_id invalid")
  .wb_assert(is.list(sets), "sets must be a named list of character vectors")
  .wb_assert(length(sets) > 0, "sets must be non-empty")
  nms <- names(sets) %||% character(0)
  .wb_assert(length(nms) == length(sets), "sets must be a named list")
  .wb_assert(all(nzchar(as.character(nms))), "all set names must be non-empty")
  .wb_assert(is.character(namespace) && length(namespace) == 1 && nzchar(namespace),
             "namespace must be a single non-empty string")

  .wb_with_mutation_context(bundle = bundle, route = "ingestion", code = {
  old_transaction_option <- getOption("scworkbench.registry_replay_transaction_open")
  options(scworkbench.registry_replay_transaction_open = TRUE)
  on.exit(options(scworkbench.registry_replay_transaction_open = old_transaction_option), add = TRUE)
  DBI::dbWithTransaction(bundle$con, {
  source_content_sha256 <- source_content_sha256 %||% .wb_prov_sha256_object(sets)
  set_names <- as.character(nms)
  out <- vector("list", length(set_names))
  for (i in seq_along(set_names)) {
    nm <- set_names[[i]]
    ids <- unique(as.character(sets[[i]] %||% character(0)))
    ids <- ids[nzchar(ids)]

    wb_feature_set_replace(
      bundle = bundle,
      feature_set = nm,
      matrix_id = matrix_id,
      feature_ids = ids,
      created_by = created_by,
      strict = strict,
      namespace = namespace,
      organism = organism,
      source_id = nm,
      source_version = source_version,
      origin = origin,
      source_content_sha256 = source_content_sha256,
      is_readonly = is_readonly
    )

    row <- wb_feature_set_info(bundle, feature_set = nm, matrix_id = matrix_id)
    out[[i]] <- if (nrow(row)) row[1, , drop = FALSE] else data.frame(feature_set = nm, matrix_id = matrix_id)
  }

  result <- do.call(rbind, out)
  .wb_record_declared_ingestion(
    bundle = bundle, transaction_name = "feature_set_import_list",
    source = namespace, created_by = created_by,
    additional_outputs = list(registry_manifest = wb_prim_obs_table(
      result, table_type = "feature_set_import_manifest", entity_kind = "feature_set"
    )), transaction_open = TRUE
  )
  result
  })
  })
}

#' Retract A Feature Set
#'
#' Tombstone one feature set on one matrix, or on all matrices when
#' `matrix_id = NULL`. Membership and provenance remain available as history.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param feature_set Feature-set name.
#' @param matrix_id Optional matrix id. When `NULL`, delete this set across all
#'   matrices.
#'
#' @return Invisibly returns a small summary list describing the deletion.
#'
#' @export
wb_feature_set_delete <- function(bundle, feature_set, matrix_id = NULL) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_assert_mutation_context(bundle = bundle, action = "Feature-set registry mutation",
    allowed = c("assembly", "session_execution", "promotion", "ingestion"),
    replacement = "a registered feature-set operation through wb_session_run_op() and promotion")
  .wb_assert(is.character(feature_set) && length(feature_set) == 1 && nzchar(feature_set), "feature_set invalid")

  con <- bundle$con
  .wb_ensure_feature_set_tables(con)

  if (!is.null(matrix_id)) .wb_assert(is.character(matrix_id) && length(matrix_id) == 1 && nzchar(matrix_id), "matrix_id invalid")
  .wb_entity_lifecycle_migrate(bundle)
  targets <- if (is.null(matrix_id)) {
    DBI::dbGetQuery(con, "SELECT feature_set, matrix_id FROM feature_sets WHERE feature_set = ?;", params = list(feature_set))
  } else {
    DBI::dbGetQuery(con, "SELECT feature_set, matrix_id FROM feature_sets WHERE feature_set = ? AND matrix_id = ?;", params = list(feature_set, matrix_id))
  }
  for (i in seq_len(nrow(targets))) {
    eid <- .wb_feature_set_entity_id(targets$feature_set[i], targets$matrix_id[i])
    state <- wb_entity_lifecycle(bundle, "feature_set", eid)$lifecycle_state[1] %||% "current"
    if (state %in% c("current", "ephemeral")) {
      wb_entity_retract(bundle, "feature_set", eid, reason = "Retracted through wb_feature_set_delete().")
    }
  }
  .wb_journal_registry_mutation(
    bundle, "feature_set", "delete",
    key = list(feature_set = feature_set, matrix_id = matrix_id)
  )
  invisible(list(feature_set = as.character(feature_set), matrix_id = as.character(matrix_id), action = "retracted", n = nrow(targets)))
}
