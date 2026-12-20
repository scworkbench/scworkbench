\name{wb_feature_set_register}
\alias{wb_feature_set_register}
\title{Register a named feature selection on an open bundle}
\usage{
wb_feature_set_register(bundle, feature_set, matrix_id, feature_ids,
  recipe = NULL, parent_set = NULL, created_by = NULL,
  description = NULL, origin = NULL)
}
\arguments{
\item{bundle}{Open writable bundle.}
\item{feature_set}{Name to register.}
\item{matrix_id}{Owning matrix.}
\item{feature_ids}{Ordered member IDs.}
\item{recipe}{Executable recipe. Use \code{list(type="ranked", ranking=wb_ref_artifact(id, output))} to take selected rows in rank order, or add \code{n} to take the first n ranks. Use \code{list(type="exclude", ids=...)} to exclude IDs from a parent.}
\item{parent_set}{Existing parent name for a revision.}
\item{created_by}{Author. Defaults to the current account.}
\item{description}{Optional rationale.}
\item{origin}{Derived for executable recipes, manual otherwise.}
}
\value{Registered feature set metadata.}
\description{Persist a named feature selection, including on reopened bundles. To consume its membership in order, use \code{feature_ids=wb_ref_feature_set(matrix_id, feature_set)} on operations exposing a character-vector feature parameter. For external libraries use \code{wb_feature_set_import_table} or \code{wb_feature_set_import_list}.}
