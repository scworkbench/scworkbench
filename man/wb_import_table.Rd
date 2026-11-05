\name{wb_import_table}
\alias{wb_import_table}
\title{Admit A Typed Ground Table And Return Its Durable Reference}
\usage{
wb_import_table(bundle, table, artifact_id, source_identity,
  key_columns = character(), on_duplicate = c("error", "reuse"),
  created_by = NULL)
}
\arguments{
\item{bundle}{Writable bundle.}
\item{table}{Native typed obs_table or feature_table with ordinary scalar columns.}
\item{artifact_id}{Stable caller-chosen nonempty artifact ID of up to 256 bytes, without control characters.}
\item{source_identity}{Nonempty declaration accepted by wb_source_preflight.}
\item{key_columns}{Ordered optional key columns; missing or duplicate keys error.}
\item{on_duplicate}{Default error; explicit reuse requires identical content, attribution and keys, with stored content verification. Never overwrites.}
\item{created_by}{Optional importing actor.}
}
\value{A wb_ref_artifact reference to output source_table.}
\description{Admit externally supplied ground data once through native typed table storage. Records an honest ingestion producer, not a registered scientific computation. No cells, feature sets or analytical operation are required.}
\details{Both table kinds preserve ordinary column types, row order, finite double precision, typed missing values and signed double zero. Feature tables require feature_id. Attributed, list and matrix columns are outside this admission contract. Upstream derivation is not engine-verified.

Use the same artifact IDs and available typed values to publicly prepare a source-only target replay destination. Missing source rows are never reconstructed from summaries or hashes. Source declarations support local/in-memory sources without invented accessions.

Payload and provenance commit in one SQL transaction. The manifest refresh follows commit under the same writer lock, as in other ingestion routes. If refresh fails after commit, explicit identical reuse refreshes it without rewriting rows.}
\seealso{\code{\link{wb_prim_obs_table}}, \code{\link{wb_prim_feature_table}}, \code{\link{wb_source_input}}, \code{\link{wb_target_execute_plan}}}
