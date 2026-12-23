\name{wb_external_import}
\alias{wb_external_import}
\alias{wb_external_adapters}
\alias{wb_external_plan}
\alias{wb_external_adopt}
\alias{wb_external_receipts}
\alias{wb_external_replay}
\title{Import a trusted capture and adopt declared external models}
\description{
Register a trusted capture, inspect the external models recognized by
activated packs, and adopt selected models with their source references.
Use the recorded receipts to review or repeat an adoption.
}
\usage{
wb_external_adapters(packages)
wb_external_import(bundle, capture, source_type, base, adapters = list(), auto = TRUE)
wb_external_plan(bundle, source_ref, capture = NULL, adapters = list())
wb_external_adopt(bundle, source_ref, selection, capture = NULL, adapters = list())
wb_external_receipts(bundle)
wb_external_replay(bundle, receipt, capture = NULL, adapters = list())
}
\arguments{
\item{packages}{Character names of loaded operation packs explicitly activated by the caller.}
\item{bundle}{An open bundle. Import, adoption and replay need writable access.}
\item{capture}{A trusted local RDS path or an R object. For later planning, adoption and replay, supply the original object or allow the registered file to be reopened.}
\item{source_type}{Source type matching the pack declaration.}
\item{base}{Trusted function of the decoded view returning named arguments for \code{wb_ingest_apply}, including named coordinate matrices for spaces. Core supplies the bundle and source identity.}
\item{adapters}{The named list returned by \code{wb_external_adapters}. The default activates none.}
\item{auto}{Whether to adopt a sole compatible plan automatically.}
\item{source_ref}{Complete registered source reference from import.}
\item{selection}{An unchanged candidate selection from import or planning.}
\item{receipt}{A retained adoption receipt.}
}
\details{
Import commits the base independently. Explicit adoption checks the capture,
recomputes plans and stages the selected closure in a temporary session.
An identical retry returns the committed receipt. Replay runs the conversion
again and compares its payload and sibling values without publishing.
The prepared reader returns \code{primary_path}, \code{read_entry},
\code{source_id} from the registered input and \code{source_sha256} computed
over the verified RDS file bytes or version 3 serialization of a memory capture.
The verified bytes identify the capture. They do not prove training history.
Only use trusted R code and trusted serialized objects.
}
\value{
Discovery returns named descriptors. Import returns base ingestion results,
source_ref, candidates, adopted count and result. Planning returns candidates.
Adoption returns status, adopted count and receipt. Receipt inspection returns
a list. Replay returns status (verified, unavailable or mismatch) and message.
}
