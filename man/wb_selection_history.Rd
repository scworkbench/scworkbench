\name{wb_selection_history}
\alias{wb_selection_history}
\title{Inspect the exact membership and source of a named selection}
\usage{
wb_selection_history(bundle, set, matrix_id = NULL)}
\arguments{
\item{bundle}{Open bundle.}
\item{set}{Name of the selection. Cell names accept the set: prefix.}
\item{matrix_id}{Matrix identifier for a feature set, otherwise NULL.}
}
\value{List of revisions from latest through its parents. Older bundles without recorded revisions return an empty list.}
\description{Inspect the exact membership and source of a named selection.}
