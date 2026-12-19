\name{wb_decision_candidates}
\alias{wb_decision_candidates}
\title{Find later retained results relevant to current decisions}
\usage{wb_decision_candidates(bundle)}
\arguments{\item{bundle}{Open bundle.}}
\value{Data frame with decision ID, evidence label, original and candidate
result keys and operation. No result payloads are read.}
\description{Compares direct evidence with later commits of the same operation, output,
primitive and nonempty set of named input entities. Parameters may differ.
These candidates are advisory. A preserved branch is excluded only for
the specific decision and pair of entities reviewed.}
