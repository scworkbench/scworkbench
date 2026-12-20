\name{wb_ref_feature_set}
\alias{wb_ref_feature_set}
\title{Refer to a registered feature membership on a feature ID parameter}
\usage{
wb_ref_feature_set(matrix_id, feature_set)}
\arguments{
\item{matrix_id}{Matrix whose feature registry owns the set.}
\item{feature_set}{Exact registered set name.}
}
\value{An explicit selection reference for a features or feature_ids character-vector argument. The session resolves IDs in registry order.}
\description{Refer to a registered feature membership on a feature ID parameter.}
