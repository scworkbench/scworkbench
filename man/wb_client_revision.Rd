\name{wb_client_revision}
\alias{wb_client_revision}
\title{Detect changes to a retained result catalogue}
\usage{wb_client_revision(bundle)}
\arguments{\item{bundle}{Open scworkbench bundle.}}
\description{Read a connection-local revision for retained registry metadata.}
\value{An opaque token to compare using \code{identical()}, or \code{NULL} when
the caller must read again. Never persist tokens or use them to validate
external files or staged data.}
