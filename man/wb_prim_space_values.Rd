\name{wb_prim_space_values}
\alias{wb_prim_space_values}
\alias{wb_prim_space_2d_values}
\title{Create an owned computed space}
\usage{
wb_prim_space_values(values, cell_ids = rownames(values), meta = list())
wb_prim_space_2d_values(values, cell_ids = rownames(values), meta = list())
}
\arguments{
\item{values}{Finite real matrix with cells in rows and uniquely labelled dimensions in columns.}
\item{cell_ids}{Unique ordered cell identifiers.}
\item{meta}{Scientific metadata.}
}
\description{Native ABI7 writers allocate the space identity and publish the computed coordinates through the existing space materializer. Register input foundations with \code{wb_add_space()} before passing a space reference. The 2D constructor requires exactly two dimensions.}
\value{An owned computed \code{wb_primitive}.}
