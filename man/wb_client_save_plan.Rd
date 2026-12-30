\name{wb_client_save_plan}
\alias{wb_client_save_plan}
\alias{wb_client_save}
\alias{wb_client_release}
\title{Preview and publish selected session results}
\usage{
wb_client_release(session)
wb_client_save_plan(bundle, session, outputs = NULL)
wb_client_save(bundle, session, outputs, name_prefix = NULL, description = NULL)
}
\arguments{
\item{bundle}{Writable source bundle.}
\item{session}{Active durable session.}
\item{outputs}{List of run-qualified terminal selectors. A null preview selects all pending terminals.}
\item{name_prefix,description}{Optional artifact metadata.}
}
\description{Publish only missing bindings. Continue with the returned session while other results remain pending. Use \code{wb_client_release()} only when retiring the live client. This closes its private view and temporary graph connections without deleting the checkpoint.}
\value{A plan table or a receipt including the updated session. Release returns invisible NULL.}
