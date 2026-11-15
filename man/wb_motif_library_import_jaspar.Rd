\name{wb_motif_library_import_jaspar}
\alias{wb_motif_library_import_jaspar}
\title{Import JASPAR Motifs Into The Registry}
\usage{
wb_motif_library_import_jaspar(
  bundle,
  motif_library,
  jaspar_pkg = "JASPAR2020",
  species = NULL,
  collection = "CORE",
  motif_ids = NULL,
  motif_names = NULL,
  organism = NULL,
  genome_build = NULL,
  description = NULL,
  created_by = NULL,
  tax_group = NULL,
  all_versions = FALSE,
  key_namespace = NULL
)
}
\arguments{
\item{bundle}{Open \code{scworkbench_bundle}.}

\item{motif_library}{Canonical engine key for the library.}

\item{jaspar_pkg}{Installed JASPAR data package name.}

\item{species}{Optional JASPAR species filter (taxon IDs or names). One nonempty value is required when supplied.}

\item{tax_group}{Optional JASPAR taxonomic group filter, e.g. \code{"vertebrates"}. One nonempty value is required when supplied. Supplied species and tax_group filters intersect; at least one is required.}

\item{key_namespace}{Optional nonempty engine-key namespace. Keys become namespace::ID_name. Use distinct namespaces for overlapping libraries. External JASPAR IDs and profile payloads remain unchanged.}

\item{all_versions}{Logical scalar. FALSE selects globally latest JASPAR profile versions; TRUE retains all matching versions.}

\item{collection}{JASPAR collection filter.}

\item{motif_ids}{Optional exact JASPAR motif ids to retain.}

\item{motif_names}{Optional motif names to retain.}

\item{organism}{Optional organism label for the library row.}

\item{genome_build}{Optional genome-build label for the library row.}

\item{description}{Optional description.}

\item{created_by}{Optional author tag.}
}
\value{
Invisibly returns a small summary list.
}
\description{
Convenience importer for populating a motif library from an installed JASPAR
data package.
}

\details{
Motif IDs, PFMs and source experimental-species tags are preserved. A library's
organism/build labels describe its intended analysis use; they do not relabel
profile experiments. The effective query, installed package versions and selected
motif IDs are retained in the typed registry_manifest provenance artifact.
Motif keys are global engine identities. Importing a key already owned by another
library is rejected atomically; use an explicit distinct key_namespace rather
than moving existing motifs. Existing calls with NULL retain ID_name keys.
Latest versions are selected globally by JASPAR before any optional motif ID/name
postfilter. A species filter can therefore omit older profiles whose latest
version is associated with a different experimental species.
}
