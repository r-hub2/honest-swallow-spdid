\name{exposure_map}
\alias{exposure_map}
\title{Import or construct a spatial exposure matrix}
\usage{
exposure_map(W = NULL, receiver_ids = NULL, source_ids = NULL,
  mechanism, normalization = "row", justification,
  direction = "receiver_from_source", self_exposure = "forbid",
  time = NULL, parameters = list(), provenance = list(),
  geometry = NULL, geometry_id = NULL, source_geometry = NULL,
  source_geometry_id = geometry_id, method = NULL, criterion = NULL,
  cutoff = NULL, lower = 0, k = NULL, power = 1, offset = 1,
  metric_crs = NULL)
}
\arguments{
\item{W}{Optional numeric matrix or Matrix sparse matrix. An existing W is authoritative.}
\item{receiver_ids,source_ids}{Unique IDs in W row/column order, or selected geographic IDs for construction.}
\item{mechanism}{Required substantive mechanism identifier.}
\item{normalization}{\code{"row"} (default) or \code{"none"}.}
\item{justification}{Required nonempty substantive justification.}
\item{direction}{Only \code{"receiver_from_source"} supported.}
\item{self_exposure}{Only \code{"forbid"} supported.}
\item{time}{Fixed W only; must be NULL.}
\item{parameters,provenance}{Optional metadata lists.}
\item{geometry}{Optional sf object or spatial path (SHP, GPKG, GeoJSON, KML, KMZ or ZIP).}
\item{geometry_id}{Required unique receiver geometry ID column when geometry is present.}
\item{source_geometry}{Optional separate source geometry, for rectangular W.}
\item{source_geometry_id}{ID column of the source geometry; defaults to \code{geometry_id}.}
\item{method}{For geographic construction: \code{"contiguity"}, \code{"distance"},
\code{"distance_band"}, \code{"k_nearest"}, or \code{"distance_decay"}.}
\item{criterion}{\code{"queen"} or \code{"rook"} for polygon contiguity.}
\item{cutoff}{Inclusive distance cutoff in metres; required for distance/ring/decay methods.}
\item{lower}{Exclusive lower distance boundary, default 0 metres.}
\item{k}{Number of closest non-self sources for k-nearest neighbors.}
\item{power,offset}{For distance decay: positive exponent and nonnegative distance offset.}
\item{metric_crs}{Optional projected CRS with metre units; necessary for lat/long geometries in distance methods.}
}
\description{The function either imports a user-specified W or constructs W using
an explicitly selected geographic method. It never selects a research mechanism or
replaces an existing W automatically. A copy of W_raw is retained. Known zero rows
remain zero under row normalization; self weights are excluded at construction
or rejected on import. Geographic operations use optional sf, Matrix and spdep.}
\value{An S3 object of class \code{exposure_map}, optionally carrying aligned sf geometry.}
\examples{
W <- matrix(c(0, 2, 1, 0), 2, byrow = TRUE)
m <- exposure_map(W, c("A", "B"), c("A", "B"),
  mechanism = "synthetic proximity", justification = "Illustrative links")
print(m)
}
