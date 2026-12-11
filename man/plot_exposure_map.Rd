\name{plot_exposure_map}
\alias{plot_exposure_map}
\title{Prepare or draw a static geographic map of exposure}
\usage{
plot_exposure_map(object, geometry = NULL, geometry_id = NULL,
  type = "exposure", time = NULL, values = NULL, draw = TRUE,
  main = NULL)
}
\arguments{
\item{object}{An exposure_design with attached exposure, or an exposure_map.}
\item{geometry}{Optional sf object or readable vector spatial file path.}
\item{geometry_id}{Explicit geographic receiver ID column, when geometry is provided.}
\item{type}{One of \code{"exposure"}, \code{"states"}, \code{"treatment"},
\code{"connectivity"}, or \code{"support"}.}
\item{time}{Single period to map for treatment/exposure/states; required for multi-period designs.}
\item{values}{For support maps, an explicitly supplied named finite numeric vector; the function never computes or selects identifying support automatically.}
\item{draw}{Draw the static map immediately (TRUE) or only return the joined data.}
\item{main}{Optional map title.}
}
\description{Joins existing exposure results to optional geographic data by explicit
IDs. This is a descriptive visualization layer; it never modifies the W matrix,
treatment or exposure classification. Uses sf and base R graphics when requested.}
\value{An sf object with \code{spdid_value} and a \code{spdid_join} attribute;
invisible when draw is TRUE.}
\details{A missing receiver geometry produces a warning and is recorded in
\code{spdid_join}; excess geometries are retained with missing values. Geographic
files are read through sf/GDAL, so KMZ support depends on available drivers.}
