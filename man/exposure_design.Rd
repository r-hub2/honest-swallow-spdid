\name{exposure_design}
\alias{exposure_design}
\title{Create a validated treatment-exposure research design}
\usage{exposure_design(data, unit, time, treatment, first_treat = NULL,
  treatment_unit = unit, treatment_path = "absorbing", time_frequency = NULL,
  provenance = list())}
\arguments{
\item{data}{Panel data.frame; not modified in place.}
\item{unit}{Name of the observation-unit ID column.}
\item{time}{Name of the time column (Date, POSIXt, or numeric).}
\item{treatment}{Name of the known 0/1 treatment column.}
\item{first_treat}{Optional name of a first-treatment cohort column.}
\item{treatment_unit}{Name of the treatment assignment unit ID column; defaults to unit.}
\item{treatment_path}{Either \code{"absorbing"} or \code{"reversible"}.}
\item{time_frequency}{Optional supplied period-frequency description.}
\item{provenance}{Optional metadata list.}
}
\description{Constructs an S3 exposure_design with structural validation of
  the research design. Spatial exposure is computed separately by
  \code{add_exposure()} using an explicitly declared \code{exposure_map}.}
\value{An \code{exposure_design} S3 object.}
\details{The constructor rejects duplicate unit-period keys, contradictory
  treatment values at assignment-unit-period level, and reversals in absorbing
  treatment. Panel gaps are allowed. A unit never treated during the observed
  window is not automatically certified never-treated outside that window.}
\examples{
panel <- data.frame(id = rep(c("A", "B"), each = 3),
                    year = rep(2020:2022, 2),
                    D = c(0, 1, 1, 0, 0, 0))
x <- exposure_design(panel, "id", "year", "D")
print(x)
}
