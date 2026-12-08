\name{add_exposure}
\alias{add_exposure}
\title{Attach known treatment exposure and four states to a design}
\usage{
add_exposure(design, map, name = "benchmark",
  exposure_threshold = 0, replace = FALSE, source_treatment = NULL)
}
\arguments{
\item{design}{An \code{exposure_design} object.}
\item{map}{An \code{exposure_map} object.}
\item{name}{Mapping name (default \code{"benchmark"}).}
\item{exposure_threshold}{Nonnegative threshold for the binary exposure indicator.}
\item{replace}{Explicitly replace previously attached exposure in a new object.}
\item{source_treatment}{Optional \code{data.frame} with columns \code{source_id},
\code{period}, \code{D}, providing fully known source-period treatment when
outcome data are unbalanced. Values must agree with observed treatment in the
input panel.}
}
\description{Computes \code{S_it = W D_t} using explicit source and receiver
IDs, constructs the four treatment-exposure states 00, 01, 10 and 11 and
attaches them to a new copy of the design. Unknown source-period treatment is
an error rather than being coded as untreated. No causal control group is
selected by this operation.}
\value{A new \code{exposure_design} object.}
\examples{
d <- data.frame(id = c("A", "B"), period = c(2020L, 2020L), D = c(1, 0))
design <- exposure_design(d, "id", "period", "D")
W <- matrix(c(0, 1, 1, 0), 2)
map <- exposure_map(W, c("A", "B"), c("A", "B"),
  mechanism = "synthetic links", justification = "Known links")
new_design <- add_exposure(design, map)
print(new_design$exposure$states)
}
