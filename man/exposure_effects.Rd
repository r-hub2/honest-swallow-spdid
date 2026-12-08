\name{exposure_effects}
\alias{exposure_effects}
\title{Conditional effects at explicitly specified exposure levels}
\usage{
exposure_effects(
  fit, s, population,
  scale = c("log_points", "percent_exact"),
  outcome_is_log = FALSE
)
}
\arguments{
\item{fit}{An exposure_fit with I5 inference.}
\item{s}{Finite nonnegative exposure values selected by the researcher.}
\item{population}{Explicit descriptive reference population for s.}
\item{scale}{Log points or exact percent transformation.}
\item{outcome_is_log}{Must be TRUE when converting log effects to percent.}
}
\description{Computes tau_11(s), tau_01(s) or restricted tau_11,R(s) with SE, p, and CI from the joint covariance. Zero-exposure exact-zero spillover returns an undefined p value rather than a false significance claim.}
\details{The percent scale applies 100*(exp(x)-1) for point and CI endpoints, with delta-method SE 100*exp(x)*SE. Not an aggregate policy effect.}
\value{A copy of fit with effects$results for each supplied s.}
