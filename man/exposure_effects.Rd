\name{exposure_effects}
\alias{exposure_effects}
\title{Conditional effects at explicitly specified exposure levels}
\usage{
exposure_effects(
  fit, s, population,
  scale = c("log_points", "percent_exact"),
  outcome_is_log = FALSE,
  include_delta_D = FALSE,
  support_radius = 0
)
}
\arguments{
\item{fit}{An exposure_fit after exposure_inference().}
\item{s}{Finite nonnegative exposure values selected by the researcher.}
\item{population}{Explicit descriptive reference population for s.}
\item{scale}{Log points or exact percent transformation.}
\item{outcome_is_log}{Must be TRUE when converting log effects to percent.}
\item{include_delta_D}{Logical, default FALSE. In the unrestricted model,
add the treated-minus-untreated contrast at the same observed exposure level.
Default FALSE preserves the original results.}
\item{support_radius}{Finite nonnegative exposure radius used only for the
local descriptive support counts when include_delta_D=TRUE. Default zero
counts exact observed exposure values. No observation is selected or dropped.}
}
\description{Computes tau_11(s), tau_01(s), or restricted tau_11,R(s)
with SE, p, and CI from the joint covariance. For the unrestricted model,
include_delta_D=TRUE additionally computes delta_D(s)=beta_d+s*(beta_t-beta_u)
using the full joint covariance. Zero-exposure exact-zero spillover returns
an undefined p value rather than a false significance claim.}
\details{The percent scale applies 100*(exp(x)-1) for the point and
CI endpoints, with delta-method SE 100*exp(x)*SE. For delta_D(s), its variance
includes 2*s*(Cov(D,DS)-Cov(D,US)) and -2*s^2*Cov(DS,US), as well as all
three marginal variances. Standard errors and confidence intervals retain
the original inference convention (t, normal, or JRS 1.96). For the same-s
contrast, support is computed only on the effective estimation sample,
without dropping observations. The overlap of observed exposure ranges
(minimum/maximum within D=0 and D=1) is a necessary descriptive condition,
not sufficient for overlap in a continuous treatment-exposure distribution.
Local counts within support_radius are additional descriptive evidence;
with radius zero they count exact matches and are often zero for continuous
exposure. A warning flags requested levels outside the common range; the
estimate remains in the results. No causal identification or aggregate
policy effect is certified by this diagnostic. An exact match at an exposure
value may still be supported by very few distinct units; the researcher
should assess the counts, not just the Boolean support flags.}
\value{A copy of fit with effects$results for each supplied s. When
include_delta_D=TRUE, the usual results columns are unchanged and effect
"delta_D" is added for each s; effects$delta_D_support contains sample-
aligned group ranges, counts of observations and distinct physical units,
local counts and distances, common-range and local-match flags.}
