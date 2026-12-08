\name{exposure_tests}
\alias{exposure_tests}
\title{Test equality of treated and untreated spatial-exposure slopes}
\usage{exposure_tests(fit)}
\arguments{\item{fit}{An unrestricted I5-inferred exposure_fit.}}
\description{One-df Wald test H0 beta_t=beta_u using the complete joint covariance including the cross-term, with a two-sided Student-t p-value. Non-rejection is not equivalence.}
\value{A copy of fit with inference$tests$equal_exposure_slopes.}
