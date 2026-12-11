\name{spdid-package}
\alias{spdid}
\alias{spdid-package}
\docType{package}
\title{spdid: Spatial exposure designs for static difference-in-differences}
\description{Builds researcher-specified treatment-exposure designs with fixed spatial
  weight matrices, documents sample and identifying-support diagnostics,
  estimates three static fixed-effect specifications and provides clustered
  conditional-effect inference.}
\details{Core workflow: \code{exposure_design()}, \code{exposure_map()},
  \code{add_exposure()}, \code{diagnose_support()}, \code{estimate_exposure()},
  \code{exposure_inference()}, \code{exposure_tests()} and \code{exposure_effects()}.
  The scalable FWL diagnostic backend is opt-in (or selected by \code{backend="auto"});
  the historical default is \code{backend="dense"}. The optional same-exposure
  contrast \eqn{\Delta_D(s)=\beta^d+s(\beta^t-\beta^u)} requires an
  unrestricted model and \code{include_delta_D=TRUE}. Descriptive support and
  algebraic identifying variation do not establish causal identification.
  External London ULEZ data are not bundled. This version does not implement
  dynamic estimators, spatial HAC or automatically selected exposure mappings.
  This source tree is a development candidate; publication depends on separate
  validation and release decisions.}
\references{Chagas (2026), \emph{Journal of Regional Science},
  \doi{10.1111/jors.70105}.}
