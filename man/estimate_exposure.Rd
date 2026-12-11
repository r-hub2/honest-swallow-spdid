\name{estimate_exposure}
\alias{estimate_exposure}
\title{Estimate a static JRS treatment and exposure specification}
\description{Fits a single explicitly selected static exposure model using
\code{fixest::feols}, preserving sample provenance. Does not automatically
select models, alter spatial mappings, report inference, or interpret causal
support.}
\usage{
estimate_exposure(design, outcome, model, fixed_effects,
  controls = character(), sample = NULL, weights = NULL)
}
\arguments{
  \item{design}{An \code{exposure_design} with exposure already attached.}
  \item{outcome}{Name of finite numeric outcome column.}
  \item{model}{Explicit selection: \code{no_exposure}, \code{restricted}, or
  \code{unrestricted}. No silent model selection.}
  \item{fixed_effects}{Explicit vector of fixed-effect columns. The JRS/ULEZ
  benchmark uses \code{c("code", "month")}.}
  \item{controls}{Additional numeric covariate column names, default none.}
  \item{sample}{Logical inclusion vector of full panel length, name of a logical
  column, or NULL for all observations. Incomplete included rows cause errors.}
  \item{weights}{Positive numeric vector of full panel length, numeric column
  name, or NULL for equal weights.}
}
\details{The unrestricted model is
\deqn{Y_{it}=\mu_i+\delta_t+X_{it}'\gamma+\beta^d D_{it}+\beta^t D_{it}S_{it}+\beta^u(1-D_{it})S_{it}+\epsilon_{it}.}
The restricted model replaces the last two terms with a single common
exposure slope \eqn{\beta^r S_{it}}. The no-exposure model uses own treatment
only. Full-rank regressors and exact sample size are enforced; fixed-effect
singletons and any other silently discarded rows result in an error. The
underlying \code{fixest} object is retained for later calls to
\code{exposure_inference()}.}
\value{An \code{exposure_fit} with \code{estimation$model_object}, standardized
\code{estimation$coefficients}, actual \code{sample_rows} and \code{sample_keys}.
The \code{effects} and \code{inference} blocks remain empty until the
researcher requests inference or conditional effects.}
\examples{
\dontrun{
# with_exposure must be an exposure_design produced by add_exposure()
fit <- estimate_exposure(with_exposure, outcome = "log_y",
                         model = "unrestricted",
                         fixed_effects = c("code", "month"))
fit$estimation$coefficients
}
}
