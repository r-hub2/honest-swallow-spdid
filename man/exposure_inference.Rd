\name{exposure_inference}
\alias{exposure_inference}
\title{Compute covariance-based inference for an exposure fit}
\usage{
exposure_inference(fit, cluster = NULL, ssc = NULL, level = 0.95,
                   ci_method = c("t", "normal", "jrs_1.96"))
}
\arguments{
\item{fit}{An exposure_fit estimated by estimate_exposure().}
\item{cluster}{NULL for the original physical observation unit or one/two cluster column names.}
\item{ssc}{Optional fixest::ssc() object; NULL pins the standard fixest corrections.}
\item{level}{Confidence level in (0,1).}
\item{ci_method}{Student-t, normal-quantile, or JRS 1.96 for 95 percent.}
}
\description{Computes complete joint covariance and clustered coefficient inference via \code{fixest}, without refitting point estimates.}
\details{Default SSC uses K.adj=TRUE, K.fixef="nonnested", G.adj=TRUE, G.df="min", t.df="min", K.exact=FALSE. All p-values use fixest's cluster-t convention. Confidence interval method changes endpoints only. Two-way clustering must be explicitly requested. No causal-adequacy assertion is made.}
\value{A new \code{exposure_fit} with \code{inference$vcov}, \code{inference$coefficients}, \code{inference$df_t} and cluster metadata.}
\examples{
# Call on an exposure_fit estimated with estimate_exposure().
}
