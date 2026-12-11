\name{diagnose_support}
\alias{diagnose_support}
\title{Diagnose raw, distributional and identifying support of exposure designs}
\description{Reports treatment-exposure support without estimating a causal
model or automatically selecting control groups.}
\usage{
diagnose_support(design,
  level = c("raw", "distribution", "identifier", "effective"),
  specification = NULL, rare_n = 5L,
  quantile_probs = c(0, 0.05, 0.25, 0.5, 0.75, 0.95, 1),
  overlap_probs = c(0.05, 0.95),
  tol = 1e-10, max_dense_bytes = 512 * 1024^2,
  backend = c("dense", "scalable", "auto"),
  tol_fe = 1e-10, rank_tol = 1e-10,
  fe_max_iter = 5000L, max_sparse_nnz = 5e7)
}
\arguments{
  \item{design}{An \code{exposure_design} with exposure already attached by \code{add_exposure()}.}
  \item{level}{\code{raw}, \code{distribution}, \code{identifier}, or \code{effective}. Higher levels include preceding diagnostics.}
  \item{specification}{For identifier/effective: explicit list with \code{model} (unrestricted, restricted, no_exposure), \code{fixed_effects}, \code{outcome}, optional numeric \code{controls}, \code{sample} (logical vector or logical column name), and \code{weights} (numeric vector/column name). No rows are dropped silently.}
  \item{rare_n}{Descriptive rare-cell threshold; never filters data.}
  \item{quantile_probs}{Probabilities for unconditional and positive-S distributions.}
  \item{overlap_probs}{Lower and upper quantiles for positive-S overlap.}
  \item{tol}{Relative numerical threshold for identification by FWL residual energy.}
  \item{max_dense_bytes}{Nominal maximum bytes of the dense FWL design matrix. In dense mode an excess triggers an error rather than an approximation. This is not a peak RAM measurement.}
  \item{backend}{One of \code{dense} (default and historical semantics), \code{scalable} (weighted FE absorption plus sparse/graph-based rank), or \code{auto} (switch to scalable when the nominal dense limit is exceeded).}
  \item{tol_fe}{Tolerance for iterative FE absorption with the scalable backend.}
  \item{rank_tol}{Sparse QR tolerance used with three or more fixed effects.}
  \item{fe_max_iter}{Maximum FE absorption iterations, scalable backend.}
  \item{max_sparse_nnz}{Maximum number of nonzeros allowed to construct a sparse FE rank matrix for three or more FE dimensions; sparse QR may still require extra working memory.}
}
\value{An \code{exposure_support} object with raw, distribution, residualized and effective components. Unidentified support and undefined effective sizes are \code{NA}, not zero.}
\details{For each component, the FWL residual is calculated against fixed effects,
controls, and all OTHER model regressors using the selected observations and
weights. \code{q_i} is based on physical units; for weighted models the
contribution uses \code{w_it * residual_it^2}. \code{N_eff} measures concentration
and does not adjust standard errors or verify causal identification.
The scalable backend requires suggested packages \code{fixest} and \code{Matrix}.
No rows are silently removed; in particular, weights must be finite and
strictly positive on the explicitly selected sample. Sparse QR with three or
more fixed-effect dimensions can still require significant memory. The
\code{auto} strategy is based on nominal design size, not observed peak RAM.
For scalable identifying diagnostics, implementation metadata are retained as
an attribute named \code{g2_backend_diagnostics}; the legacy output
components and the default dense behavior are preserved. Distinct physical
unit concentration is an algebraic summary, not effective cluster degrees
of freedom or a guarantee of causal identification.}
\examples{
p <- data.frame(id = rep(c("A", "B"), each = 2),
                t = rep(2020:2021, times = 2), D = c(0, 1, 0, 0))
W <- matrix(c(0, 1, 1, 0), 2, byrow = TRUE)
d <- exposure_design(p, "id", "t", "D")
m <- exposure_map(W, c("A", "B"), c("A", "B"),
                  mechanism = "synthetic", justification = "example")
x <- add_exposure(d, m)
diagnose_support(x, level = "raw")
}
