## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----synthetic, eval=TRUE-----------------------------------------------------
library(spdid)
stopifnot(requireNamespace("fixest", quietly = TRUE))
workflow_path <- system.file("validation", "I7_02_SYNTHETIC_WORKFLOW.R",
                             package = "spdid", mustWork = TRUE)
workflow_env <- new.env(parent = baseenv())
sys.source(workflow_path, envir = workflow_env)
example <- workflow_env$spdid_i7_synthetic_workflow()
stopifnot(example$fit$estimation$nobs == 96L)
knitr::kable(example$coefficient_table)

## ----support, eval=TRUE-------------------------------------------------------
stopifnot(inherits(example$support, "exposure_support"))
print(class(example$support))

## ----inference, eval=TRUE-----------------------------------------------------
knitr::kable(example$wald)
knitr::kable(example$conditional_effects)

## ----session, eval=TRUE-------------------------------------------------------
cat("spdid:", as.character(utils::packageVersion("spdid")), "\n")
print(R.version.string)

