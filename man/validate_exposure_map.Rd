\name{validate_exposure_map}
\alias{validate_exposure_map}
\title{Validate an exposure mapping container}
\usage{validate_exposure_map(object)}
\arguments{\item{object}{An S3 exposure_map object.}}
\description{Checks dimensions, IDs, numerical validity, self-exposure and
  declared row normalization. The function validates imported or geographically
  constructed mappings and never changes the chosen exposure mechanism.}
\value{Invisible TRUE on success; otherwise an error.}
