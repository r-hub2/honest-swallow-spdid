\name{validate_exposure_map}
\alias{validate_exposure_map}
\title{Validate an exposure mapping container}
\usage{validate_exposure_map(object)}
\arguments{\item{object}{An S3 exposure_map object.}}
\description{Checks dimensions, IDs, numerical validity, self-exposure and
  declared row normalization. The public construction interface is an I2 deliverable.}
\value{Invisible TRUE on success; otherwise an error.}
