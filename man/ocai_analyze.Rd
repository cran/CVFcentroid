\name{ocai_analyze}
\alias{ocai_analyze}
\alias{ocai_validate}
\title{Validate and analyze paired OCAI profiles}
\usage{
ocai_validate(data, accept_pct = 1, rescale_pct = 5)
ocai_analyze(data, accept_pct = 1, rescale_pct = 5,
  preferred_reference = c("preferred", "now"))
}
\arguments{
  \item{data}{Data frame with unique respondent \code{ID} and numeric or
    numeric-text columns \code{An}, \code{Bn}, \code{Cn}, \code{Dn},
    \code{Ap}, \code{Bp}, \code{Cp}, and \code{Dp}. Letters correspond to
    clan, adhocracy, market, and hierarchy.}
  \item{accept_pct}{Maximum percentage deviation from 100 accepted unchanged.}
  \item{rescale_pct}{Maximum percentage deviation eligible for proportional
    rescaling to 100. Must lie between \code{accept_pct} and 10.}
  \item{preferred_reference}{Denominator for the PREFERRED balanced threshold.
    Use \code{"preferred"} for the state-specific formula or \code{"now"} to
    use the NOW mean radial length as the denominator instead.}
}
\description{Validates current and preferred scores separately and computes
individual and aggregate results using the centroid method. No files are written.}
\details{
Deviations above \code{rescale_pct} through 10 percent are marked for review.
Deviations above 10 percent and invalid scores are excluded. Both states must
pass for the respondent to enter paired analysis. The audit retains both
original totals and decisions. Coincident vectors have undefined export angles.

\code{change} reports both the sum of unrounded mean shifts (\code{M}) and the
sum of group means rounded to two decimals (\code{M_rounded_groups}).
}
\value{
\code{ocai_validate()} returns a list with accepted or rescaled \code{data}
and an \code{audit}. \code{ocai_analyze()} returns an \code{ocai_analysis}
list with \code{respondents}, \code{validation}, \code{individual_profile},
\code{subcultures} (grouped by PREFERRED classification), \code{composition},
\code{profile}, \code{positions}, \code{change}, and \code{preferred_reference}.
}
\references{If you use this method in a publication, please cite the original
article. Run \code{citation("CVFcentroid")} for the full reference and BibTeX.

Kasa, R. (2025). Humanities and Social Sciences Communications,
12, 1626. \doi{10.1057/s41599-025-05819-3}.}
\examples{
d <- data.frame(ID = 1:3,
  An = c(40, 25, 10), Bn = c(20, 25, 20),
  Cn = c(20, 25, 50), Dn = c(20, 25, 20),
  Ap = c(50, 25, 20), Bp = c(20, 25, 20),
  Cp = c(10, 25, 40), Dp = c(20, 25, 20))
result <- ocai_analyze(d)
result$composition
}
