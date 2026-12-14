\name{statcraft-inference}
\alias{sample_summary}
\alias{effect_size}
\alias{mean_test}
\alias{prop_test}
\alias{permutation_test}
\alias{bootstrap_ci}
\alias{adjust_p}
\alias{two_arm_power}
\alias{arm_size}
\title{Core Inference and Design Calculations}
\description{
Compact base R implementations of descriptive summaries, two-sample effect
sizes and tests, a pooled two-proportion z test, permutation and bootstrap
procedures, multiple-testing adjustments, and equal-allocation two-arm power.
}
\usage{
sample_summary(x)
effect_size(x, y)
mean_test(x, y = NULL, paired = FALSE, mu = 0, alpha = 0.05)
prop_test(x, n, alpha = 0.05)
permutation_test(x, y, B = 999)
bootstrap_ci(x, B = 999, method = "percentile", alpha = 0.05)
adjust_p(p, method = "holm")
two_arm_power(n, delta, sd = 1, alpha = 0.05)
arm_size(delta, sd = 1, power = 0.8, alpha = 0.05)
}
\arguments{
  \item{x}{A finite sample, success counts, or p-value vector as appropriate.}
  \item{y}{A second finite sample.}
  \item{n}{Sample sizes or trial totals.}
  \item{paired}{Whether the two samples are paired.}
  \item{mu}{Null mean or contrast.}
  \item{alpha}{Two-sided significance level.}
  \item{B}{Number of Monte Carlo permutations or bootstrap replicates.}
  \item{method}{Interval or p-value adjustment method.}
  \item{p}{Finite p-values in [0, 1].}
  \item{delta}{Difference in population means under the alternative.}
  \item{sd}{Common population standard deviation.}
  \item{power}{Target power.}
}
\value{
Summaries and test functions return named vectors or lists. The bootstrap
returns a named lower/upper vector. \code{arm_size} returns the minimum
per-arm integer sample size found by a bounded search.
}
\details{
\code{mean_test} uses a two-sided one-sample, paired, or Welch t statistic.
The two-proportion test uses a pooled null standard error and an unpooled Wald
confidence interval. The permutation p-value uses the plus-one correction.
Bootstrap sampling consumes R's current random-number stream. No function
changes the caller's RNG state intentionally.
}
\examples{
sample_summary(c(1, 2, 3))
mean_test(c(1, 2, 3), mu = 0)
adjust_p(c(0.01, 0.04, 0.03), "BH")
}
\seealso{\code{\link{kaplan_meier}}, \code{\link{beta_posterior}}}
