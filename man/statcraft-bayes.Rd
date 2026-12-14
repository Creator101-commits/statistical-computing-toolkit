\name{beta_posterior}
\alias{beta_posterior}
\alias{beta_predict}
\alias{shrink_normal}
\title{Conjugate Bayesian Calculations}
\description{
Beta-binomial posterior and predictive calculations and normal-normal
shrinkage with known observation and prior standard deviations.
}
\usage{
beta_posterior(successes, trials, a = 1, b = 1, alpha = 0.05)
beta_predict(successes, trials, future, draws = 1000, a = 1, b = 1)
shrink_normal(means, n, sigma = 1, mu = 0, tau = 1)
}
\arguments{
  \item{successes}{Observed successes, a nonnegative integer count.}
  \item{trials}{Observed trials, a nonnegative integer count.}
  \item{future}{Future trial count for posterior prediction.}
  \item{draws}{Number of predictive draws.}
  \item{a, b}{Positive Beta prior shape parameters.}
  \item{alpha}{Two-sided posterior tail probability for the credible interval.}
  \item{means}{Finite group sample means.}
  \item{n}{Positive integer sample size, scalar or one per group.}
  \item{sigma}{Known observation standard deviation.}
  \item{mu}{Known prior mean.}
  \item{tau}{Known positive prior standard deviation.}
}
\value{
\code{beta_posterior} returns updated shapes, mean, variance and equal-tailed
credible bounds. \code{beta_predict} returns simulated future success counts.
\code{shrink_normal} returns a data frame of posterior means and variances.
}
\details{
The interval from \code{beta_posterior} is a Bayesian credible interval.
Predictive draws use the current R random-number stream.
}
\examples{
beta_posterior(3, 5)
shrink_normal(c(0, 2), n = c(1, 4))
}
