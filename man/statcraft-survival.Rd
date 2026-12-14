\name{kaplan_meier}
\alias{kaplan_meier}
\alias{rmst}
\title{Kaplan-Meier Survival and Restricted Mean}
\description{
Computes the Kaplan-Meier product-limit curve at observed event times and
integrates it through a supported follow-up horizon.
}
\usage{
kaplan_meier(time, event)
rmst(time, event, tau)
}
\arguments{
  \item{time}{Finite nonnegative observed follow-up times.}
  \item{event}{A vector of 1 for observed events and 0 for right censoring.}
  \item{tau}{Positive integration horizon no later than the largest observed
  follow-up time.}
}
\value{
\code{kaplan_meier} returns a data frame with event time, risk set, tied event
count, survival estimate and Greenwood variance. Variance is \code{NA} when
the risk set is exhausted at an event time. \code{rmst} returns a scalar area.
}
\details{
Censorings at an event time are included in the risk set for that event time.
No survival extrapolation beyond \code{tau} is performed.
}
\examples{
kaplan_meier(c(1, 2, 2, 3), c(1, 1, 0, 1))
rmst(c(1, 2, 2, 3), c(1, 1, 0, 1), tau = 2.5)
}
