\name{ml_direction}
\alias{ml_direction}
\title{ML 20-day direction probability with walk-forward validation}
\description{
Logistic regression on technical + market features predicting whether
the H-day forward return is positive. Validation is an expanding-window
walk-forward with an H-day purge between train and test (no
label-overlap leakage); the reported probability is from a final refit
on all labelled data applied to the latest row. This is a weak ranking
signal (pooled OOS AUC about 0.52 on the author's holdings,
2026-12-29), not a trading rule.
}
\usage{
ml_direction(code, H = 20, n = 1000, folds = 5)
}
\arguments{
\item{code}{6-digit stock code.}
\item{H}{forecast horizon in trading days.}
\item{n}{history length to fetch.}
\item{folds}{number of walk-forward test folds.}
}
\value{
list(code, H, date, prob_up, oos_auc, oos_acc, base_rate, oos_n, coef)
where coef is the full-sample glm coefficient table.
}
\examples{
\dontrun{
ml_direction("601669")
}
}
