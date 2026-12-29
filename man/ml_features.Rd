\name{ml_features}
\alias{ml_features}
\title{Build ML features for direction prediction}
\description{
Technical features from the stock's own OHLCV plus market features
from the SSE Composite and CSI 300, all known at close of day t.
Target column \code{fwd} is the H-day forward return (NA for the
last H rows); it is a label, never a feature.
}
\usage{
ml_features(df, idx, hs300, H = 20)
}
\arguments{
\item{df}{OHLCV data.frame from stk_history().}
\item{idx}{index data.frame from stk_index("sh000001").}
\item{hs300}{index data.frame from stk_index("sh000300").}
\item{H}{forecast horizon in trading days.}
}
\value{
data.frame with date, close, features and fwd.
}
