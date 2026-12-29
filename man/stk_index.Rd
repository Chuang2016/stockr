\name{stk_index}
\alias{stk_index}
\title{Fetch index daily history (Sina)}
\description{
Unlike stk_history(), the symbol is used verbatim, so index codes
such as "sh000001" (SSE Composite) are not remapped to a stock.
}
\usage{
stk_index(symbol = "sh000001", n = 1000)
}
\arguments{
\item{symbol}{exchange-prefixed index symbol.}
\item{n}{number of recent trading days.}
}
\value{
data.frame(date, close, volume), oldest first.
}
