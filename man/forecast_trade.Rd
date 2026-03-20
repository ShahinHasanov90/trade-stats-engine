\name{forecast_trade}
\alias{forecast_trade}
\title{Forecast Trade Flows}
\description{
  Generates forecasts for trade flow time series using ARIMA, ETS, or
  automatic model selection. Supports multi-horizon forecasts with
  configurable confidence intervals.
}
\usage{
forecast_trade(
  x,
  horizon = 12,
  method = c("auto", "arima", "ets"),
  ci_levels = c(0.80, 0.95),
  xreg = NULL,
  newxreg = NULL,
  lambda = NULL,
  stepwise = TRUE
)
}
\arguments{
  \item{x}{A \code{ts} object containing trade flow data.}

  \item{horizon}{Integer. Number of periods ahead to forecast. Default is 12.}

  \item{method}{Character string specifying the forecasting method. One of
    \code{"auto"} (automatic selection between ARIMA and ETS based on AICc),
    \code{"arima"} (ARIMA only), or \code{"ets"} (ETS only). Default is
    \code{"auto"}.}

  \item{ci_levels}{Numeric vector of confidence interval levels. Default is
    \code{c(0.80, 0.95)}.}

  \item{xreg}{Optional matrix of external regressors for ARIMA models.
    Must have rows equal to \code{length(x)}.}

  \item{newxreg}{Optional matrix of future external regressors for the
    forecast period. Must have \code{horizon} rows.}

  \item{lambda}{Box-Cox transformation parameter. \code{NULL} for no
    transformation, \code{"auto"} for automatic selection. Default is
    \code{NULL}.}

  \item{stepwise}{Logical. If \code{TRUE} (default), uses stepwise search
    for ARIMA model selection (faster but may miss the global optimum).}
}
\value{
  A list of class \code{trade_forecast} containing:
  \item{forecast}{The forecast object from the \code{forecast} package}
  \item{method}{The method used}
  \item{model_summary}{A character string describing the selected model}
  \item{fitted}{Fitted values from the model}
  \item{residuals}{Model residuals}
  \item{accuracy}{In-sample accuracy measures}
  \item{point_forecast}{Numeric vector of point forecasts}
  \item{lower}{Matrix of lower confidence bounds}
  \item{upper}{Matrix of upper confidence bounds}
  \item{horizon}{Forecast horizon used}
}
\details{
  When \code{method = "auto"}, both ARIMA and ETS models are fitted and the
  one with the lower AICc is selected. This provides a robust default that
  adapts to different trade data characteristics.

  For trade data with strong trends, ARIMA models with differencing tend to
  perform well. For data with multiplicative seasonality (common in trade
  volumes), ETS with multiplicative components may be preferred.

  External regressors (\code{xreg}) can include policy indicators, exchange
  rates, or other economic variables that may influence trade flows.
}
\examples{
set.seed(42)
trade_ts <- ts(
  100 + cumsum(rnorm(120)) + sin(1:120 * pi / 6) * 20,
  start = c(2014, 1), frequency = 12
)
fc <- forecast_trade(trade_ts, horizon = 12, method = "auto")
print(fc$model_summary)
print(fc$point_forecast)
}
\seealso{
  \code{\link{compare_forecasts}} for comparing ARIMA and ETS.

  \code{\link{plot_forecast}} for visualizing forecasts.

  \code{\link{decompose_trade}} for decomposition before forecasting.
}
\keyword{ts}
\keyword{forecast}
