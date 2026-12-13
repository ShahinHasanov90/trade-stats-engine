\name{decompose_trade}
\alias{decompose_trade}
\title{Decompose Trade Time Series}
\description{
  Performs STL (Seasonal and Trend decomposition using Loess) on trade volume
  time series data. Includes pre-processing for irregular trade data such as
  holiday gaps, weekend reporting lags, and missing declarations.
}
\usage{
decompose_trade(
  x,
  calendar = c("none", "working_days", "trading_days"),
  robust = TRUE,
  s_window = "periodic",
  t_window = NULL,
  impute_gaps = TRUE
)
}
\arguments{
  \item{x}{A \code{ts} object containing trade volume data. Must have a
    frequency of at least 4 (quarterly) for meaningful seasonal decomposition.}

  \item{calendar}{Character string specifying the calendar adjustment to apply.
    One of \code{"none"} (default), \code{"working_days"} (adjusts for typical
    public holidays and weekends), or \code{"trading_days"} (trading day
    adjustment).}

  \item{robust}{Logical. If \code{TRUE} (default), uses robust fitting in STL
    to reduce the influence of outliers common in trade data.}

  \item{s_window}{Integer or \code{"periodic"}. The span of the loess window
    for seasonal extraction. Default is \code{"periodic"} which assumes the
    seasonal pattern is constant over time.}

  \item{t_window}{Integer or \code{NULL}. The span of the loess window for
    trend extraction. If \code{NULL}, a suitable default is computed.}

  \item{impute_gaps}{Logical. If \code{TRUE} (default), missing values are
    imputed using linear interpolation before decomposition.}
}
\value{
  A list of class \code{trade_decomposition} containing:
  \item{original}{The original time series (after imputation if applied)}
  \item{trend}{The trend component}
  \item{seasonal}{The seasonal component}
  \item{remainder}{The remainder (irregular) component}
  \item{stl_fit}{The underlying \code{stl} object}
  \item{calendar}{Calendar adjustment used}
  \item{n_imputed}{Number of values imputed}
  \item{strength_trend}{Strength of trend (0 to 1)}
  \item{strength_seasonal}{Strength of seasonality (0 to 1)}
}
\details{
  The function uses STL decomposition which is robust to outliers (when
  \code{robust = TRUE}) and handles non-linear trends well. The working-days
  calendar adjustment accounts for varying working days per month and
  typical holiday closure periods.

  Strength measures follow Wang et al. (2006): a value near 1 indicates
  a strong component, while a value near 0 indicates a weak component.

  For daily or weekly trade data, consider aggregating to monthly frequency
  before decomposition for more stable seasonal estimates.
}
\examples{
# Generate sample monthly trade data
set.seed(42)
volumes <- ts(
  cumsum(rnorm(120, mean = 100, sd = 10)) + sin(1:120 * pi / 6) * 50,
  start = c(2014, 1), frequency = 12
)
result <- decompose_trade(volumes, calendar = "working_days", robust = TRUE)
print(result$strength_seasonal)
print(result$strength_trend)
}
\seealso{
  \code{\link{plot_decomposition}} for visualizing the decomposition.

  \code{\link{forecast_trade}} for forecasting based on decomposed components.
}
\keyword{ts}
\keyword{decomposition}
