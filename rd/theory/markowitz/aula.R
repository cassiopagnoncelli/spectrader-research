# Markowitz asset allocation: long-only, fully invested.
#
# Functions first, then a script section that fetches quotes via qetl,
# fits the max Sharpe and minimum variance portfolios, and compares them
# with an equal-weight baseline.

# ---- Data preparation -------------------------------------------------------

# Long quotes (symbol, date, ..., close) -> wide prices: date | SYM1 | SYM2 | ...
quotes_wide <- function(quotes, field = "close") {
  wide <- data.table::dcast(quotes, date ~ symbol, value.var = field)
  data.table::setkey(wide, date)
  wide
}

# Wide prices -> matrix of daily simple returns, rows named by date.
# Dates where any symbol lacks a return are dropped.
returns_matrix <- function(wide) {
  prices <- as.matrix(wide[, -"date"])
  rets <- prices[-1, , drop = FALSE] / prices[-nrow(prices), , drop = FALSE] - 1
  rownames(rets) <- as.character(wide$date[-1])
  rets[complete.cases(rets), , drop = FALSE]
}

# ---- Optimisation -----------------------------------------------------------

# Turn a raw solver solution into clean weights: non-negative, summing to 1.
as_weights <- function(x, names) {
  x[x < 0] <- 0 # clear tiny negative values from solver precision
  w <- x / sum(x)
  stopifnot(abs(sum(w) - 1) < 1e-8, all(w >= 0), all(w <= 1))
  setNames(w, names)
}

# Maximum Sharpe (tangency) portfolio.
# Minimises variance subject to excess return = 1, then rescales to sum to 1.
max_sharpe <- function(mu, Sigma, rf = 0) {
  n <- length(mu)
  if (all(mu <= rf)) stop("No asset has an expected return above rf")
  sol <- quadprog::solve.QP(
    Dmat = Sigma, dvec = rep(0, n),
    Amat = cbind(mu - rf, diag(n)),
    bvec = c(1, rep(0, n)), meq = 1
  )
  as_weights(sol$solution, names(mu))
}

# Minimum variance portfolio.
min_variance <- function(Sigma) {
  n <- ncol(Sigma)
  sol <- quadprog::solve.QP(
    Dmat = Sigma, dvec = rep(0, n),
    Amat = cbind(rep(1, n), diag(n)),
    bvec = c(1, rep(0, n)), meq = 1
  )
  as_weights(sol$solution, colnames(Sigma))
}

# ---- Statistics -------------------------------------------------------------

# Performance, drawdown, tail-risk and concentration statistics for weights `w`
# applied to the return matrix `rets` (portfolio rebalanced every period).
#
# Returns a list:
#   summary - named numeric vector of portfolio-level statistics
#   assets  - per-asset weight, share of risk and contribution to return
#   series  - per-period portfolio return, equity curve and drawdown
portfolio_stats <- function(w, rets, rf = 0, periods = 252, alpha = 0.05) {
  if (!is.matrix(rets) || is.null(colnames(rets)) || nrow(rets) < 2) {
    stop("`rets` must be a returns matrix with one named column per asset ",
         "(this version takes returns, not `mu` and `Sigma`)")
  }
  if (!setequal(names(w), colnames(rets))) {
    stop("names of `w` must match the column names of `rets`")
  }
  w <- w[colnames(rets)]
  r <- unname(drop(rets %*% w))
  n <- length(r)
  rf_period <- (1 + rf)^(1 / periods) - 1
  excess <- r - rf_period

  # Growth and drawdowns
  equity <- cumprod(1 + r)
  drawdown <- equity / pmax(cummax(equity), 1) - 1
  runs <- rle(drawdown < 0)
  max_dd_days <- if (any(runs$values)) max(runs$lengths[runs$values]) else 0

  # Return and risk
  cagr <- equity[n]^(periods / n) - 1
  vol <- sd(r) * sqrt(periods)
  downside <- sqrt(mean(pmin(excess, 0)^2)) * sqrt(periods)
  max_dd <- min(drawdown)

  # Tail risk (per period, historical)
  var_period <- unname(quantile(r, alpha))
  cvar_period <- mean(r[r <= var_period])

  # Shape of the return distribution
  z <- (r - mean(r)) / sd(r)

  # Concentration and diversification
  Sigma <- cov(rets) * periods
  port_var <- drop(t(w) %*% Sigma %*% w)
  risk_contrib <- w * drop(Sigma %*% w) / port_var # sums to 1

  summary <- c(
    cagr            = cagr,
    vol             = vol,
    sharpe          = mean(excess) / sd(r) * sqrt(periods),
    sortino         = mean(excess) * periods / downside,
    max_drawdown    = max_dd,
    calmar          = cagr / abs(max_dd),
    max_dd_days     = max_dd_days,
    var_daily       = var_period,
    cvar_daily      = cvar_period,
    skewness        = mean(z^3),
    excess_kurtosis = mean(z^4) - 3,
    hit_rate        = mean(r > 0),
    best_day        = max(r),
    worst_day       = min(r),
    max_weight      = max(w),
    effective_n     = 1 / sum(w^2),
    diversification = sum(w * sqrt(diag(Sigma))) / sqrt(port_var)
  )

  assets <- data.frame(
    weight         = w,
    risk_contrib   = risk_contrib,
    return_contrib = w * colMeans(rets) * periods
  )
  assets <- assets[order(-assets$weight), ]

  list(
    summary = summary,
    assets  = assets,
    series  = data.frame(ret = r, equity = equity, drawdown = drawdown)
  )
}

# Side-by-side summary for a named list of weight vectors.
compare_portfolios <- function(portfolios, rets, rf = 0, periods = 252) {
  sapply(portfolios, function(w) portfolio_stats(w, rets, rf, periods)$summary)
}

# ---- Script -----------------------------------------------------------------

symbols <- c("AAPL", "MSFT", "GOOG", "PG", "AMZN", "TSLA", "META", "NVDA", "JPM", "V", "LMT")
rf <- 0.04 # annual risk-free rate

quotes <- qetl::get_quotes(symbols)
wide <- quotes_wide(quotes)
rets <- returns_matrix(wide)

# Annualised inputs
mu <- colMeans(rets) * 252
Sigma <- cov(rets) * 252

w_tan <- max_sharpe(mu, Sigma, rf)
w_min <- min_variance(Sigma)
w_eq <- setNames(rep(1 / ncol(rets), ncol(rets)), colnames(rets))

portfolios <- list(max_sharpe = w_tan, min_variance = w_min, equal_weight = w_eq)

print(round(sapply(portfolios, identity), 3))
print(round(compare_portfolios(portfolios, rets, rf), 3))

s <- portfolio_stats(w_tan, rets, rf)
print(round(s$assets, 3))
plot(as.Date(rownames(rets)), s$series$equity, type = "l",
     xlab = "", ylab = "Growth of 1", main = "Max Sharpe portfolio")
