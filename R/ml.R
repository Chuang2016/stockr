# stockr: ML direction model (20-day horizon, technical + market features)
# Walk-forward validated 2026-12-29 on the five holdings: pooled OOS
# AUC 0.520 (glm, tech+market) vs 0.457 tech-only; ranking signal only,
# p > 0.5 long returns were still negative in a downtrend sample.

#' Fetch index daily history (Sina)
#'
#' Unlike stk_history(), the symbol is used verbatim, so index codes
#' such as "sh000001" (SSE Composite) are not remapped to a stock.
#' @param symbol exchange-prefixed index symbol.
#' @param n number of recent trading days.
#' @return data.frame(date, close, volume), oldest first.
#' @export
stk_index <- function(symbol = "sh000001", n = 1000) {
  url <- paste0("https://quotes.sina.cn/cn/api/openapi.php/",
                "CN_MarketDataService.getKLineData?symbol=", symbol,
                "&scale=240&ma=no&datalen=", as.integer(n))
  txt <- .stk_get(url)
  if (is.null(txt) || !grepl('"code":0', txt)) {
    warning("stk_index: failed to fetch ", symbol)
    return(NULL)
  }
  objs <- regmatches(txt, gregexpr("\\{[^{}]+\\}", txt, perl = TRUE))[[1]]
  objs <- objs[grepl('"day"', objs)]
  if (!length(objs)) return(NULL)
  df <- data.frame(
    date   = as.Date(vapply(objs, .sina_field, character(1), field = "day")),
    close  = as.numeric(vapply(objs, .sina_field, character(1), field = "close")),
    volume = as.numeric(vapply(objs, .sina_field, character(1), field = "volume")),
    stringsAsFactors = FALSE)
  df[order(df$date), ]
}

.ml_tech_vars <- c("ret1", "ret5", "ret20", "ma5_r", "ma10_r", "ma30_r",
                   "ma60_r", "rsi", "k", "d", "j", "macd_hist", "pctb",
                   "atr_r", "vol_r", "past_vol20")
.ml_mkt_vars  <- c("mkt_ret1", "mkt_ret5", "mkt_ret20", "mkt_ma30_r",
                   "mkt_ma60_r", "mkt_vol_r", "hs300_ret20", "rel20")

#' Build ML features for direction prediction
#'
#' Technical features from the stock's own OHLCV plus market features
#' from the SSE Composite and CSI 300, all known at close of day t.
#' Target column \code{fwd} is the H-day forward return (NA for the
#' last H rows); it is a label, never a feature.
#' @param df OHLCV data.frame from stk_history().
#' @param idx index data.frame from stk_index("sh000001").
#' @param hs300 index data.frame from stk_index("sh000300").
#' @param H forecast horizon in trading days.
#' @return data.frame with date, close, features and fwd.
#' @export
ml_features <- function(df, idx, hs300, H = 20) {
  cl <- df$close; n <- nrow(df)
  kd <- kdj(df); mc <- macd(cl); bb <- bollinger(cl)
  lagret <- function(x, k) c(rep(NA_real_, k),
                             x[(k + 1):length(x)] / x[1:(length(x) - k)] - 1)
  lr1 <- c(NA_real_, diff(log(cl)))
  past_vol20 <- vapply(seq_len(n), function(i) {
    if (i < 21 || any(is.na(lr1[(i - 19):i]))) NA_real_
    else stats::sd(lr1[(i - 19):i]) * sqrt(250)
  }, numeric(1))
  m <- match(df$date, idx$date); ic <- idx$close
  h <- match(df$date, hs300$date)
  out <- data.frame(
    date = df$date, close = cl,
    ret1 = lagret(cl, 1), ret5 = lagret(cl, 5), ret20 = lagret(cl, 20),
    ma5_r = cl / ma(cl, 5) - 1, ma10_r = cl / ma(cl, 10) - 1,
    ma30_r = cl / ma(cl, 30) - 1, ma60_r = cl / ma(cl, 60) - 1,
    rsi = rsi(cl), k = kd$k, d = kd$d, j = kd$j,
    macd_hist = mc$hist / cl, pctb = bb$pctb, atr_r = atr(df) / cl,
    vol_r = df$volume / ma(df$volume, 20), past_vol20 = past_vol20,
    mkt_ret1 = lagret(ic, 1)[m], mkt_ret5 = lagret(ic, 5)[m],
    mkt_ret20 = lagret(ic, 20)[m],
    mkt_ma30_r = (ic / ma(ic, 30) - 1)[m],
    mkt_ma60_r = (ic / ma(ic, 60) - 1)[m],
    mkt_vol_r = (idx$volume / ma(idx$volume, 20))[m],
    hs300_ret20 = lagret(hs300$close, 20)[h],
    fwd = c(cl[(H + 1):n] / cl[1:(n - H)] - 1, rep(NA_real_, H)),
    stringsAsFactors = FALSE)
  out$rel20 <- out$ret20 - out$mkt_ret20
  out
}

.ml_auc <- function(y, p) {
  ok <- !is.na(p); y <- y[ok]; p <- p[ok]
  if (length(unique(y)) < 2) return(NA_real_)
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' ML 20-day direction probability with walk-forward validation
#'
#' Logistic regression on technical + market features predicting
#' whether the H-day forward return is positive. Validation is an
#' expanding-window walk-forward with an H-day purge between train
#' and test (no label-overlap leakage); the reported probability is
#' from a final refit on all labelled data applied to the latest row.
#' This is a weak ranking signal (pooled OOS AUC about 0.52 on the
#' author's holdings, 2026-12-29), not a trading rule.
#' @param code 6-digit stock code.
#' @param H forecast horizon in trading days.
#' @param n history length to fetch.
#' @param folds number of walk-forward test folds.
#' @return list(code, H, date, prob_up, oos_auc, oos_acc, base_rate,
#'   oos_n, coef) where coef is the full-sample glm coefficient table.
#' @export
ml_direction <- function(code, H = 20, n = 1000, folds = 5) {
  df <- stk_history(code, n)
  idx <- stk_index("sh000001", n); hs300 <- stk_index("sh000300", n)
  if (is.null(df) || is.null(idx) || is.null(hs300))
    stop("ml_direction: data fetch failed")
  feat <- ml_features(df, idx, hs300, H)
  xvars <- c(.ml_tech_vars, .ml_mkt_vars)
  d <- feat[stats::complete.cases(feat[, c(xvars, "fwd")]), ]
  d$y <- as.integer(d$fwd > 0)
  nd <- nrow(d)
  bounds <- round(seq(0.5, 1, length.out = folds + 1) * nd)
  oos <- list()
  for (f in seq_len(folds)) {
    tr <- d[seq_len(bounds[f] - H), ]
    te <- d[(bounds[f] + 1):bounds[f + 1], ]
    mu <- sapply(tr[xvars], mean); sdv <- sapply(tr[xvars], stats::sd)
    sdv[sdv == 0] <- 1
    ztr <- as.data.frame(scale(tr[xvars], mu, sdv)); ztr$y <- tr$y
    zte <- as.data.frame(scale(te[xvars], mu, sdv))
    p <- tryCatch(as.numeric(stats::predict(
      stats::glm(y ~ ., data = ztr, family = stats::binomial),
      zte, type = "response")), error = function(e) rep(NA_real_, nrow(te)))
    oos[[f]] <- data.frame(y = te$y, p = p)
  }
  oos <- do.call(rbind, oos)
  # final refit on all labelled rows, predict latest feature row
  mu <- sapply(d[xvars], mean); sdv <- sapply(d[xvars], stats::sd); sdv[sdv == 0] <- 1
  zd <- as.data.frame(scale(d[xvars], mu, sdv)); zd$y <- d$y
  fit <- stats::glm(y ~ ., data = zd, family = stats::binomial)
  latest <- feat[stats::complete.cases(feat[, xvars]), ]
  latest <- latest[nrow(latest), ]
  zl <- as.data.frame(scale(latest[xvars], mu, sdv))
  list(code = code, H = H, date = latest$date,
       prob_up = as.numeric(stats::predict(fit, zl, type = "response")),
       oos_auc = .ml_auc(oos$y, oos$p),
       oos_acc = mean((oos$p > 0.5) == (oos$y == 1), na.rm = TRUE),
       base_rate = mean(oos$y), oos_n = nrow(oos),
       coef = stats::coef(summary(fit)))
}
