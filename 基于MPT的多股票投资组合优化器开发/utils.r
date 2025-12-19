# ==============================
# utils.R - MPT投资组合优化工具函数
# ==============================

# ==============================
# 1. 全局配置
# ==============================
tiingo_api_key <- "52fc0641f1c61463c84f771cb5b087fac4db3957"
trading_days <- 252

# ==============================
# 2. A股数据获取：新浪财经
# ==============================
get_sina_stock_history <- function(stock_code, start, end) {
  prefix <- ifelse(substr(stock_code, 1, 1) == "6", "sh", "sz")
  url <- paste0(
    "http://vip.stock.finance.sina.com.cn/quotes_service/api/json_v2.php/CN_MarketData.getKLineData",
    "?symbol=", prefix, stock_code,
    "&scale=240",
    "&datalen=", as.integer(as.Date(end) - as.Date(start) + 1),
    "&begin=", as.numeric(as.POSIXct(start)),
    "&end=", as.numeric(as.POSIXct(end))
  )
  
  tryCatch({
    response <- GET(url, encoding = "UTF-8")
    data <- fromJSON(content(response, "text", encoding = "UTF-8"))
    
    if (length(data) > 0) {
      return(data %>%
               as.data.frame() %>%
               mutate(
                 date = as.Date(day),
                 price = as.numeric(close),
                 volume = as.numeric(volume)
               ) %>%
               select(date, price, volume) %>%
               rename(!!stock_code := price, !!paste0(stock_code, "_vol") := volume))
    } else {
      stop(paste("新浪财经历史数据获取失败：", stock_code))
    }
  }, error = function(e) {
    stop(paste("新浪财经数据获取错误：", e$message))
  })
}

# ==============================
# 3. 美股/港股数据获取：Tiingo
# ==============================
get_tiingo_stock <- function(stock_code, start_date, end_date, tiingo_api_key) {
  tryCatch({
    Sys.setenv(riingo_token = tiingo_api_key)
    riingo_prices(
      ticker = stock_code,
      start_date = start_date,
      end_date = end_date,
      resample_frequency = "daily"
    ) %>%
      select(date, close, volume) %>%
      rename(!!stock_code := close, !!paste0(stock_code, "_vol") := volume) %>%
      na.omit()
  }, error = function(e) {
    stop(paste("Tiingo数据获取错误：", e$message))
  })
}

# ==============================
# 4. 统一数据获取入口
# ==============================
get_stock <- function(stock_code, start_date, end_date, is_us_stock = FALSE, tiingo_api_key = "") {
  if (is_us_stock) {
    get_tiingo_stock(stock_code, start_date, end_date, tiingo_api_key)
  } else {
    get_sina_stock_history(stock_code, start_date, end_date)
  }
}

# ==============================
# 5. 多股票量化指标计算
# ==============================
process_multi_stocks <- function(stock_codes, start_date, end_date, tiingo_api_key = "") {
  get_single_stock_data <- function(code) {
    is_us <- str_detect(code, "^[A-Za-z]")
    get_stock(code, start_date, end_date, is_us, tiingo_api_key) %>%
      select(date, !!code)
  }
  
  stock_dfs <- map(stock_codes, get_single_stock_data)
  merged_df <- reduce(stock_dfs, inner_join, by = "date") %>% na.omit()
  
  daily_returns <- merged_df %>%
    mutate(across(all_of(stock_codes), ~ log(.) - log(lag(.)))) %>%
    select(date, all_of(stock_codes)) %>%
    na.omit()
  
  return_matrix <- daily_returns %>% select(-date) %>% as.matrix()
  
  n_stocks <- length(stock_codes)
  daily_ret_means <- colMeans(return_matrix)
  daily_ret_sd <- apply(return_matrix, 2, sd)
  daily_cov_matrix <- cov(return_matrix)
  
  annual_returns <- round(daily_ret_means * trading_days, 4)
  annual_volatility <- round(daily_ret_sd * sqrt(trading_days), 4)
  annual_cov_matrix <- round(daily_cov_matrix * trading_days, 6)
  
  metrics <- list(
    股票组合 = paste(stock_codes, collapse = " + "),
    数据时间范围 = paste(start_date, "至", end_date),
    有效交易日数 = nrow(daily_returns),
    个股年化收益率 = setNames(annual_returns, stock_codes),
    个股年化波动率 = setNames(annual_volatility, stock_codes),
    年化协方差矩阵 = annual_cov_matrix
  )
  
  list(日收益率数据 = daily_returns, 核心量化指标 = metrics)
}

# ==============================
# 6. MPT模型核心函数
# ==============================

# 最小方差组合
calculate_min_variance_portfolio <- function(cov_matrix, expected_returns, short_selling = FALSE) {
  n_assets <- ncol(cov_matrix)
  Dmat <- 2 * cov_matrix
  dvec <- rep(0, n_assets)
  
  if (short_selling) {
    Amat <- matrix(1, nrow = n_assets)
    bvec <- 1
    meq <- 1
  } else {
    Amat <- cbind(matrix(1, nrow = n_assets), diag(n_assets))
    bvec <- c(1, rep(0, n_assets))
    meq <- 1
  }
  
  solution <- solve.QP(Dmat, dvec, Amat, bvec, meq)
  weights <- solution$solution
  
  portfolio_return <- sum(weights * expected_returns)
  portfolio_risk <- sqrt(t(weights) %*% cov_matrix %*% weights)
  sharpe_ratio <- portfolio_return / portfolio_risk
  
  list(
    权重 = setNames(round(weights, 4), colnames(cov_matrix)),
    组合期望收益率 = round(portfolio_return, 4),
    组合波动率 = round(as.numeric(portfolio_risk), 4),
    夏普比率 = round(as.numeric(sharpe_ratio), 4)
  )
}

# 目标收益率组合
calculate_target_return_portfolio <- function(cov_matrix, expected_returns, target_return, short_selling = FALSE) {
  n_assets <- ncol(cov_matrix)
  min_possible_return <- min(expected_returns)
  max_possible_return <- max(expected_returns)
  adjusted_flag <- FALSE
  
  if (!short_selling) {
    if (target_return < min_possible_return) {
      target_return <- min_possible_return
    } else if (target_return > max_possible_return) {
      target_return <- max_possible_return
      adjusted_flag <- TRUE
    }
  }
  
  Dmat <- 2 * cov_matrix
  dvec <- rep(0, n_assets)
  
  if (short_selling) {
    Amat <- cbind(matrix(1, nrow = n_assets), expected_returns)
    bvec <- c(1, target_return)
    meq <- 2
  } else {
    Amat <- cbind(matrix(1, nrow = n_assets), expected_returns, diag(n_assets))
    bvec <- c(1, target_return, rep(0, n_assets))
    meq <- 2
  }
  
  tryCatch({
    solution <- solve.QP(Dmat, dvec, Amat, bvec, meq)
    weights <- solution$solution
    
    portfolio_return <- sum(weights * expected_returns)
    portfolio_risk <- sqrt(t(weights) %*% cov_matrix %*% weights)
    sharpe_ratio <- portfolio_return / portfolio_risk
    
    list(
      权重 = setNames(round(weights, 4), colnames(cov_matrix)),
      组合期望收益率 = round(portfolio_return, 4),
      组合波动率 = round(as.numeric(portfolio_risk), 4),
      夏普比率 = round(as.numeric(sharpe_ratio), 4),
      调整注释 = ifelse(adjusted_flag, "因现有组合无法达到目标年化收益率，已将方案调整为最大收益率", "")
    )
  }, error = function(e) NULL)
}

# 最大夏普比率组合
calculate_max_sharpe_portfolio <- function(cov_matrix, expected_returns, short_selling = FALSE) {
  min_return <- min(expected_returns)
  max_return <- max(expected_returns)
  target_returns <- seq(min_return, max_return, length.out = 100)
  sharpe_ratios <- numeric(length(target_returns))
  portfolios <- list()
  
  for (i in seq_along(target_returns)) {
    tryCatch({
      portfolio <- calculate_target_return_portfolio(cov_matrix, expected_returns, target_returns[i], short_selling)
      portfolios[[i]] <- portfolio
      sharpe_ratios[i] <- portfolio$夏普比率
    }, error = function(e) sharpe_ratios[i] <<- NA)
  }
  
  valid_sharpe <- !is.na(sharpe_ratios)
  if (sum(valid_sharpe) == 0) {
    return(calculate_min_variance_portfolio(cov_matrix, expected_returns, short_selling))
  }
  
  max_sharpe_idx <- which.max(sharpe_ratios[valid_sharpe])
  valid_indices <- which(valid_sharpe)
  actual_idx <- valid_indices[max_sharpe_idx]
  
  portfolios[[actual_idx]]
}

# 等权重组合
calculate_equal_weight_portfolio <- function(cov_matrix, expected_returns) {
  n_assets <- ncol(cov_matrix)
  weights <- rep(1/n_assets, n_assets)
  
  portfolio_return <- sum(weights * expected_returns)
  portfolio_risk <- sqrt(t(weights) %*% cov_matrix %*% weights)
  sharpe_ratio <- portfolio_return / portfolio_risk
  
  list(
    权重 = setNames(round(weights, 4), colnames(cov_matrix)),
    组合期望收益率 = round(portfolio_return, 4),
    组合波动率 = round(as.numeric(portfolio_risk), 4),
    夏普比率 = round(as.numeric(sharpe_ratio), 4)
  )
}

# 风险偏好组合
calculate_risk_adjusted_portfolio <- function(cov_matrix, expected_returns, risk_coefficient = 0.5, short_selling = FALSE) {
  risk_coefficient <- max(0, min(1, risk_coefficient))
  min_return <- min(expected_returns)
  max_return <- max(expected_returns)
  target_return <- min_return + risk_coefficient * (max_return - min_return)
  
  if (!short_selling) {
    target_return <- max(min_return, min(target_return, max_return))
  }
  
  portfolio <- calculate_target_return_portfolio(cov_matrix, expected_returns, target_return, short_selling)
  
  risk_level <- if (risk_coefficient < 0.3) "保守型" 
                else if (risk_coefficient < 0.6) "稳健型"
                else if (risk_coefficient < 0.8) "积极型"
                else "激进型"
  
  portfolio$风险等级 <- risk_level
  portfolio$风险系数 <- risk_coefficient
  portfolio
}

# 有效前沿
calculate_efficient_frontier <- function(cov_matrix, expected_returns, n_points = 50, short_selling = FALSE) {
  min_return <- min(expected_returns)
  max_return <- max(expected_returns)
  target_returns <- seq(min_return, max_return, length.out = n_points)
  
  frontier_data <- data.frame(
    目标收益率 = numeric(n_points),
    最小波动率 = numeric(n_points),
    夏普比率 = numeric(n_points)
  )
  
  for (i in 1:n_points) {
    tryCatch({
      portfolio <- calculate_target_return_portfolio(cov_matrix, expected_returns, target_returns[i], short_selling)
      frontier_data[i, "目标收益率"] <- portfolio$组合期望收益率
      frontier_data[i, "最小波动率"] <- portfolio$组合波动率
      frontier_data[i, "夏普比率"] <- portfolio$夏普比率
    }, error = function(e) {
      frontier_data[i, ] <<- c(target_returns[i], NA, NA)
    })
  }
  
  na.omit(frontier_data)
}

# ==============================
# 7. 通用MPT投资组合优化函数
# ==============================
optimize_portfolio <- function(stock_codes, start_date, end_date, tiingo_api_key = "", 
                              short_selling = FALSE, target_return = NULL, risk_coefficient = NULL) {
  
  result <- process_multi_stocks(stock_codes, start_date, end_date, tiingo_api_key)
  cov_matrix <- result$核心量化指标$年化协方差矩阵
  expected_returns <- result$核心量化指标$个股年化收益率
  
  portfolios <- list()
  portfolios$最小方差组合 <- calculate_min_variance_portfolio(cov_matrix, expected_returns, short_selling)
  portfolios$最大夏普组合 <- calculate_max_sharpe_portfolio(cov_matrix, expected_returns, short_selling)
  portfolios$等权重组合 <- calculate_equal_weight_portfolio(cov_matrix, expected_returns)
  
  if (!is.null(target_return)) {
    portfolios$目标收益率组合 <- calculate_target_return_portfolio(cov_matrix, expected_returns, target_return, short_selling)
  }
  
  if (!is.null(risk_coefficient)) {
    portfolios$风险调整组合 <- calculate_risk_adjusted_portfolio(cov_matrix, expected_returns, risk_coefficient, short_selling)
  }
  
  efficient_frontier <- calculate_efficient_frontier(cov_matrix, expected_returns, short_selling = short_selling)
  
  list(
    股票组合 = stock_codes,
    数据时间范围 = result$核心量化指标$数据时间范围,
    有效交易日数 = result$核心量化指标$有效交易日数,
    个股年化收益率 = result$核心量化指标$个股年化收益率,
    个股年化波动率 = result$核心量化指标$个股年化波动率,
    年化协方差矩阵 = cov_matrix,
    投资组合 = portfolios,
    有效前沿 = efficient_frontier,
    日收益率数据 = result$日收益率数据
  )
}

# ==============================
# 8. 辅助计算函数
# ==============================

# 相关性矩阵
calculate_correlation_matrix <- function(returns_data) {
  returns <- returns_data %>% select(-date) %>% as.matrix()
  cor_matrix <- cor(returns, use = "complete.obs")
  cor_df <- as.data.frame(cor_matrix)
  rownames(cor_df) <- colnames(cor_df) <- colnames(returns)
  cor_df
}

# 夏普比率
calculate_sharpe_ratios <- function(returns_data) {
  returns <- returns_data %>% select(-date)
  annual_return <- colMeans(returns, na.rm = TRUE) * trading_days
  annual_vol <- apply(returns, 2, sd, na.rm = TRUE) * sqrt(trading_days)
  sharpe_ratios <- annual_return / annual_vol
  
  data.frame(
    股票代码 = names(sharpe_ratios),
    夏普比率 = round(sharpe_ratios, 3)
  )
}

# 卡玛比率
calculate_calmar_ratios <- function(returns_data, trading_days = 252) {
  returns <- returns_data %>% select(-date)
  annual_return <- colMeans(returns, na.rm = TRUE) * trading_days
  
  max_drawdown <- function(returns) {
    cumulative <- cumprod(1 + returns)
    peak <- cummax(cumulative)
    drawdown <- (cumulative - peak) / peak
    min(drawdown, na.rm = TRUE)
  }
  
  max_drawdowns <- apply(returns, 2, max_drawdown)
  calmar_ratios <- annual_return / abs(max_drawdowns)
  
  data.frame(
    股票代码 = names(calmar_ratios),
    卡玛比率 = round(calmar_ratios, 3),
    年化收益率 = round(annual_return, 4),
    最大回撤 = round(abs(max_drawdowns) * 100, 2)
  )
}

# 组合卡玛比率
calculate_portfolio_calmar <- function(weights, returns_data, trading_days = 252) {
  returns_matrix <- returns_data %>% select(-date) %>% as.matrix()
  portfolio_returns <- returns_matrix %*% weights
  
  portfolio_annual_return <- mean(portfolio_returns, na.rm = TRUE) * trading_days
  
  portfolio_cumulative <- cumprod(1 + portfolio_returns)
  portfolio_peak <- cummax(portfolio_cumulative)
  portfolio_drawdown <- (portfolio_cumulative - portfolio_peak) / portfolio_peak
  portfolio_max_dd <- min(portfolio_drawdown, na.rm = TRUE)
  
  list(
    卡玛比率 = portfolio_annual_return / abs(portfolio_max_dd),
    年化收益率 = portfolio_annual_return,
    最大回撤 = abs(portfolio_max_dd) * 100
  )
}
