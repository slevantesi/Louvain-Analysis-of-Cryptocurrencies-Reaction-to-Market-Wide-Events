rm(list = ls())

library(combinat)
library(dplyr)
library(fields)
library(ggplot2)
library(igraph)
library(lubridate)
library(openxlsx)
library(patchwork)
library(PerformanceAnalytics)
library(reshape2)
library(scales)
library(tibble)
library(tidyr)
library(writexl)
library(xtable)
library(xts)
library(zoo)

find("select")

#------------------------------------------------------------------
# 	Dataset reading
#------------------------------------------------------------------

mydata <- read.csv("crypto_data_2016-2026.csv.gz", sep=";")

dim(mydata)
head(mydata)

mydata$symbol <- sub("-USD$", "", mydata$symbol)

mydata <- mydata[, c("date", "close", "volume", "symbol")]

mydata$date <- dmy(mydata$date)

mydata_daily0 <- mydata %>%
  summarise(
    close  = last(close),
    volume = sum(volume),
    .by = c(date, symbol)
  )

stable_coins <- c("USDT","USDC","DAI","PYUSD","GUSD","TUSD","USDD","FDUSD","USDP",
  "FRAX","USDF","USDG","USDY","USD0","USDAI","USDe","USDf","USD1","FRXUSD", "EURC","EURI","AEUR","EURCV",
  "lisUSD","DUSD","AUSD","UDS","USDAI", "MEME")

stable_upper <- toupper(stable_coins)

mydata_solo_stable <- mydata_daily0[ toupper(mydata_daily0$symbol) %in% stable_upper , ]
stable_filtered <- mydata_solo_stable %>% 
  group_by(symbol) %>%
  mutate(avg_close = mean(close, na.rm = TRUE)) %>%
  filter(avg_close > 0.9, avg_close < 1.1)

mydata_daily <- mydata_daily0[ !toupper(mydata_daily0$symbol) %in% stable_upper, ]
  
crypto_close <- mydata_daily %>%
  dplyr::select(date, symbol, close) %>%   
  tidyr::pivot_wider(
    names_from = symbol,
    values_from = close
  ) %>%
  dplyr::arrange(date)

crypto_volume <- mydata_daily %>%
  dplyr::select(date, symbol, volume) %>%   
  tidyr::pivot_wider(
    names_from = symbol,
    values_from = volume
  ) %>%
  dplyr::arrange(date)

dim(crypto_close)
dim(crypto_volume)

head(crypto_close)

na_pct <- crypto_close %>%
  dplyr::select(-date) %>%  # forza dplyr::select
  dplyr::summarise(across(everything(), ~ mean(is.na(.)))) %>%
  tidyr::pivot_longer(
    everything(),
    names_to = "crypto",
    values_to = "na_pct"
  ) %>%
  dplyr::arrange(desc(na_pct))

na_by_year <- crypto_close %>%
  dplyr::mutate(year = lubridate::year(date)) %>%  
  dplyr::select(-date) %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(across(everything(), ~ sum(is.na(.))))

na_matrix <- crypto_close %>%
  dplyr::mutate(year = lubridate::year(date)) %>%  
  dplyr::select(-date) %>%                         
  dplyr::group_by(year) %>%                        
  dplyr::summarise(across(everything(), ~ sum(is.na(.)))) %>% 
  as.data.frame()                                  

rownames(na_matrix) <- na_matrix$year
na_matrix <- na_matrix[ , -1]  

row_sums <- rowSums(na_matrix)
row_sums

crypto_close_2022_2025 <- crypto_close %>%
  filter(lubridate::year(date) %in% 2018:2026)

crypto_volume_2022_2025 <- crypto_volume %>%
  filter(lubridate::year(date) %in% 2018:2026)

range(lubridate::year(crypto_close_2022_2025$date))

na_pct <- crypto_close_2022_2025 %>%
  dplyr::select(-date) %>%
  dplyr::summarise(across(everything(), ~ mean(is.na(.)))) %>%
  tidyr::pivot_longer(
    everything(),
    names_to = "crypto",
    values_to = "na_pct"
  ) %>%
  dplyr::arrange(desc(na_pct))

crypto_ok <- na_pct %>%
  filter(na_pct == 0) %>%
  pull(crypto)  

crypto_close_clean <- crypto_close_2022_2025 %>%
  dplyr::select(date, dplyr::all_of(crypto_ok))

crypto_volume_clean <- crypto_volume_2022_2025 %>%
  dplyr::select(date, dplyr::all_of(crypto_ok))

p_price <- crypto_close_clean %>%
  pivot_longer(-date, names_to = "crypto", values_to = "price") %>%
  group_by(crypto) %>%
  mutate(price_norm = price / first(price)) %>%
  ggplot(aes(x = date, y = price_norm, color = crypto)) +
  geom_line() +
  labs(title = "Normalized close price (base = 1)", x = "", y = "Price (norm)") +
  theme_minimal() +
  theme(legend.position = "none")

p_volume <- crypto_volume_clean %>%
  pivot_longer(-date, names_to = "crypto", values_to = "volume") %>%
  ggplot(aes(x = date, y = volume, color = crypto)) +
  geom_line() +
  labs(title = "Trading Volume", x = "Date", y = "Volume") +
  theme_minimal() +
  theme(legend.position = "none")

##########################################################
#			Crypto coins price Time Series
##########################################################

crypto_close_xts <- xts(
  crypto_close_clean[ , -1],  # tutte le colonne tranne "date"
  order.by = crypto_close_clean$date
)

##############################################
# Ratio-Based 1-Day-Ahead VaR Forecast
##############################################

# =========================================================
#			log-returns
# =========================================================

returns_xts <- diff(log(crypto_close_xts))
returns_xts <- returns_xts[-1, ]

returns_matrix <- coredata(returns_xts)
returns_ts_all <- ts(returns_matrix, start = c(2018, 1), frequency = 365)

dates <- index(returns_xts)

# ===============================================================
#   Summary statistics for the top 10 crypto coins (for volume)
# ===============================================================

ultimo_anno <- tail(crypto_volume_clean, 365)

mean_volumes <- colMeans(ultimo_anno[,-1], na.rm = TRUE)

ord <- order(-mean_volumes)

crypto_volume_sorted <- crypto_volume_clean[, c(1, ord + 1)]

top10_volume <- crypto_volume_sorted[, 1:11]

crypto_sel <- colnames(top10_volume)[2:11]

returns_sel <- returns_xts[, crypto_sel]

summary_stats <- data.frame(
  Mean = apply(returns_sel, 2, mean, na.rm = TRUE),
  SD = apply(returns_sel, 2, sd, na.rm = TRUE),
  Skewness = apply(returns_sel, 2, skewness, na.rm = TRUE),
  Kurtosis = apply(returns_sel, 2, kurtosis, na.rm = TRUE),
  Min = apply(returns_sel, 2, min, na.rm = TRUE),
  Max = apply(returns_sel, 2, max, na.rm = TRUE)
)

# print(summary_stats)

# ============================================================
# Descriptive statistics - whole sample (54 CRYPTO)
# Table 1: Cross-sectional summary
# Table A1: Individual descriptive statistics
# ============================================================

crypto_sample <- c(
  "ADA", "ARK", "BAT", "BCH", "BNB", "BNT",
  "BTC", "CVC", "DASH", "DCR", "DGB", "DOGE",
  "ELF", "ENJ", "ETC", "ETH", "FIL", "FIRO",
  "GAS", "GLM", "GNO", "ICX", "KCS", "LA",
  "LINK", "LRC", "LSK", "LTC", "MANA", "NEO",
  "NMR", "POWR", "QRL", "QTUM", "REQ", "RLC",
  "SC", "SKY", "SNT", "STORJ", "STRAX",
  "TRX", "WAVES", "WAXP", "XCN", "XLM",
  "XMR", "XNO", "XRP", "XTZ", "XVG",
  "ZEC", "ZEN", "ZRX"
)

stopifnot(length(crypto_sample) == 54)

missing_tickers <- setdiff(
  crypto_sample,
  colnames(returns_xts)
)

if (length(missing_tickers) > 0) {
  stop(
    "Ticker mancanti in returns_xts: ",
    paste(missing_tickers, collapse = ", ")
  )
}

returns_54 <- returns_xts[, crypto_sample]

returns_54 <- returns_54[
  "2018-01-02/2026-03-05"
]

cat("Numero criptovalute:", NCOL(returns_54), "\n")
cat("Numero osservazioni:", NROW(returns_54), "\n")
cat("Periodo:", as.character(start(returns_54)),
    "-", as.character(end(returns_54)), "\n")

if (NROW(returns_54) == 0) {
  stop("Nessun rendimento nel periodo selezionato.")
}

valid_counts <- colSums(
  is.finite(as.matrix(returns_54))
)

if (any(valid_counts < 4)) {
  stop("Almeno una criptovaluta ha meno di 4 rendimenti validi.")
}

print(valid_counts)

# ============================================================
# Individual statistics - TABLE A1
# ============================================================

calc_stats <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  c(
    Mean = mean(x),
    SD = sd(x),
    Skewness = as.numeric(
      PerformanceAnalytics::skewness(x)
    ),
    Kurtosis = as.numeric(
      PerformanceAnalytics::kurtosis(x)
    ),
    Min = min(x),
    Max = max(x)
  )
}

stats_matrix <- sapply(
  crypto_sample,
  function(s) calc_stats(returns_54[, s])
)

stats_individual <- data.frame(
  Asset = colnames(stats_matrix),
  t(stats_matrix),
  row.names = NULL,
  check.names = FALSE
)

stats_individual <- stats_individual %>%
  dplyr::arrange(Asset)

stopifnot(nrow(stats_individual) == 54)

print(stats_individual)

# ============================================================
# TABLE 1 - CROSS-SECTIONAL SUMMARY
# ============================================================

stat_names <- c(
  "Mean", "SD", "Skewness", "Kurtosis"
)

table_1 <- data.frame(
  Statistic = c(
    "Mean daily return",
    "Standard deviation",
    "Skewness",
    "Kurtosis"
  ),
  Mean = sapply(
    stats_individual[stat_names],
    mean,
    na.rm = TRUE
  ),
  Median = sapply(
    stats_individual[stat_names],
    median,
    na.rm = TRUE
  ),
  Minimum = sapply(
    stats_individual[stat_names],
    min,
    na.rm = TRUE
  ),
  Maximum = sapply(
    stats_individual[stat_names],
    max,
    na.rm = TRUE
  ),
  row.names = NULL
)

print(table_1)

table_1_paper <- table_1 %>%
  dplyr::mutate(
    dplyr::across(
      c(Mean, Median, Minimum, Maximum),
      ~ sprintf("%.4f", .x)
    )
  )

cat("\nTABLE 1 - CROSS-SECTIONAL SUMMARY\n")
print(table_1_paper, row.names = FALSE)

# ============================================================
# TABLE A1 - INDIVIDUAL DESCRIPTIVE STATISTICS
# ============================================================

table_A1 <- stats_individual %>%
  dplyr::mutate(
    Mean = sprintf("%.4f", Mean),
    SD = sprintf("%.4f", SD),
    Skewness = sprintf("%.2f", Skewness),
    Kurtosis = sprintf("%.2f", Kurtosis),
    Range = paste0(
      sprintf("%.3f", Min),
      " -- ",
      sprintf("%.3f", Max)
    )
  ) %>%
  dplyr::select(
    Asset, Mean, SD, Skewness,
    Kurtosis, Range
  ) %>%
  dplyr::arrange(Asset)
stopifnot(nrow(table_A1) == 54)
cat("\nTABLE A1 - ALL 54 CRYPTOCURRENCIES\n")
print(table_A1, row.names = FALSE)

write.csv(
  table_1_paper,
  "Table_1_CrossSectional_54.csv",
  row.names = FALSE
)

write.csv(
  table_A1,
  "Table_A1_Descriptive_54.csv",
  row.names = FALSE
)

# ============================================================
# TABLE 1 IN LATEX
# ============================================================

tab1_tex <- xtable(
  table_1_paper,
  caption = paste(
    "Cross-sectional summary of daily return",
    "statistics across the 54 cryptocurrencies."
  ),
  label = "tab:cross_section_54"
)

print(
  tab1_tex,
  file = "Table_1_CrossSectional_54.tex",
  include.rownames = FALSE,
  booktabs = TRUE,
  sanitize.text.function = identity
)

# ============================================================
# TABLE A1 IN LATEX
# ============================================================

table_A1_tex <- table_A1

names(table_A1_tex) <- c(
  "Asset",
  "Mean",
  "Std. Dev.",
  "Skewness",
  "Kurtosis",
  "Range (Min--Max)"
)

tabA1_tex <- xtable(
  table_A1_tex,
  caption = paste(
    "Descriptive statistics of daily log returns",
    "for the 54 cryptocurrencies."
  ),
  label = "tab:descriptive_54"
)

print(
  tabA1_tex,
  file = "Table_A1_Descriptive_54.tex",
  include.rownames = FALSE,
  tabular.environment = "longtable",
  floating = FALSE,
  booktabs = TRUE,
  sanitize.text.function = identity
)

# ===============================================================
# VALUE AT RISK (VaR) — Rolling estimation, Backtesting
# ===============================================================

alpha0 <- 0.05
lambda_val_set <- 0.94
lambda_val <- lambda_val_set
eta0 <- 0.02 
nu_t0 <- 6 

out_dir <- "VaR_outputs"
if (!dir.exists(out_dir)) dir.create(out_dir)

df_returns <- data.frame(date = index(returns_xts), coredata(returns_xts))

calc_var_ewma_neg <- function(r, alpha = alpha0, lambda_val = lambda_val_set) {
  r <- na.omit(r)
  if (length(r) < 2) return(NA_real_)
  mu <- mean(r)
  sigma2 <- var(r)
  for (i in seq_len(length(r))[-1]) {
    sigma2 <- lambda_val * sigma2 + (1 - lambda_val) * r[i - 1]^2
  }
  sigma <- sqrt(sigma2)
  q_alpha <- qnorm(alpha)
  mu + sigma * q_alpha
}

count_violations <- function(returns, VaR_series) {
  valid <- !is.na(returns) & !is.na(VaR_series)
  viol_vec <- rep(NA, length(returns))
  viol_vec[valid] <- as.logical(returns[valid] < VaR_series[valid])
  list(count = sum(viol_vec, na.rm = TRUE),
       vector = viol_vec)
}

kupiec_test <- function(violations, alpha) {
  eps <- 1e-12
  x <- sum(violations, na.rm = TRUE)
  n <- sum(!is.na(violations))
  if (n == 0) return(list(LR = NA_real_, pvalue = NA_real_, phat = NA_real_, n = n, x = x))
  phat <- x / n
  ll0 <- (n - x) * log(1 - alpha + eps) + x * log(alpha + eps)
  ll1 <- (n - x) * log(1 - phat + eps) + x * log(phat + eps)
  LR <- -2 * (ll0 - ll1)
  pvalue <- ifelse(is.finite(LR), 1 - pchisq(LR, df = 1), NA_real_)
  list(LR = LR, pvalue = pvalue, phat = phat, n = n, x = x)
}

dq_test_em <- function(violations, alpha, k) {
  I <- as.numeric(violations)
  H <- I - alpha
  valid <- !is.na(H)
  H <- H[valid]
  n <- length(H)
  if (n <= k) {
    return(list(DQ = NA_real_, pvalue = NA_real_, n = n, k = k))
  }
  X <- matrix(1, nrow = n - k, ncol = k + 1)
  for (j in 1:k) {
    X[, j + 1] <- H[(k - j + 1):(n - j)]
  }
  H_dep <- H[(k + 1):n]
  XtX_inv <- solve(t(X) %*% X)
  DQ <- as.numeric(t(H_dep) %*% X %*% XtX_inv %*% t(X) %*% H_dep /
                   (alpha * (1 - alpha)))
  df <- k + 1
  pvalue <- 1 - pchisq(DQ, df = df)
  list(
    DQ = DQ,
    pvalue = pvalue,
    df = df,
    n = n,
    k = k
  )
}

plot_var_all_series <- function(df_returns, alpha = alpha0,
                                lambda_val = lambda_val_set, eta = eta0, nu = nu_t0,
                                out_dir = "VaR_outputs", k_dq = 4) {
  
  series_names <- colnames(df_returns)[colnames(df_returns) != "date"]
  results_list <- list()
  
  for (s in series_names) {
    r_all <- as.numeric(na.omit(df_returns[[s]]))
    valid_idx <- which(!is.na(df_returns[[s]]))
    dates_all <- df_returns$date[valid_idx]
    n <- length(r_all)
    
    if (n < 10) {
      message("Serie ", s, ": pochi returns, salto analisi.")
      next
    }
    
    window_size <- max(10, round(252))
    
    VaR_ewma  <- zoo::rollapply(
      r_all, width = window_size, 
      FUN = function(x) calc_var_ewma_neg(x, alpha, lambda_val), 
      by = 1, align = "right", fill = NA
    )
    
    df_plot <- data.frame(
      Date = dates_all,
      Returns = r_all,
      VaR_EWMA = VaR_ewma
    )
    
    methods <- c("EWMA")
    backtest_table <- data.frame()
    
    for (m in methods) {
      var_col <- df_plot[[paste0("VaR_", m)]]
      viols <- count_violations(df_plot$Returns, var_col)
      kup <- kupiec_test(viols$vector, alpha)
      dq <- dq_test_em(viols$vector, alpha, k = k_dq)
      backtest_table <- rbind(backtest_table, data.frame(
        Series = s,
        Model = m,
        Alpha = alpha,
        N = kup$n,
        Violations = kup$x,
        ObservedFreq = round(kup$phat, 4),
        LR_Kupiec = round(kup$LR, 3),
        pvalue_Kupiec = round(kup$pvalue, 4),
        DQ_stat = round(dq$DQ, 3),
        pvalue_DQ = round(dq$pvalue, 4),
        stringsAsFactors = FALSE
      ))
    }
    
    results_list[[s]] <- backtest_table
  }
  
  if (length(results_list) == 0) return(NULL)
  do.call(rbind, results_list)
}

risultati <- plot_var_all_series(df_returns, alpha = alpha0)

head(risultati)

tab_latex <- risultati %>%
  dplyr::select(
    Series, Model, Alpha, N, Violations, ObservedFreq,
    LR_Kupiec, pvalue_Kupiec,
    DQ_stat, pvalue_DQ
  ) %>%
  dplyr::rename(
    Viol. = Violations,
    ObsFreq = ObservedFreq,
    LR_K = LR_Kupiec,
    p_K = pvalue_Kupiec,
    DQ = DQ_stat,
    p_DQ = pvalue_DQ
  )

# writexl::write_xlsx(tab_latex, path = "tabella_VaR.xlsx")

risultati_plot <- risultati %>%
  mutate(Expected = N * Alpha)

violations_plot <- ggplot(risultati_plot,
                          aes(x = Series, y = Violations, fill = Model)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_hline(aes(yintercept = Expected),
             color = "black",
             linetype = "solid") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Nr. of violations vs expected",
       y = "Violations",
       x = "Series",
       fill = "Model") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 6),
    axis.text.y = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

ggsave(
  filename = "violations_vs_expected.pdf",
  plot = violations_plot,
  width = 10,
  height = 4,
  dpi = 300
)


risultati_long <- risultati |>
  pivot_longer(
    cols = c(pvalue_Kupiec, pvalue_DQ),
    names_to = "Test",
    values_to = "pvalue"
  )

risultati_long$Test <- recode(risultati_long$Test,
                              pvalue_Kupiec = "Kupiec",
                              pvalue_DQ = "Dynamic Quantile")

pvalue_plot <- ggplot(risultati_long, aes(x = Series, y = Model, fill = pvalue)) +
  geom_tile(color = "white") +
  scale_fill_gradientn(
    colors = c("red", "yellow", "green"),
    values = rescale(c(0, 0.05, 1)),
    limits = c(0, 1)
  ) +
  facet_wrap(~Test, ncol = 1) +
  labs(title = "Backtesting VaR: p-value Heatmap",
       x = "Series",
       y = "Model",
       fill = "p-value") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 6))

ggsave("pvalue_backtest_heatmap.pdf",
       plot = pvalue_plot,
       width = 11,
       height = 4,
       dpi = 300)
       
       
risultati <- risultati %>%
  mutate(
    Test_Kupiec = ifelse(pvalue_Kupiec < 0.05, "Fail", "Pass"),
    Test_DQ = ifelse(pvalue_DQ < 0.05, "Fail", "Pass"),
    Pass_Both = ifelse(Test_Kupiec == "Pass" & Test_DQ == "Pass", "Pass Both", "Fail Either")
  )

Pass_Both_plot <- ggplot(risultati, aes(x = Series, y = Model, color = Pass_Both)) +
  geom_point(size = 2) +
  labs(title = "Models passing/failing Kupiec + DQ tests", x = "Series", y = "Model") +
  scale_color_manual(values = c("Pass Both" = "green", "Fail Either" = "red")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 6))

ggsave("Pass_Both_plot.pdf", plot = Pass_Both_plot, width = 11, height = 2, dpi = 300)

calc_sigma_ewma <- function(r, lambda_val = lambda_val_set) {
  r <- na.omit(r)
  if (length(r) < 2) return(NA_real_)
  sigma2 <- var(r)
  for (i in 2:length(r)) {
    sigma2 <- lambda_val * sigma2 + (1 - lambda_val) * r[i - 1]^2
  }
  sqrt(sigma2)
}

# =========================================================
# Sigma EWMA for all the series
# =========================================================
sigma_results <- list()

series_names <- setdiff(colnames(df_returns), "date")

for (s in series_names) {
  r_all <- na.omit(df_returns[[s]])
  n <- length(r_all)
  
  if (n < 10) {
    message("Serie ", s, ": pochi returns, salto.")
    next
  }
  
  window_size <- min(max(10, 252), n)
  
  sigma_ewma_series <- rollapply(
    r_all,
    width = window_size,
    FUN = function(x) calc_sigma_ewma(x, lambda_val_set),
    by = 1,
    align = "right",
    fill = NA
  )
  
  dates_aligned <- tail(df_returns$date, length(sigma_ewma_series))
  
  sigma_results[[length(sigma_results) + 1]] <- data.frame(
    Serie = s,
    Date = dates_aligned,
    Sigma_EWMA = sigma_ewma_series
  )
}

sigma_ewma_table <- bind_rows(sigma_results)

sigma_ewma_table2 <- sigma_ewma_table %>%
  group_by(Serie) %>%
  mutate(Sigma_EWMA = zoo::na.locf(Sigma_EWMA, na.rm = FALSE)) %>%
  ungroup() %>%
  filter(!is.na(Sigma_EWMA))

# write.xlsx(sigma_ewma_table2, file = "sigma_EWMA_results.xlsx", overwrite = TRUE)

# =========================================================
# Backtest results
# =========================================================
n <- nrow(df_returns)
start_bt <- 252 + 1
returns_backtest <- df_returns[start_bt:n, ] %>%
  pivot_longer(
    cols = -date,
    names_to = "Series",
    values_to = "Return"
  ) %>%
  mutate(
    Series = toupper(trimws(Series)),
    Return = as.numeric(Return)
  ) %>%
  filter(!is.na(Return))

returns_wide <- returns_backtest %>%
  arrange(date) %>%
  pivot_wider(
    names_from = Series,
    values_from = Return,
    names_repair = "minimal"
  )

# =========================================================
#  rho EWMA 
# =========================================================
compute_rho_ewma <- function(returns_df, lambda) {
  dates <- returns_df$date
  series_names <- colnames(returns_df)[colnames(returns_df) != "date"]
  returns_mat <- as.matrix(dplyr::select(returns_df, -date))
  T <- nrow(returns_mat)
  
  Cov_t <- diag(apply(returns_mat, 2, var, na.rm = TRUE))
  rho_list <- vector("list", T)
  
  for (t in 2:T) {
    r_prev <- returns_mat[t - 1, ]
    r_prev[is.na(r_prev)] <- 0
    
    Cov_t <- lambda * Cov_t + (1 - lambda) * tcrossprod(r_prev)
    
    sd_t <- sqrt(diag(Cov_t))
    sd_t[sd_t < 1e-8] <- 1e-8
    
    rho_t <- Cov_t / (sd_t %o% sd_t)
    diag(rho_t) <- 1
    
    rownames(rho_t) <- series_names
    colnames(rho_t) <- series_names
    
    rho_list[[t]] <- list(Date = dates[t], Rho = rho_t)
  }
  
  rho_list
}

rho_ewma_list <- compute_rho_ewma(returns_wide, lambda = lambda_val_set)

# =========================================================
# rho EWMA in long table
# =========================================================
rho_table_raw <- bind_rows(
  lapply(rho_ewma_list, function(x) {
    if (is.null(x)) return(NULL)
    
    rho_mat <- x$Rho
    rho_df <- as.data.frame(rho_mat)
    rho_df$Serie_i <- rownames(rho_df)
    
    rho_long <- pivot_longer(
      rho_df,
      cols = -Serie_i,
      names_to = "Serie_j",
      values_to = "Rho"
    )
    
    rho_long %>%
      mutate(
        Date = x$Date,
        Serie_i = toupper(trimws(Serie_i)),
        Serie_j = toupper(trimws(Serie_j))
      )
  })
)

# =========================================================
# VaR EWMA 
# =========================================================
VaR_table <- sigma_ewma_table2 %>%
  mutate(
    Serie_i = toupper(trimws(Serie)),
    VaR = Sigma_EWMA * qnorm(alpha0)
  ) %>%
  dplyr::select(Date, Serie_i, VaR)

sigma_clean <- sigma_ewma_table2 %>%
  mutate(Serie = toupper(trimws(Serie))) %>%
  dplyr::select(Date, Serie, Sigma_EWMA)
  
# =========================================================
# Table for Gamma and CoVaR --> Delta CoVaR
# =========================================================
gamma_table <- rho_table_raw %>%
  left_join(sigma_clean %>% rename(Serie_i = Serie, Sigma_i = Sigma_EWMA), by = c("Date", "Serie_i")) %>%
  left_join(sigma_clean %>% rename(Serie_j = Serie, Sigma_j = Sigma_EWMA), by = c("Date", "Serie_j")) %>%
  left_join(VaR_table, by = c("Date", "Serie_j"= "Serie_i")) %>%
  mutate(
    Sigma_i = pmax(Sigma_i, 1e-6),
    Sigma_j = pmax(Sigma_j, 1e-6),
    Rho     = ifelse(is.na(Rho), 0, Rho),
    Ratio   = Sigma_i / Sigma_j,
    Gamma   = Rho * Ratio,
    CoVaR   = Gamma * VaR
  )
   
classi <- cut(c(gamma_table$Rho), breaks = c(min(gamma_table$Rho), -0.0005, 0, 0.0005, max(gamma_table$Rho)))
table(classi)

out_strength <- gamma_table %>%
  group_by(Serie_j) %>%
  summarise(CoVaR_out = abs(mean(CoVaR, na.rm = TRUE))) %>%
  rename(Crypto = Serie_j)

in_strength <- gamma_table %>%
  group_by(Serie_i) %>%
  summarise(CoVaR_in = abs(mean(CoVaR, na.rm = TRUE))) %>%
  rename(Crypto = Serie_i)

covar_combined <- out_strength %>%
  full_join(in_strength, by = "Crypto") %>%
  pivot_longer(
    cols = c(CoVaR_out, CoVaR_in),
    names_to = "Tipo",
    values_to = "CoVaR"
  ) %>%
  mutate(
    Tipo = recode(Tipo,
                  CoVaR_out = "Caused by (shock j)",
                  CoVaR_in  = "Borne by (impact on i)")
  )    

covar_plot <- out_strength %>%
  full_join(in_strength, by = "Crypto") %>%
  mutate(
    CoVaR_out = coalesce(CoVaR_out, 0),
    CoVaR_in  = coalesce(CoVaR_in, 0),
    Net = CoVaR_out - CoVaR_in
  ) %>%
  tidyr::pivot_longer(
    cols = c(CoVaR_out, CoVaR_in),
    names_to = "Tipo",
    values_to = "CoVaR"
  ) %>%
  mutate(
    Tipo = recode(Tipo,
                  CoVaR_out = "Shock transmitted (OUT)",
                  CoVaR_in  = "Shock received (IN)")
  )
  
p1 <- ggplot(covar_plot,
       aes(x = reorder(Crypto, CoVaR),
           y = CoVaR,
           fill = Tipo)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "CoVaR spillovers: transmitted vs received risk",
    x = "Crypto",
    y = "Mean CoVaR",
    fill = ""
  ) +
  theme_minimal() +
  scale_fill_manual(values = c(
    "Shock transmitted (OUT)" = "tomato",
    "Shock received (IN)" = "steelblue"
  )) +
  theme(axis.text.y = element_text(size = 8))
  
p2 <- ggplot(covar_plot %>% distinct(Crypto, Net),
       aes(x = reorder(Crypto, Net), y = Net)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(
    title = "Net CoVaR spillover (OUT - IN)",
    x = "Crypto",
    y = "Net spillover"
  ) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 8))

p_combined <- p1 | p2

pdf("CoVaR_dual_and_net.pdf", width = 12, height = 6)
print(p_combined)
dev.off()

print(p_combined)

# =========================================================
# Function for building network on a single data
# =========================================================
build_network_for_date <- function(df_date) {
  edges <- df_date %>%
    dplyr::filter(!is.na(CoVaR), is.finite(CoVaR)) %>%
    dplyr::select(Serie_i, Serie_j, CoVaR)
  
  if(nrow(edges) == 0) return(NULL)
  
  # Grafo NON diretto
  g <- graph_from_data_frame(edges, directed = FALSE)
  
  # Peso come valore assoluto del CoVaR
  E(g)$weight <- abs(edges$CoVaR)
  
  return(g)
}

# =========================================================
# Louvain community matrix for all the dates 
# =========================================================
community_matrix_list0 <- list()

set.seed(0) 
for(d in unique(gamma_table$Date)) {
  df_sub <- gamma_table %>%
    dplyr::filter(
      Date == d,
      Serie_i != Serie_j,
      !is.na(CoVaR),
      is.finite(CoVaR)
    )
  if(nrow(df_sub) == 0) next
  g <- build_network_for_date(df_sub)
  if(is.null(g) || ecount(g) == 0) next
  com <- cluster_louvain(g)
  community_vector <- membership(com)  
  community_matrix_list0[[as.character(d)]] <- community_vector
}

giorni <- names(community_matrix_list0)
crypto <- names(community_matrix_list0[[1]])

Matriciona <- do.call(cbind, community_matrix_list0)
colnames(Matriciona) <- giorni
rownames(Matriciona) <- crypto

MatricionaNuova <- matrix(0, nrow=nrow(Matriciona), ncol=ncol(Matriciona))
rownames(MatricionaNuova) <- rownames(Matriciona)
colnames(MatricionaNuova) <- colnames(Matriciona)

MatricionaNuova[,1] <- Matriciona[,1]

for (t in 1:(ncol(Matriciona)-1)) {
  col1 <- t
  col2 <- t + 1
  u <- MatricionaNuova[, col1]   
  v <- Matriciona[, col2]
  MaxU <- max(u)
  MaxV <- max(v)
  MaxN <- max(MaxU, MaxV)
  P_list <- permn(1:MaxN)
  P_all  <- do.call(rbind, P_list)
  n_tot  <- nrow(P_all)
  Overlap2 <- integer(n_tot)
  for (idx in 1:n_tot) {
    w <- P_all[idx, v]
    Overlap2[idx] <- sum(u == w)
  }
  im <- which.max(Overlap2)
  best_perm <- P_all[im,]
  MatricionaNuova[, col2] <- best_perm[v]
}

MatricionaNuova2 <- as.matrix(MatricionaNuova)

# write.xlsx(
  # as.data.frame(Matriciona),
  # file = "Matriciona_originale.xlsx",
  # rowNames = TRUE
# )

# write.xlsx(
  # as.data.frame(MatricionaNuova2),
  # file = "Matriciona_riallineata.xlsx",
  # rowNames = TRUE
# )

ordine_crypto <- rownames(MatricionaNuova2)

df_communities <- as.data.frame(MatricionaNuova2) %>%
  rownames_to_column("Node") %>%
  pivot_longer(
    -Node,
    names_to = "Date",
    values_to = "Community"
  ) %>%
  mutate(
    Date = as.Date(as.numeric(Date), origin = "1970-01-01")
  )

node_order <- df_communities %>%
  group_by(Node) %>%
  summarize(first_community = first(Community, order_by = Date)) %>%
  arrange(first_community) %>%
  pull(Node)

df_communities$Node <- factor(df_communities$Node, levels = node_order)

df_communities <- df_communities %>%
  mutate(
    Date_num = as.numeric(Date),
    Date_group = floor(Date_num / 5) * 5,
    Date_group = as.Date(Date_group, origin = "1970-01-01")
  )
    
df_communities$Community <- as.factor(df_communities$Community)

date_breaks <- sort(unique(df_communities$Date_group))

date_labels <- date_breaks[seq(1, length(date_breaks), by = 6)]

pdf("community_evolution_riord.pdf", width = 11.5, height = 7)
ggplot(df_communities, aes(x = Date_group, y = Node, fill = Community)) +
  geom_tile(color = "black", size = 0.1) +
  # scale_fill_viridis_d(option = "plasma", name = "Community") +
  scale_fill_brewer(palette = "Set3", name = "Community") +  # colori più distinti 
scale_x_date(
  breaks = date_labels,
  labels = format(date_labels, "%Y-%m"),
  expand = expansion(mult = 0, add = 0)
) +
theme_minimal() +
theme(
  axis.text.x = element_text(
    angle = 270, vjust = 0.5, hjust = 0, size = 7
  ),
  axis.text.y = element_text(size = 8),
  axis.title = element_blank(),
  legend.position = "bottom",
  legend.direction = "horizontal",
  legend.text = element_text(size = 8),
  legend.title = element_text(size = 9)
) +
ggtitle("Community evolution over time")
dev.off()

# write.csv(df_communities, "community_matrix_list_riordinata.csv", row.names = FALSE)

community_wide <- df_communities %>%
  dplyr::select(Node, Date, Community) %>%
  mutate(Date = as.character(Date)) %>%
  pivot_wider(
    names_from = Date,
    values_from = Community
  ) %>%
  arrange(Node)

matrix_comm <- community_wide %>%
  column_to_rownames("Node") %>%
  mutate(across(everything(), ~as.numeric(as.character(.)))) %>%
  as.matrix()
  
# write.csv(matrix_comm, "community_matrix_riordinata.csv")
        
all_assets <- rownames(MatricionaNuova2)
dates <- colnames(MatricionaNuova2)
dates_numeric <- as.numeric(dates)
dates_converted <- as.Date(dates_numeric, origin = "1970-01-01")

A <- MatricionaNuova2
colnames(A) <- dates_converted

# =========================================================
# Function for CO-OCCURRENCE MATRIX
# =========================================================

calcola_Z <- function(A){

  n <- nrow(A)
  Z <- matrix(0, nrow = n, ncol = n)

  for(i in 1:n){
    for(j in 1:n){

      diff_row <- A[i,] - A[j,]
      num_diff <- length(which(diff_row != 0))

      Z[i,j] <- ncol(A) - num_diff
    }
  }

  return(Z)
}

Z <- calcola_Z(A)

d <- dist(1 - Z / max(Z))
hc <- hclust(d, method = "ward.D2")

ord <- hc$order
Z_ord <- Z[ord, ord]
rownames(Z_ord) <- rownames(A)[ord]
colnames(Z_ord) <- rownames(A)[ord]

pdf("Crypto_Community_Cooccurrence_Ordered.pdf", width=8, height=8)
image.plot(
  1:nrow(Z_ord),
  1:ncol(Z_ord),
  Z_ord,
  col = gray.colors(256, start = 0, end = 1),
  axes = FALSE,
  xlab = "Cryptocurrency",
  ylab = "Cryptocurrency",
  main = "Community Co-occurrence Matrix (Ordered)"
)
axis(1, at = 1:nrow(Z_ord), labels = rownames(Z_ord), las=2, cex.axis=0.6)
axis(2, at = 1:nrow(Z_ord), labels = rownames(Z_ord), las=2, cex.axis=0.6)
dev.off()

# =========================================================
#  Function for Jaccard similarity 
# =========================================================
jaccard_similarity <- function(vec1, vec2) {
  valid <- !is.na(vec1) & !is.na(vec2)
  if(sum(valid) == 0) return(NA)
  vec1 <- vec1[valid]
  vec2 <- vec2[valid]
  same_group <- sum(vec1 == vec2)
  total <- length(vec1)
  return(same_group / total)
}

# =========================================================
#  Jaccard similarity 
# =========================================================
dates <- colnames(A)

jaccard_values <- sapply(2:ncol(A), function(i) jaccard_similarity(A[, i-1], A[, i]))

jaccard_df <- data.frame(
  Date = as.Date(as.numeric(dates[2:ncol(A)]), origin = "1970-01-01"),
  Jaccard = jaccard_values
)

jaccard_df$Jaccard_diff <- c(NA, diff(jaccard_df$Jaccard))

jaccard_df <- jaccard_df %>% drop_na(Date, Jaccard_diff)

p_jaccard_diff <- ggplot(jaccard_df, aes(x = Date, y = Jaccard_diff)) +
  geom_line(color = "red", size = 1) +
  geom_point(color = "darkred", size = 1.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  labs(
    title = "Daily difference of Jaccard Similarity",
    x = "Date",
    y = "Delta Jaccard (t − t−1)"
  ) +

 scale_x_date(
    limits = as.Date(c("2018-09-12", "2026-03-05")),
    date_breaks = "6 months",
    date_labels = "%Y-%m",
    expand = expansion(mult = 0)
  ) +

  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 8),
    axis.text.y = element_text(face = "bold")
  )

ggsave(
  filename = "Daily difference_Jaccard_similarity.pdf",
  plot = p_jaccard_diff,
  width = 11, 
  height = 6 
)
 
# =========================================================
#  Cluster timeline plot
# =========================================================
p_jaccard <- ggplot(jaccard_df, aes(x = Date, y = Jaccard)) +
  geom_line(color = "royalblue1", size = 1) +
  geom_point(color = "royalblue4", size = 1.5) +
  labs(
    title = "Cluster Timeline: Jaccard Similarity of Communities",
    x = "Date",
    y = "Jaccard Similarity (t vs t-1)"
  ) +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_date(
    limits = as.Date(c("2018-09-12", "2026-03-05")),
    date_breaks = "6 months",
    date_labels = "%Y-%m",
    expand = expansion(mult = 0)
  ) +

  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 8),
    axis.text.y = element_text(face = "bold")
  )

ggsave(
  filename = "Cluster_Jaccard_Timeline.pdf",
  plot = p_jaccard,
  width = 11, 
  height = 6  
)

# =========================================================
#	Program for calculating peaks
# =========================================================

A <- as.matrix(MatricionaNuova2)
colnames(A) <- NULL
dates <- colnames(MatricionaNuova2)
dates_numeric <- as.numeric(dates)
dates_converted <- as.Date(dates_numeric, origin = "1970-01-01")
colnames(A) <- dates_converted

community_peak_dates <- function(C, filename = "community_restructuring.pdf"){

  N <- nrow(C)
  T <- ncol(C)

  dates <- as.Date(as.numeric(colnames(C)), origin="1970-01-01")

  communities <- sort(unique(as.vector(C)))
  K <- length(communities)

  build_M <- function(col_t){
    M <- matrix(0, nrow = N, ncol = K)
    for(k in 1:K){
      M[,k] <- as.numeric(col_t == communities[k])
    }
    return(M)
  }

  S <- numeric(T-1)

  for(t in 1:(T-1)){
    
    M_t  <- build_M(C[,t])
    M_t1 <- build_M(C[,t+1])
    
    diff <- abs(M_t1 - M_t)
    
    S[t] <- sum(diff)
  }

  node_changes <- S / 2

  peak_index <- which.max(S) + 1
  peak_date <- dates[peak_index]

date_S <- dates[2:T]

data_inizio <- min(date_S)
data_fine   <- max(date_S)

pdf(filename, width = 12, height = 6)

plot(date_S, S,
     type = "l",
     lwd = 3,
     col = "dodgerblue1",
     xlab = "",
     ylab = "Community restructuring intensity",
     main = "Network community restructuring",
     xaxt = "n",
     xlim = c(data_inizio, data_fine),
     xaxs = "i")

abline(v = peak_date, col = "red", lty = 2, lwd = 2)

date_ticks <- seq(
  as.Date(format(data_inizio, "%Y-%m-01")),
  data_fine,
  by = "6 months"
)

axis.Date(1,
          at = date_ticks,
          format = "%Y-%m",
          las = 2,
          cex.axis = 0.8)
dev.off()

  return(list(
    peak_time = peak_index,
    peak_date = peak_date,
    S = S,
    node_changes = node_changes
  ))
}

result_peak <- community_peak_dates(A)
result_peak$peak_date

result_peak$S

df_S <- data.frame(
  Date = as.Date(as.numeric(colnames(A))[-1], origin="1970-01-01"),
  Intensity = result_peak$S
)

head(df_S)
# write_xlsx(df_S, "df_S.xlsx")

threshold <- quantile(df_S$Intensity, 0.9)

peak_dates_high <- df_S$Date[df_S$Intensity >= threshold]

dates <- as.Date(as.numeric(colnames(A)), origin="1970-01-01")
T <- ncol(A)

nodes_changed <- function(A, dates_of_interest){
  changed_list <- list()
  for(d in dates_of_interest){
    t <- which(dates == d)
    if(t > 1){  # confronto con giorno precedente
      changed_nodes <- which(A[,t] != A[,t-1])
      changed_list[[as.character(d)]] <- changed_nodes
    }
  }
  return(changed_list)
}

nodes_peak <- nodes_changed(A, peak_dates_high)

peak_dates <- as.Date(as.numeric(names(nodes_peak)), origin="1970-01-01")

# =========================================================
# Visualization of nodes and association of events with peaks
# =========================================================

df_nodes_peak <- do.call(rbind, lapply(names(nodes_peak), function(d){
  data.frame(
    Date = as.Date(as.numeric(d), origin = "1970-01-01"),
    Node = rownames(A)[nodes_peak[[d]]]
  )
}))

all_nodes <- unique(df_nodes_peak$Node)

# =========================================================
# Dataset: events
# =========================================================
events_clean <- data.frame(
  Date = as.Date(c(
    # ===== MARKET & SYSTEMIC EVENTS =====
    "2018-01-16",  # Crypto peak to crash (CoinMarketCap peak period)
    "2020-03-12",  # COVID crash
    "2021-02-08",  # Tesla SEC filing BTC
    "2021-09-07",  # El Salvador BTC legal tender
    
    # ===== HACKS (fonti FBI / Chainalysis) =====
    "2020-09-25",  # KuCoin hack
    "2021-08-10",  # Poly Network hack
    "2022-03-23",  # Ronin hack
    
    # ===== MARKET COLLAPSE / CONTAGION =====
    "2022-05-12",  # Terra/LUNA collapse (UST depeg climax)
    "2022-06-12",  # Celsius withdrawals halt
    "2022-07-05",  # Voyager bankruptcy filing
    "2022-11-11",  # FTX bankruptcy
    
    # ===== REGULATION / LEGAL =====
    "2023-06-05",  # SEC vs Binance
    "2023-06-06",  # SEC vs Coinbase
    "2024-01-10"   # SEC approval spot BTC ETF
  )),
  
  Asset = c(
    "All","All","BTC","BTC",
    "All","All","All",
    "LUNA","All","All","All",
    "All","All","BTC"
  ),
  
  Event = c(
    "Crypto market peak-to-crash (2018 cycle)",
    "COVID-19 global market crash",
    "Tesla discloses Bitcoin purchase (SEC filing)",
    "Bitcoin legal tender in El Salvador",
    
    "KuCoin exchange hack (~$280M)",
    "Poly Network hack (~$610M)",
    "Ronin Network hack (~$625M)",
    
    "Terra/LUNA collapse (UST depeg)",
    "Celsius halts withdrawals",
    "Voyager Digital bankruptcy filing",
    "FTX bankruptcy (Chapter 11)",
    
    "SEC lawsuit vs Binance",
    "SEC lawsuit vs Coinbase",
    "SEC approval spot Bitcoin ETF"
  ),
  
  Category = c(
    "Market Crash","Market Crash","Adoption","Regulation",
    "Hack","Hack","Hack",
    "Market Crash","Exchange Collapse","Exchange Collapse","Exchange Collapse",
    "Regulation","Regulation","Regulation"
  )
)

# =========================================================
# MACRO EVENTS
# =========================================================

macro_events_clean <- data.frame(
  Date = as.Date(c(
    "2019-07-31",  # First rate cut
    "2020-03-15",  # Emergency cut to zero
    "2021-11-03",  # Taper announcement
    "2022-03-16",  # First hike cycle
    "2022-06-15",  # 75bps hike
    "2022-09-21",  # Continued tightening
    "2023-03-22",  # Banking stress + hike
    "2023-07-26",  # Last hike
    "2024-06-06"   # ECB rate cut
  )),
  
  Asset = "All",
  
  Event = c(
    "FED first rate cut (post-2008)",
    "FED emergency rate cut to 0%",
    "FED tapering announcement",
    "FED begins tightening cycle",
    "FED 75bps rate hike",
    "FED aggressive tightening",
    "FED hike during banking stress",
    "FED final rate hike",
    "ECB first rate cut post-inflation"
  ),
  
  Category = "Monetary Policy"
)

additional_events <- data.frame(
  Date = as.Date(c(

    # =====================================================
    # REGULATION / RESTRICTIONS
    # =====================================================
    "2021-05-18",  # China crackdown
    "2021-09-24",  # China crypto ban
    "2024-05-23",  # ETH ETF approval
    "2025-07-18",  # GENIUS Act signed

    # =====================================================
    # INSTITUTIONAL / ADOPTION
    # =====================================================
    "2020-10-21",  # PayPal crypto
    "2021-04-14",  # Coinbase IPO
    "2021-10-19",  # ProShares BTC ETF
    "2024-01-11",  # BTC ETF trading launch

    # =====================================================
    # STABLECOINS
    # =====================================================
    "2023-03-11",  # USDC depeg

    # =====================================================
    # BANKING CRISIS
    # =====================================================
    "2023-03-10",  # Silicon Valley Bank
    "2023-03-12",  # Signature Bank

    # =====================================================
    # PROTOCOL / TECHNOLOGY
    # =====================================================
    "2021-08-05",  # EIP-1559
    "2022-09-15",  # Ethereum Merge
    "2024-04-20",  # Bitcoin Halving

    # =====================================================
    # HACKS
    # =====================================================
    "2022-02-02",  # Wormhole
    "2023-11-10",  # Poloniex
    "2023-12-31",  # Orbit Bridge

    # =====================================================
    # EXCHANGE / CONTAGION
    # =====================================================
    "2022-11-28",  # BlockFi bankruptcy
    "2023-01-19",  # Genesis bankruptcy
    "2024-03-19",  # Genesis settlement

    # =====================================================
    # GEOPOLITICAL EVENTS
    # =====================================================
    "2022-02-24",  # Russia-Ukraine invasion

    # =====================================================
    # LEGAL / ENFORCEMENT
    # =====================================================
    "2023-11-21",  # Binance settlement
    "2024-08-07"   # Ripple partial legal resolution
  )),

  Asset = c(
    "All","All","ETH","All",
    "BTC","COIN","BTC","BTC",
    "USDC",
    "All","All",
    "ETH","ETH","BTC",
    "All","All","All",
    "All","All","All",
    "All",
    "BNB","XRP"
  ),

  Event = c(
    "China crypto mining crackdown",
    "China declares crypto transactions illegal",
    "SEC approval spot Ethereum ETF",
    "GENIUS Act signed into law",

    "PayPal launches cryptocurrency services",
    "Coinbase IPO on Nasdaq",
    "First US Bitcoin Futures ETF launch",
    "Spot Bitcoin ETF begins trading",

    "USDC depeg during banking crisis",

    "Silicon Valley Bank collapse",
    "Signature Bank closure",

    "Ethereum EIP-1559 upgrade",
    "Ethereum Merge (Proof-of-Stake)",
    "Bitcoin fourth halving",

    "Wormhole bridge hack (~$325M)",
    "Poloniex exchange hack (~$100M)",
    "Orbit Bridge hack (~$81M)",

    "BlockFi bankruptcy filing",
    "Genesis Global Capital bankruptcy",
    "Genesis settlement with regulators",

    "Russia-Ukraine invasion",

    "Binance $4.3B settlement with US authorities",
    "Ripple partial legal victory / settlement phase"
  ),

  Category = c(
    "Regulatory Restriction",
    "Regulatory Restriction",
    "Regulatory Approval",
    "Regulation",

    "Corporate Adoption",
    "Institutional Adoption",
    "ETF",
    "ETF",

    "Stablecoin Crisis",

    "Banking Crisis",
    "Banking Crisis",

    "Technology Upgrade",
    "Technology Upgrade",
    "Protocol Event",

    "Hack",
    "Hack",
    "Hack",

    "Exchange Collapse",
    "Exchange Collapse",
    "Legal Resolution",

    "Geopolitical Shock",

    "Legal Enforcement",
    "Legal Resolution"
  )
)

events_final <- bind_rows(
  events_clean,
  macro_events_clean,
  additional_events
) %>%
  mutate(
    Category = case_when(

      # =========================
      # MARKET CRASH
      # =========================
      Event %in% c(
        "Crypto market peak-to-crash (2018 cycle)",
        "COVID-19 global market crash",
        "Terra/LUNA collapse (UST depeg)",
        "FTX bankruptcy (Chapter 11)"
      ) ~ "Market Crash",

      # =========================
      # MONETARY POLICY
      # =========================
      Event %in% c(
        "FED first rate cut (post-2008)",
        "FED emergency rate cut to 0%",
        "FED tapering announcement",
        "FED begins tightening cycle",
        "FED 75bps rate hike",
        "FED aggressive tightening",
        "FED hike during banking stress",
        "FED final rate hike",
        "ECB first rate cut post-inflation",
        "Silicon Valley Bank collapse",
        "Signature Bank closure",
        "USDC depeg during banking crisis"
      ) ~ "Monetary Policy",

      # =========================
      # MARKET BULL 
      # =========================
      Event %in% c(
        "Tesla discloses Bitcoin purchase (SEC filing)",
        "Bitcoin legal tender in El Salvador",
        "PayPal launches cryptocurrency services",
        "Coinbase IPO on Nasdaq",
        "First US Bitcoin Futures ETF launch",
        "Spot Bitcoin ETF begins trading",
        "SEC approval spot Bitcoin ETF",
        "SEC approval spot Ethereum ETF",
        "GENIUS Act signed into law",
        "Ethereum EIP-1559 upgrade",
        "Ethereum Merge (Proof-of-Stake)",
        "Bitcoin fourth halving"
      ) ~ "Market Bull",

      # =========================
      # HACK
      # =========================
      Category == "Hack" ~ "Hack",

      # =========================
      # EXCHANGE COLLAPSE
      # =========================
      Category == "Exchange Collapse" ~ "Exchange Collapse",

      # =========================
      # REGULATION
      # =========================
      Category %in% c(
        "Regulation",
        "Regulatory Restriction",
        "Regulatory Approval",
        "Legal Enforcement",
        "Legal Resolution"
      ) ~ "Regulation",

      # =========================
      # GEOPOLITICAL
      # =========================
      Category == "Geopolitical Shock" ~ "Geopolitical Shock",

      TRUE ~ Category
    )
  ) %>%
  arrange(Date)

# ============================================================
# SUPPLEMENTARY TABLE - MARKET-WIDE EVENTS
# Louvain Analysis of Cryptocurrencies' Reaction to Market-Wide Events
# ============================================================

stopifnot(exists("events_final"))
required <- c("Date", "Event", "Asset", "Category")
stopifnot(all(required %in% names(events_final)))

window_days_supp <- if (exists("window_days")) window_days else 3L

tabella_eventi <- events_final %>%
  transmute(
    Date = as.Date(Date),
    Event = as.character(Event),
    Source = NA_character_, 
    Category = as.character(Category),
    `Affected asset/market` = ifelse(
      is.na(Asset) | Asset == "All", "Cryptocurrency market", as.character(Asset)
    ),
    `Event window` = paste0(
      format(Date - window_days_supp, "%Y-%m-%d"),
      " to ",
      format(Date + window_days_supp, "%Y-%m-%d")
    )
  ) %>%
  arrange(Date, Event)

categorie_attese <- c(
  "Hack", "Exchange Collapse", "Market Crash", "Market Bull",
  "Monetary Policy", "Regulation", "Geopolitical Shock"
)
if (any(!tabella_eventi$Category %in% categorie_attese)) {
  warning("Sono presenti categorie non comprese nelle sette categorie attese.")
}
if (anyDuplicated(tabella_eventi[c("Date", "Event")])) {
  warning("Sono presenti coppie Data-Evento duplicate: controllare.")
}

inizio_campione <- as.Date("2018-09-13")
fine_campione   <- as.Date("2026-03-05")
fuori_campione <- tabella_eventi %>%
  filter(Date < inizio_campione | Date > fine_campione)

wb <- createWorkbook()
addWorksheet(wb, "Supplementary events")
addWorksheet(wb, "Controlli")
writeDataTable(wb, "Supplementary events", tabella_eventi, tableStyle = "TableStyleMedium2")
writeData(wb, "Controlli", "Eventi al di fuori del periodo campionario dichiarato", startRow = 1)
writeData(wb, "Controlli", fuori_campione, startRow = 3)
setColWidths(wb, "Supplementary events", cols = 1:6, widths = c(13, 48, 30, 22, 25, 28))
setColWidths(wb, "Controlli", cols = 1:6, widths = "auto")
freezePane(wb, "Supplementary events", firstRow = TRUE)
saveWorkbook(wb, "Supplementary_Table_Events.xlsx", overwrite = TRUE)

write.csv(tabella_eventi, "Supplementary_Table_Events.csv", row.names = FALSE, na = "")

cat("Eventi esportati:", nrow(tabella_eventi), "\n")
print(table(tabella_eventi$Category))
cat("Fonti da integrare:", sum(is.na(tabella_eventi$Source)), "\n")
cat("Eventi fuori campione:", nrow(fuori_campione), "\n")
      
events <- events_final 

# =========================================================
# Associating events to peak nodes
# =========================================================
window_days <- 3

df_nodes_peak <- df_nodes_peak %>%
  mutate(Start_window = Date - window_days,
         End_window   = Date + window_days,
         Has_Event = FALSE)

df_events_peak <- df_nodes_peak %>%
  rowwise() %>%
  mutate(
    Event_in_window = list(events$Event[
      (events$Asset == Node | events$Asset == "All") &
        events$Date >= Start_window & events$Date <= End_window
    ]),
    Event_Category = list(events$Category[
      (events$Asset == Node | events$Asset == "All") &
        events$Date >= Start_window & events$Date <= End_window
    ]),
    Has_Event = ifelse(length(Event_in_window) > 0, TRUE, FALSE)
  ) %>%
  unnest(c(Event_in_window, Event_Category), keep_empty = TRUE)

write_xlsx(df_events_peak, "nodes_peak_events.xlsx")

event_counts <- df_events_peak %>%
  filter(!is.na(Event_Category)) %>%
  group_by(Event_Category) %>%
  summarise(Frequency = n()) %>%
  mutate(Percent = round(100 * Frequency / sum(Frequency), 1))

pie_peaks <- ggplot(event_counts, aes(x = "", y = Frequency, fill = Event_Category)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y") +
  geom_text(aes(label = ifelse(Percent > 3, paste0(Percent, "%"), "")),
            position = position_stack(vjust = 0.5),
            size = 4,
            color = "black") +
  labs(title = "Distribution of crypto event categories",
       fill = "Event Category") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12),
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10)
  )

ggsave(
  filename = "pie_peaks.pdf",
  plot = pie_peaks,
  width = 6.5,   
  height = 4   
)
  
node_order <- df_events_peak %>%
  group_by(Node) %>%
  summarise(Freq = n()) %>%
  arrange(Freq) %>%
  pull(Node)

df_events_peak$Node <- factor(df_events_peak$Node, levels = node_order)

data_inizio <- as.Date("2018-09-12")
data_fine   <- as.Date("2026-03-05")

date_ticks <- sort(unique(c(
  data_inizio,
  seq(as.Date("2018-10-01"),
      as.Date("2026-02-01"),
      by = "1 month"),
  data_fine
)))

# Adjustment for extreme ticks (5 days)
date_ticks[1] <- date_ticks[1] - 7
date_ticks[length(date_ticks)] <- date_ticks[length(date_ticks)] -1

events_peak <- ggplot(df_events_peak, aes(x = Date, y = Node)) +

  # =====================================================
  # 1. BACKGROUND: All NA + FALSE events
  # =====================================================
  geom_point(
    data = df_events_peak %>%
      dplyr::filter(is.na(Event_Category)),
    aes(group = 1),
    color = "gray85",
    size = 2,
    alpha = 0.85
  ) +

  # =====================================================
  # 2. OVERLAY: only NOT-NA events
  # =====================================================
  geom_point(
    data = df_events_peak %>%
      dplyr::filter(!is.na(Event_Category)),
    aes(fill = Event_Category),
    shape = 21,
    color = "gray20",
    stroke = 0.2,
    size = 2.5,
    alpha = 0.85
  ) +

  # =====================================================
  # PALETTE
  # =====================================================
  scale_fill_manual(
    values = c(
      "Hack" = "#E41A1C",
      "Exchange Collapse" = "#984EA3",
      "Market Crash" = "#377EB8",
      "Market Bull" = "#4DAF4A",
      "Monetary Policy" = "#FF7F00",
      "Regulation" = "#FFD92F",
      "Geopolitical Shock" = "#000000"
    ),
    na.value = "gray70"
  ) +

scale_x_date(
  limits = c(data_inizio - 7, data_fine - 1),
  breaks = date_ticks,
  date_labels = "%Y-%m",
  expand = expansion(mult = 0)
) +

  labs(
    title = "Assets shifting community in response to real crypto events",
    x = "Peak date",
    y = "Asset / Node",
    fill = "Event category"
  ) +

  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7),
    legend.position = "bottom"
  )
    
ggsave(
  filename = "Events_peak.pdf",
  plot = events_peak,
  width = 12,   
  height = 8   
)

event_counts_date <- df_events_peak %>%
  group_by(Date, Event_Category) %>%
  summarise(Peaks = n(), .groups = "drop")

event_matrix <- event_counts_date %>%
  mutate(Event_Category = ifelse(is.na(Event_Category), "No_Event", Event_Category)) %>%
  pivot_wider(names_from = Event_Category,
              values_from = Peaks,
              values_fill = 0) %>%
  arrange(Date)

# =========================================================
#	Rolling HHI (14 days)
# ========================================================= 
counts_matrix <- as.matrix(event_matrix[,-1])

rolling_counts <- rollapply(
  counts_matrix,
  width = 14,
  FUN = function(x) colSums(x),
  by.column = FALSE,
  align = "right",
  fill = NA
)

shares <- rolling_counts / rowSums(rolling_counts, na.rm = TRUE)

N <- ncol(shares)

HHI <- rowSums(shares^2, na.rm = TRUE)

HHI_norm <- (HHI - 1/N) / (1 - 1/N)

HHI_rolling <- data.frame(
  Date = event_matrix$Date,
  HHI_norm = HHI_norm
)

# =========================================================
#		plot
# =========================================================

community_shifts <- df_events_peak %>%
  group_by(Date) %>%
  summarise(N_shifts = n())
  
plot_data <- HHI_rolling %>%
  left_join(community_shifts, by = "Date")

hhi_threshold <- 0.8

#   PANEL A — Normalized HHI
pA <- ggplot(plot_data, aes(x = Date, y = HHI_norm)) +
  
  geom_line(color = "steelblue4", size = 0.9) +
  
  geom_hline(yintercept = hhi_threshold,
             linetype = "dashed",
             color = "grey40",
             linewidth = 0.6) +
  
  scale_y_continuous(name = "Normalized HHI (14-day rolling)") +
  # scale_x_date(date_labels = "%b %Y", date_breaks = "1 months") +
  
 scale_x_date(
    limits = as.Date(c("2018-09-12", "2026-03-05")),
    date_breaks = "6 months",
    date_labels = "%Y-%m",
    expand = expansion(mult = 0)
  ) +

  labs(title = "Panel A: Event concentration") +
  
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

#   PANEL B — Community Shifts
pB <- ggplot(plot_data, aes(x = Date, y = N_shifts)) +
  
  geom_line(color = "grey20", size = 0.8) +
  
  scale_y_continuous(name = "Daily Community Shifts") +
  
 scale_x_date(
    limits = as.Date(c("2018-09-12", "2026-03-05")),
    date_breaks = "6 months",
    date_labels = "%Y-%m",
    expand = expansion(mult = 0)
  ) +

  labs(title = "Panel B: Network reassignments") +
  
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

panel_plot <- pA / pB +
  plot_annotation(
    title = "Event concentration and crypto network community shifts",
    theme = theme(plot.title = element_text(face = "bold", size = 14))
  )

ggsave(
  filename = "HHI-community shifts.pdf",
  plot = panel_plot,
  width = 12,   
  height = 6   
)
          
# =========================================================
#	Community Hausdorff
# =========================================================

community_hausdorff <- function(C){
  N <- nrow(C)
  T <- ncol(C)
  K <- max(C)
  Ncomm <- matrix(0, nrow = K, ncol = T)
  
  for(t in 1:T){
    for(k in 1:K){
      Ncomm[k,t] <- sum(C[,t] == k)
    }
  }
  rates <- Ncomm[,2:T] - Ncomm[,1:(T-1)]
  hausdim <- numeric(K)
  for(k in 1:K){
    x <- rates[k,]
    hausdim[k] <- hausdorff_boxcount(x)    
  }
  list(rates = rates, hausdim = hausdim)
}


hausdorff_boxcount <- function(x){
  x <- as.vector(x)
  n <- length(x)
  scales <- floor(10^(seq(log10(1), log10(n/2), length.out = 10)))
  Nbox <- numeric(length(scales))
  for(i in seq_along(scales)){
    s <- scales[i]
    nb <- ceiling(n/s)
    count <- 0
    for(b in 1:nb){
      start <- (b-1)*s + 1
      end <- min(b*s, n)
      segment <- x[start:end]
      if((max(segment) - min(segment)) > 0){
        count <- count + 1
      }
    }
    Nbox[i] <- count
  }
  valid <- Nbox > 0
  fit <- lm(log(Nbox[valid]) ~ log(1/scales[valid]))
  D <- coef(fit)[2]
  return(D)
}

result <- community_hausdorff(A)

result$hausdim

# =========================================================
#	Community tile change rate
# =========================================================

rates_df <- melt(result$rates)
colnames(rates_df) <- c("Community", "Time", "ChangeRate")

Date = as.Date(as.numeric(colnames(A))[-1], origin="1970-01-01")
rates_df$Date <- Date[rates_df$Time]

rates_nonzero <- rates_df %>% filter(ChangeRate != 0)

comm_change_rate <- ggplot(rates_nonzero, aes(x = Date, y = ChangeRate)) +
  geom_hline(yintercept = 0, color = "grey80", linewidth = 0.3) +
  
  geom_segment(
    aes(xend = Date, yend = 0, color = ChangeRate > 0),
    linewidth = 0.5
  ) +
  
  geom_point(
    aes(color = ChangeRate > 0),
    size = 0.9,
    alpha = 0.9
  ) +
  
facet_wrap(
  ~ Community,
  ncol = 1,
  strip.position = "right",
  labeller = labeller(
    Community = function(x) paste("Community", x)
  )
) +
  
  scale_color_manual(
    values = c("TRUE" = "#2166AC", "FALSE" = "#B2182B"),
    labels = c("Negative change", "Positive change"),
    name = "Direction"
  ) +
  
 scale_x_date(
    limits = as.Date(c("2018-09-12", "2026-03-05")),
    date_breaks = "6 months",
    date_labels = "%Y-%m",
    expand = expansion(mult = 0)
  ) +

  labs(
    title = "Community change dynamics",
    x = "Time",
    y = "Change rate"
  ) +
  
  theme_minimal(base_size = 9) +
  
  theme(
  strip.placement = "outside",
  strip.text.y.right = element_text(angle = 0, face = "bold"),
  strip.background = element_blank(),
    axis.text.x = element_text(angle = 90, hjust = 1, size = 7),
    axis.text.y = element_text(size = 7),
    
    panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    
    legend.position = "none"
  )
  
ggsave(
  filename = "Comm_change_rate.pdf",
  plot = comm_change_rate,
  width = 12,   
  height = 8   
)
  

# --------------- Grafico interattivo
rates <- result$rates
K <- nrow(rates)
dates1 <- as.Date(as.numeric(colnames(A)), origin="1970-01-01")
time <- dates[2:length(dates1)]  # allinea Time ai tassi

time_label <- format(time, "%b %Y")  # es: "Set 2018"

K <- nrow(result$rates)
df <- data.frame(
  Time = rep(time, times = K),
  Community = factor(rep(1:K, each = ncol(result$rates))),
  ChangeRate = as.vector(t(result$rates)),
  Hausdorff = rep(result$hausdim, each = ncol(result$rates))
)

df <- df %>%
  group_by(Community) %>%
  mutate(
    q90_H = quantile(Hausdorff, 0.90, na.rm = TRUE),
    MarkerSize = case_when(
      is.na(Hausdorff) ~ 2,
      Hausdorff >= q90_H ~ 11,
      TRUE ~ 2
    )
  ) %>%
  ungroup()

# Preparazione dei dati per la rappresentazione
df_plot <- df %>%
  mutate(
    Community = factor(Community),
    Time = as.Date(Time)
  ) %>%
  group_by(Community) %>%
  mutate(
    H_value = first(Hausdorff),
    Panel = paste0(
      "Community ", Community,
      "  |  Box-counting exponent = ",
      sprintf("%.3f", H_value)
    )
  ) %>%
  ungroup()

# Ordine dei pannelli
df_plot$Panel <- factor(
  df_plot$Panel,
  levels = unique(df_plot$Panel)
)

# Grafico
p <- ggplot(
  df_plot,
  aes(x = Time, y = ChangeRate)
) +
  geom_line(
    color = "grey60",
    linewidth = 0.25,
    alpha = 0.5
  ) +
  geom_point(
    aes(color = Community),
    size = 0.6,
    alpha = 0.8
  ) +
  facet_wrap(
    ~ Panel,
    ncol = 1,
    scales = "fixed"
  ) +
  scale_color_manual(
    values = c(
      "1" = "#E64B35",
      "2" = "#4DBBD5",
      "3" = "#00A087",
      "4" = "#7E6148",
      "5" = "#B09C85"
    )
  ) +
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y"
  ) +
  labs(
    title = "Community size changes over time",
    x = "Year",
    y = "Change in community size"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    strip.text = element_text(
      face = "bold",
      size = 10
    ),
    axis.text.x = element_text(angle = 0)
  )

ggsave(
  "comm_change_hausdorff2.pdf",
  plot = p,
  width = 12,
  height = 11
)

# =========================================================
# =========================================================
#					End 
# =========================================================
# =========================================================

