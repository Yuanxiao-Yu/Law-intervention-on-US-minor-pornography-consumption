library(ggplot2)
library(dplyr)
library(panelView)
library(zoo)
library(tidyverse)
library(forecast)
library(tseries)
library(broom)
library(knitr)
library(purrr)


treated <- read_rds("treated.rds")

treated <- treated |> 
  mutate(
    Population = `Total Unique Visitors (000)` * 1000,
    date = as.Date(date),
    group = factor(ifelse(is.target == 1, "Minor", "Adult"), 
                   levels = c("Adult", "Minor")),
    total_minutes = `Total Minutes (MM)` * 1000000,
    month = month(date),
    Average_minutes = `Average Minutes per Visitor`,
    ID = factor(as.character(ID)),
    Reach = `% Reach` / 100
  ) |> 
  select(-c(`Total Minutes (MM)`, `Total Unique Visitors (000)`,`Average Minutes per Visitor`, `% Reach`))


target_ids <- c(
  "Waco_Killeen", 
  "Austin", 
  "San_Antonio", 
  "Birmingham", 
  "Ft_Myers_Cape_Coral", 
  "Albany_Schenectady",
  "Boston",
  "Indianapolis"
)


remove_extreme_spikes <- function(x) {
  med <- median(x, na.rm = TRUE)
  mad_val <- mad(x, constant = 1.4826, na.rm = TRUE)
  
  threshold <- med + 5 * mad_val
  x[x > threshold] <- NA
  
  return(x)
}

# 3. 执行处理
treated <- treated %>%
  arrange(ID, date) %>% 
  group_by(ID) %>%
  mutate(
    total_minutes = na.approx(remove_extreme_spikes(total_minutes), na.rm = FALSE, rule = 2),
    
    Average_minutes = na.approx(remove_extreme_spikes(Average_minutes), na.rm = FALSE, rule = 2),
    
    Reach = na.approx(Reach, na.rm = FALSE, rule = 2)
  )%>%
  ungroup()


arima_model <- function(treated, target_col) {
  
  treated <- treated %>%
    rename(Value = all_of(target_col))
  
  # --- B. ARIMA Intervention Model (Xreg) ---
  
  fit_intervention_model <- function(treated) {
    ts_y <- ts(treated$Value, frequency = 12)
    xreg_treated <- treated$treated
    tryCatch({
      auto.arima(ts_y, xreg = xreg_treated, seasonal = TRUE)
    }, error = function(e) NULL)
  }
  
  results <- treated %>%
    group_by(ID) %>%
    nest() %>%
    mutate(model = map(data, fit_intervention_model)) %>%
    filter(!map_lgl(model, is.null)) %>%
    mutate(coefs = map(model, ~broom::tidy(.))) %>%
    unnest(coefs) %>%
    filter(term == "xreg") %>%
    mutate(
      statistic = estimate / std.error,
      p.value = 2 * (1 - pnorm(abs(statistic)))
    ) %>%
    ungroup() %>%
    mutate(
      p_adj_fdr = p.adjust(p.value, method = "BH")
    ) %>%
    select(ID, term, estimate, std.error, p_adj_fdr)
  
  # --- C. Residual ACF Plot ---
  
  model_results <- treated %>%
    group_by(ID) %>%
    nest() %>%
    mutate(model = map(data, fit_intervention_model)) %>%
    filter(!map_lgl(model, is.null)) %>%
    mutate(residuals = map(model, ~as.numeric(residuals(.))))
  
  resid_acf_treated <- model_results %>%
    mutate(
      acf_obj = map(residuals, ~acf(., lag.max = 24, plot = FALSE)),
      n_obs = map_dbl(residuals, length)
    ) %>%
    mutate(
      lag = map(acf_obj, ~ .x$lag[, 1, 1]),
      acf = map(acf_obj, ~ .x$acf[, 1, 1])
    ) %>%
    unnest(c(lag, acf)) %>%
    filter(lag > 0) %>%
    mutate(ci_bound = 1.96 / sqrt(n_obs))
  
  p_acf <- ggplot(resid_acf_treated, aes(x = lag, y = acf)) +
    geom_segment(aes(xend = lag, yend = 0)) +
    geom_hline(aes(yintercept = ci_bound), color = "blue", linetype = "dashed") +
    geom_hline(aes(yintercept = -ci_bound), color = "blue", linetype = "dashed") +
    facet_wrap(~ID) +
    theme_bw() +
    labs(title = paste("ACF of Residuals -", target_col),
         subtitle = "Ideal: All bars should remain within blue dashed lines",
         y = "Autocorrelation")
  
  
  # --- D. Counterfactual Prediction (Main Analysis) ---
  
  fit_pre_intervention_and_forecast <- function(treated) {
    train_treated <- treated %>% filter(treated == 0) %>% arrange(date)
    test_treated  <- treated %>% filter(treated == 1) %>% arrange(date)
    
    if (nrow(train_treated) < 6 || nrow(test_treated) < 3) return(NULL)
    
    ts_train <- ts(train_treated$Value, frequency = 12, start = c(2021, 10))
    
    fit <- tryCatch({
      auto.arima(ts_train, seasonal = TRUE, D = 1)
    }, error = function(e) NULL)
    
    if (is.null(fit)) return(NULL)
    
    h_horizon <- nrow(test_treated)
    fc <- forecast(fit, h = h_horizon, bootstrap = TRUE, npaths = 1000)
    
    df_history <- train_treated %>%
      mutate(Type = "History (Pre-Law)", Forecast = NA, Lo95 = NA, Hi95 = NA)
    
    df_forecast <- test_treated %>%
      mutate(
        Type = "Actual (Post-Law)",
        Forecast = as.numeric(fc$mean),
        Lo95 = as.numeric(fc$lower[,2]),
        Hi95 = as.numeric(fc$upper[,2])
      )
    
    bind_rows(df_history, df_forecast)
  }
  
  plot_treated_counterfactual <- treated %>%
    group_by(ID) %>%
    nest() %>%
    mutate(results = map(data, fit_pre_intervention_and_forecast)) %>%
    filter(!map_lgl(results, is.null)) %>%
    select(ID, results) %>%
    unnest(results) %>%
    mutate(
      Lo95 = pmax(Lo95, 0),
      Forecast = pmax(Forecast, 0), 
      Hi95 = pmax(Hi95, 0)
    )
  
  p_counterfactual <- ggplot(plot_treated_counterfactual, aes(x = date)) +
    geom_ribbon(aes(ymin = Lo95, ymax = Hi95), fill = "red", alpha = 0.2) +
    geom_line(aes(y = Forecast, color = "Counterfactual Prediction"), size = 0.8, na.rm = TRUE) +
    geom_line(aes(y = Value, color = "Actual treated"), size = 0.8) +
    facet_wrap(~ID, scales = "free_y") +
    scale_y_continuous(limits = c(0, NA)) +
    scale_color_manual(values = c("Actual treated" = "black", "Counterfactual Prediction" = "red")) +
    theme_bw() +
    labs(
      title = paste("Impact Analysis:", target_col),
      subtitle = "Red Dashed: Expected trend if no law passed (with 95% CI)",
      y = target_col
    ) +
    theme(legend.position = "bottom")
  
  
  # --- E. Impact Summary Table ---
  
  impact_summary <- plot_treated_counterfactual %>%
    filter(!is.na(Forecast)) %>% 
    mutate(difference = Value - Forecast) %>%
    group_by(ID) %>%
    summarise(
      Avg_Effect = mean(difference, na.rm = TRUE),
      Total_Effect = sum(difference, na.rm = TRUE),
    ) %>%
    arrange(desc(Avg_Effect))
  
  
  # --- G. Forest Plot ---
  
  forest_treated <- results %>%
    mutate(
      conf.low  = estimate - 1.96 * std.error,
      conf.high = estimate + 1.96 * std.error,
      Significance = ifelse(p_adj_fdr < 0.05, "Significant", "Not Significant"),
      ID_sorted = reorder(ID, estimate)
    )
  
  p_forest <- ggplot(forest_treated, aes(x = estimate, y = ID_sorted)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray50", size = 1) +
    geom_errorbar(aes(xmin = conf.low, xmax = conf.high), height = 0.3, size = 0.8) +
    geom_point(size = 3) +
    labs(
      title = paste("Estimated Impact (Forest Plot) -", target_col),
      x = "Estimated Change",
      y = "Market"
    ) +
    theme_bw() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      axis.text.y = element_text(size = 11, face = "bold")
    )
  
  return(list(
    results_table = results,
    impact_summary = impact_summary,
    plot_acf = p_acf,
    plot_counterfactual = p_counterfactual,
    plot_forest = p_forest
  ))
}

total_minutes <- arima_model(treated, "total_minutes")
total_minutes$plot_counterfactual
total_minutes$results_table
total_minutes$impact_summary
ggplot(treated, aes(date, `Total Minutes (MM)`)) +
  # 1. 在这里把 treated 转为 factor，确保它是离散分类变量
  geom_line(aes(col = factor(treated))) + 
  
  facet_wrap(~ID, scales = "free_y") +
  theme_minimal() +
  
  # 2. 手动指定颜色：0=黑色，1=红色
  scale_color_manual(values = c("0" = "black", "1" = "red")) +
  
  # 可选：修改图例名称，去掉 factor(treated) 这种代码字眼
  labs(color = "Treated Status")
