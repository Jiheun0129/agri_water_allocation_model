mean_all <- function(zero_df, year) {
  score_vec <- c(
    sum(zero_df$A1) / sum(year$A1), sum(zero_df$A2) / sum(year$A2), sum(zero_df$A3) / sum(year$A3),
    sum(zero_df$A4) / sum(year$A4), sum(zero_df$A5) / sum(year$A5), sum(zero_df$A6) / sum(year$A6),
    sum(zero_df$I1) / sum(year$I1), sum(zero_df$A9) / sum(year$A9),
    sum(zero_df$A7) / sum(year$A7), sum(zero_df$I2) / sum(year$I2), sum(zero_df$I3) / sum(year$I3),
    sum(zero_df$A8) / sum(year$A8), sum(zero_df$A10) / sum(year$A10), sum(zero_df$A11) / sum(year$A11),
    sum(zero_df$I4) / sum(year$I4), sum(zero_df$A12) / sum(year$A12), sum(zero_df$A13) / sum(year$A13),
    sum(zero_df$A14) / sum(year$A14), sum(zero_df$A15) / sum(year$A15),
    sum(zero_df$I5) / sum(year$I5), sum(zero_df$A16) / sum(year$A16)
  )
  
  mean_score <- mean(score_vec, na.rm = TRUE)
  if (mean_score == 0) return(NA_real_)
  mean_score
}

prepare_year_list_scenario <- function(df,
                                       drought_inflow_rate,
                                       withdrawal_rate,
                                       downstream_non_irr = 0.7,
                                       downstream_irr = 0.3) {
  if (nrow(df) %% 12 != 0) {
    stop("nrow(df) must be a multiple of 12.")
  }
  
  year_list <- vector("list", nrow(df) / 12)
  idx <- 1
  
  for (i in seq(1, nrow(df), by = 12)) {
    year <- df[i:(i + 11), ]
    
    # inflow reduction
    year[1:7, 2:5]  <- year[1:7, 2:5]  * downstream_non_irr * drought_inflow_rate
    year[8:12, 2:5] <- year[8:12, 2:5] * downstream_irr     * drought_inflow_rate
    
    # demand scaling
    year[, 6:26] <- year[, 6:26] * withdrawal_rate
    
    year_list[[idx]] <- year
    idx <- idx + 1
  }
  
  year_list
}

simulate_policy_over_years <- function(year_list,
                                       policy_type = c("NCNC", "CC"),
                                       alpha1 = NA, alpha2 = NA, alpha3 = NA,
                                       beta1 = NA, beta2 = NA, beta3 = NA) {
  
  policy_type <- match.arg(policy_type)
  n_periods <- length(year_list)
  
  total_profit_vec <- numeric(n_periods)
  upstream_profit_vec <- numeric(n_periods)
  midstream_profit_vec <- numeric(n_periods)
  downstream_profit_vec <- numeric(n_periods)
  cv_vec <- numeric(n_periods)
  
  for (j in seq_len(n_periods)) {
    year <- year_list[[j]]
    
    zero_df <- switch(
      policy_type,
      "NCNC" = up_NC_mid_NC(year),
      "CC"   = up_C_mid_C(year, alpha1, alpha2, alpha3, beta1, beta2, beta3)
    )
    
    profit_info <- calculate_profit(zero_df, year)
    cv_score <- equity_cv(zero_df, year)
    
    total_profit_vec[j]      <- profit_info$total_profit
    upstream_profit_vec[j]   <- profit_info$upstream_profit
    midstream_profit_vec[j]  <- profit_info$midstream_profit
    downstream_profit_vec[j] <- profit_info$downstream_profit
    cv_vec[j]                <- cv_score
  }
  
  tibble(
    profit_median = median(total_profit_vec, na.rm = TRUE) / 1e7,
    upstream_profit_median = median(upstream_profit_vec, na.rm = TRUE) / 1e7,
    midstream_profit_median = median(midstream_profit_vec, na.rm = TRUE) / 1e7,
    downstream_profit_median = median(downstream_profit_vec, na.rm = TRUE) / 1e7,
    cv_median = median(cv_vec, na.rm = TRUE),
    equity_median = 1 - median(cv_vec, na.rm = TRUE)
  )
}

run_scenario_grid <- function(df,
                              policy_name,
                              policy_type = c("NCNC", "CC"),
                              alpha1 = NA, alpha2 = NA, alpha3 = NA,
                              beta1 = NA, beta2 = NA, beta3 = NA,
                              drought_range = seq(0.6, 1.0, by = 0.05),
                              withdrawal_range = seq(0.6, 1.0, by = 0.05)) {
  
  policy_type <- match.arg(policy_type)
  
  grid <- expand.grid(
    drought_inflow_rate = drought_range,
    withdrawal_rate = withdrawal_range
  ) %>%
    arrange(drought_inflow_rate, withdrawal_rate)
  
  out_list <- vector("list", nrow(grid))
  
  for (idx in seq_len(nrow(grid))) {
    dr <- grid$drought_inflow_rate[idx]
    wr <- grid$withdrawal_rate[idx]
    
    year_list_sc <- prepare_year_list_scenario(
      df = df,
      drought_inflow_rate = dr,
      withdrawal_rate = wr
    )
    
    sim_res <- simulate_policy_over_years(
      year_list = year_list_sc,
      policy_type = policy_type,
      alpha1 = alpha1, alpha2 = alpha2, alpha3 = alpha3,
      beta1 = beta1, beta2 = beta2, beta3 = beta3
    )
    
    out_list[[idx]] <- tibble(
      policy = policy_name,
      drought_inflow_rate = dr,
      withdrawal_rate = wr,
      profit_median = sim_res$profit_median,
      upstream_profit_median = sim_res$upstream_profit_median,
      midstream_profit_median = sim_res$midstream_profit_median,
      downstream_profit_median = sim_res$downstream_profit_median,
      cv_median = sim_res$cv_median,
      equity_median = sim_res$equity_median
    )
  }
  
  bind_rows(out_list)
}

knee_params <- knee_point %>%
  slice(1) %>%
  select(alpha1, alpha2, alpha3, beta1, beta2, beta3)

eff_params <- max_profit_sol %>%
  slice(1) %>%
  select(alpha1, alpha2, alpha3, beta1, beta2, beta3)

heatmap_baseline <- run_scenario_grid(
  df = df,
  policy_name = "NCNC baseline",
  policy_type = "NCNC"
)

heatmap_knee <- run_scenario_grid(
  df = df,
  policy_name = "CC knee point",
  policy_type = "CC",
  alpha1 = knee_params$alpha1,
  alpha2 = knee_params$alpha2,
  alpha3 = knee_params$alpha3,
  beta1 = knee_params$beta1,
  beta2 = knee_params$beta2,
  beta3 = knee_params$beta3
)

heatmap_eff <- run_scenario_grid(
  df = df,
  policy_name = "CC max efficiency",
  policy_type = "CC",
  alpha1 = eff_params$alpha1,
  alpha2 = eff_params$alpha2,
  alpha3 = eff_params$alpha3,
  beta1 = eff_params$beta1,
  beta2 = eff_params$beta2,
  beta3 = eff_params$beta3
)

plot_heatmap_efficiency <- function(results_df, title = "") {
  results_df <- results_df %>%
    mutate(label_text = sprintf("%.2f", profit_median))
  
  ggplot(results_df, aes(x = withdrawal_rate, y = drought_inflow_rate, fill = profit_median)) +
    geom_tile(color = "white") +
    geom_text(aes(label = label_text), size = 3.7, color = "black") +
    scale_fill_gradientn(
      colors = c("brown", "white", "darkgreen"),
      limits = c(7, 14),
      breaks = seq(7, 14, by = 1),
      oob = scales::squish,
      na.value = "white"
    ) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_reverse(expand = c(0, 0)) +
    labs(
      x = "Withdrawal Rate (↑ Demand)",
      y = "Drought Inflow Rate (↓ Inflow)",
      fill = "Efficiency\n(10 million USD)",
      title = title
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
}

plot_heatmap_equity <- function(results_df, title = "") {
  results_df <- results_df %>%
    mutate(label_text = sprintf("%.2f", equity_median))
  
  ggplot(results_df, aes(x = withdrawal_rate, y = drought_inflow_rate, fill = equity_median)) +
    geom_tile(color = "white") +
    geom_text(aes(label = label_text), size = 3.7, color = "black") +
    scale_fill_gradientn(
      colors = c("red", "white", "blue"),
      limits = c(0, 0.7),
      breaks = seq(0, 0.7, by = 0.1),
      oob = scales::squish,
      na.value = "white"
    ) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_reverse(expand = c(0, 0)) +
    labs(
      x = "Withdrawal Rate (↑ Demand)",
      y = "Drought Inflow Rate (↓ Inflow)",
      fill = "Equity\n(1 - median CV)",
      title = title
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
}

p_eff_base  <- plot_heatmap_efficiency(heatmap_baseline, "Intake Capped by Supply")
p_eff_knee  <- plot_heatmap_efficiency(heatmap_knee, "Stage-wise Water Intake Policy")
p_eq_base   <- plot_heatmap_equity(heatmap_baseline, "Intake Capped by Supply")
p_eq_knee   <- plot_heatmap_equity(heatmap_knee, "Stage-wise Water Intake Policy")

(p_eff_base | p_eff_knee) /
  (p_eq_base  | p_eq_knee)


make_feasibility_df <- function(policy_df, base_df, label = "policy") {
  policy_df %>%
    select(
      drought_inflow_rate, withdrawal_rate,
      up_p = upstream_profit_median,
      mid_p = midstream_profit_median,
      down_p = downstream_profit_median
    ) %>%
    inner_join(
      base_df %>%
        select(
          drought_inflow_rate, withdrawal_rate,
          up_b = upstream_profit_median,
          mid_b = midstream_profit_median,
          down_b = downstream_profit_median
        ),
      by = c("drought_inflow_rate", "withdrawal_rate")
    ) %>%
    mutate(
      upstream_loss = pmax(0, up_b - up_p),
      midstream_loss = pmax(0, mid_b - mid_p),
      downstream_gain = pmax(0, down_p - down_b),
      net_margin = downstream_gain - (upstream_loss + midstream_loss),
      feasible = net_margin >= 0,
      policy_label = label
    )
}

feas_knee <- make_feasibility_df(
  policy_df = heatmap_knee,
  base_df = heatmap_baseline,
  label = "Knee-point policy"
)

feas_eff <- make_feasibility_df(
  policy_df = heatmap_eff,
  base_df = heatmap_baseline,
  label = "Max-efficiency policy"
)

plot_feasibility_heatmap <- function(feas_df, title = "") {
  feas_df <- feas_df %>%
    mutate(
      label_text = sprintf("%.2f", net_margin),
      feasible_lab = ifelse(feasible, "Feasible", "Not feasible")
    )
  
  ggplot(feas_df, aes(x = withdrawal_rate, y = drought_inflow_rate, fill = feasible_lab)) +
    geom_tile(color = "white") +
    geom_text(aes(label = label_text), size = 3.7, color = "black") +
    scale_fill_manual(
      values = c("Feasible" = "#2166AC", "Not feasible" = "#D7191C")
    ) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_reverse(expand = c(0, 0)) +
    labs(
      x = "Withdrawal Rate",
      y = "Drought Inflow Rate",
      fill = "Feasibility",
      title = title
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
}

p_feas_knee <- plot_feasibility_heatmap(
  feas_knee,
  "Feasibility of shift from baseline to knee-point policy"
)

p_feas_eff <- plot_feasibility_heatmap(
  feas_eff,
  "Feasibility of shift from baseline to max-efficiency policy"
)


p_feas_knee

##
make_feasibility_df_10pct <- function(policy_df, base_df, label = "policy", lambda = 0.015) {
  policy_df %>%
    select(
      drought_inflow_rate, withdrawal_rate,
      up_p = upstream_profit_median,
      mid_p = midstream_profit_median,
      down_p = downstream_profit_median
    ) %>%
    inner_join(
      base_df %>%
        select(
          drought_inflow_rate, withdrawal_rate,
          up_b = upstream_profit_median,
          mid_b = midstream_profit_median,
          down_b = downstream_profit_median
        ),
      by = c("drought_inflow_rate", "withdrawal_rate")
    ) %>%
    mutate(
      upstream_loss = pmax(0, up_b - up_p),
      midstream_loss = pmax(0, mid_b - mid_p),
      downstream_gain = pmax(0, down_p - down_b),
      
      net_margin = downstream_gain - (upstream_loss + midstream_loss),
      
      feasible = (downstream_gain > 0) &
        (net_margin >= lambda * downstream_gain),
      
      policy_label = label
    )
}

feas_knee_10pct <- make_feasibility_df_10pct(
  policy_df = heatmap_knee,
  base_df = heatmap_baseline,
  label = "Knee-point policy"
)

p_feas_knee_10pct <- plot_feasibility_heatmap(
  feas_knee_10pct,
  "Feasibility (10% downstream retention rule)"
)

p_feas_knee_10pct


#
make_feasibility_df_abs <- function(policy_df, base_df, label = "policy", threshold = 0.1) {
  policy_df %>%
    select(
      drought_inflow_rate, withdrawal_rate,
      up_p = upstream_profit_median,
      mid_p = midstream_profit_median,
      down_p = downstream_profit_median
    ) %>%
    inner_join(
      base_df %>%
        select(
          drought_inflow_rate, withdrawal_rate,
          up_b = upstream_profit_median,
          mid_b = midstream_profit_median,
          down_b = downstream_profit_median
        ),
      by = c("drought_inflow_rate", "withdrawal_rate")
    ) %>%
    mutate(
      upstream_loss = pmax(0, up_b - up_p),
      midstream_loss = pmax(0, mid_b - mid_p),
      downstream_gain = pmax(0, down_p - down_b),
      
      net_margin = downstream_gain - (upstream_loss + midstream_loss),
      
      feasible = net_margin >= threshold,
      
      policy_label = label
    )
}
feas_knee_abs <- make_feasibility_df_abs(
  policy_df = heatmap_knee,
  base_df = heatmap_baseline,
  label = "Knee-point policy"
)
p_feas_knee_abs <- plot_feasibility_heatmap(
  feas_knee_abs,
  "Feasibility (absolute threshold = 0.1)"
)

p_feas_knee_abs


##
feas_knee_abs <- feas_knee_abs %>%
  mutate(
    upstream_change   = up_b  - up_p,
    midstream_change  = mid_b - mid_p,
    downstream_change = down_p - down_b
  )
plot_profit_change_heatmap <- function(df, var, title = "") {
  
  df <- df %>%
    mutate(label_text = sprintf("%.2f", .data[[var]]))
  
  ggplot(df, aes(x = withdrawal_rate, y = drought_inflow_rate, fill = .data[[var]])) +
    geom_tile(color = "white") +
    geom_text(aes(label = label_text), size = 3.7) +
    scale_fill_gradient2(
      low = "#D7191C",
      mid = "white",
      high = "#2166AC",
      midpoint = 0
    ) +
    scale_x_continuous(expand = c(0,0)) +
    scale_y_reverse(expand = c(0,0)) +
    labs(
      x = "Withdrawal Rate",
      y = "Drought Inflow Rate",
      fill = "Profit change",
      title = title
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
}
p_upstream <- plot_profit_change_heatmap(
  feas_knee_abs,
  "upstream_change",
  "Upstream profit change"
)

p_midstream <- plot_profit_change_heatmap(
  feas_knee_abs,
  "midstream_change",
  "Midstream profit change"
)

p_downstream <- plot_profit_change_heatmap(
  feas_knee_abs,
  "downstream_change",
  "Downstream profit change"
)
p_upstream | p_midstream | p_downstream
plot_feasibility_heatmap_clean <- function(feas_df, title = "") {
  
  feas_df <- feas_df %>%
    mutate(feasible_lab = ifelse(feasible, "Feasible", "Not feasible"))
  
  ggplot(feas_df, aes(x = withdrawal_rate, y = drought_inflow_rate, fill = feasible_lab)) +
    geom_tile(color = "white") +
    scale_fill_manual(
      values = c(
        "Feasible" = "#2166AC",
        "Not feasible" = "#D7191C"
      )
    ) +
    scale_x_continuous(expand = c(0,0)) +
    scale_y_reverse(expand = c(0,0)) +
    labs(
      x = "Withdrawal Rate",
      y = "Drought Inflow Rate",
      fill = "Feasibility",
      title = title
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(hjust = 0.5, face = "bold")
    )
}
p_feas_knee_abs_clean <- plot_feasibility_heatmap_clean(
  feas_knee_abs,
  "Feasibility of shift from baseline to knee-point policy"
)

p_feas_knee_abs_clean

p_feas_knee_clean <- plot_feasibility_heatmap_clean(
  feas_knee,
  "Feasibility of shift from baseline to knee-point policy"
)
p_feas_knee_clean


simulate_case_profit_summary <- function(year_list, case_name,
                                         alpha1 = NA, alpha2 = NA, alpha3 = NA,
                                         beta1 = NA, beta2 = NA, beta3 = NA) {
  
  n_periods <- length(year_list)
  
  total_profit_vec <- numeric(n_periods)
  upstream_profit_vec <- numeric(n_periods)
  midstream_profit_vec <- numeric(n_periods)
  downstream_profit_vec <- numeric(n_periods)
  
  for (j in seq_len(n_periods)) {
    year <- year_list[[j]]
    
    zero_df <- switch(
      case_name,
      "Case1" = up_C_mid_C(year, alpha1, alpha2, alpha3, beta1, beta2, beta3),
      "Case2" = up_C_mid_NC(year, alpha1, alpha2, alpha3),
      "Case3" = up_NC_mid_C(year, beta1, beta2, beta3),
      "Case4" = up_NC_mid_NC(year)
    )
    
    profit_info <- calculate_profit(zero_df, year)
    
    total_profit_vec[j]      <- profit_info$total_profit
    upstream_profit_vec[j]   <- profit_info$upstream_profit
    midstream_profit_vec[j]  <- profit_info$midstream_profit
    downstream_profit_vec[j] <- profit_info$downstream_profit
  }
  
  tibble(
    case = case_name,
    total_profit = median(total_profit_vec, na.rm = TRUE),
    upstream_profit = median(upstream_profit_vec, na.rm = TRUE),
    midstream_profit = median(midstream_profit_vec, na.rm = TRUE),
    downstream_profit = median(downstream_profit_vec, na.rm = TRUE)
  )
}

get_solution_case_profits <- function(sol_row, solution_name, year_list) {
  
  bind_rows(
    simulate_case_profit_summary(
      year_list = year_list,
      case_name = "Case1",
      alpha1 = sol_row$alpha1, alpha2 = sol_row$alpha2, alpha3 = sol_row$alpha3,
      beta1 = sol_row$beta1, beta2 = sol_row$beta2, beta3 = sol_row$beta3
    ),
    simulate_case_profit_summary(
      year_list = year_list,
      case_name = "Case2",
      alpha1 = sol_row$alpha1, alpha2 = sol_row$alpha2, alpha3 = sol_row$alpha3
    ),
    simulate_case_profit_summary(
      year_list = year_list,
      case_name = "Case3",
      beta1 = sol_row$beta1, beta2 = sol_row$beta2, beta3 = sol_row$beta3
    ),
    simulate_case_profit_summary(
      year_list = year_list,
      case_name = "Case4"
    )
  ) %>%
    mutate(
      solution_type = solution_name,
      total_profit_1e7 = total_profit / 1e7,
      upstream_profit_1e7 = upstream_profit / 1e7,
      midstream_profit_1e7 = midstream_profit / 1e7,
      downstream_profit_1e7 = downstream_profit / 1e7
    ) %>%
    select(
      solution_type, case,
      total_profit, upstream_profit, midstream_profit, downstream_profit,
      total_profit_1e7, upstream_profit_1e7, midstream_profit_1e7, downstream_profit_1e7
    )
}

case_profit_knee <- get_solution_case_profits(
  sol_row = knee_point %>% slice(1),
  solution_name = "Knee point",
  year_list = year_list
)

case_profit_equity <- get_solution_case_profits(
  sol_row = max_equity_sol %>% slice(1),
  solution_name = "Max equity",
  year_list = year_list
)

case_profit_summary <- bind_rows(case_profit_knee, case_profit_equity)

case_profit_summary