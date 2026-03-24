alpha_values <- seq(0.1, 1, by = 0.1) #Seach alpha values from 0.2 to 1 (increase by 0.1)
beta_values <- seq(0.1, 1, by = 0.1) #Seach beta values from 0.2 to 1 (increase by 0.1)

alpha_grid <- expand.grid(
  alpha1 = alpha_values,
  alpha2 = alpha_values,
  alpha3 = alpha_values
) %>%
  filter(alpha1 > alpha2, alpha2 > alpha3, alpha3 > 0)

beta_grid <- expand.grid(
  beta1 = beta_values,
  beta2 = beta_values,
  beta3 = beta_values
) %>%
  filter(beta1 > beta2, beta2 > beta3, beta3 > 0)

param_grid <- merge(alpha_grid, beta_grid)

prepare_year_list <- function(df,
                              downstream_non_irr = 0.7,
                              downstream_irr = 0.3,
                              other_scale = 0.6) {
  if (nrow(df) %% 12 != 0) {
    stop("nrow(df) must be a multiple of 12.")
  }
  
  year_list <- vector("list", nrow(df) / 12)
  idx <- 1
  
  for (i in seq(1, nrow(df), by = 12)) {
    year <- df[i:(i + 11), ]
    year[1:7,  2:5] <- year[1:7,  2:5] * downstream_non_irr
    year[8:12, 2:5] <- year[8:12, 2:5] * downstream_irr
    year[, 6:26]    <- year[, 6:26] * other_scale
    year_list[[idx]] <- year
    idx <- idx + 1
  }
  
  year_list
}

run_grid <- function(year_list, param_grid,
                     equity_mode = c("min", "mean", "median", "max"),
                     results_name = "results") {
  
  equity_mode <- match.arg(equity_mode)
  total <- nrow(param_grid)
  n_periods <- length(year_list)
  start_time <- Sys.time()
  
  results_list <- vector("list", total)
  
  for (k in seq_len(total)) {
    alpha1 <- param_grid$alpha1[k]
    alpha2 <- param_grid$alpha2[k]
    alpha3 <- param_grid$alpha3[k]
    beta1  <- param_grid$beta1[k]
    beta2  <- param_grid$beta2[k]
    beta3  <- param_grid$beta3[k]
    
    profits <- numeric(n_periods)
    cvs <- numeric(n_periods)
    
    for (j in seq_len(n_periods)) {
      year <- year_list[[j]]
      
      zero_df <- up_C_mid_C(year, alpha1, alpha2, alpha3, beta1, beta2, beta3)
      profit_info <- calculate_profit(zero_df, year)
      cv_score <- equity_cv(zero_df, year)
      
      profits[j] <- profit_info$total_profit
      cvs[j] <- cv_score
    }
    
    if (all(is.na(cvs))) {
      cv_min <- cv_mean <- cv_median <- cv_max <- cv_obj <- cv_inv <- NA_real_
    } else {
      cv_min <- min(cvs, na.rm = TRUE)
      cv_mean <- mean(cvs, na.rm = TRUE)
      cv_median <- median(cvs, na.rm = TRUE)
      cv_max <- max(cvs, na.rm = TRUE)
      
      cv_obj <- switch(
        equity_mode,
        min = cv_min,
        mean = cv_mean,
        median = cv_median,
        max = cv_max
      )
      cv_inv <- 1 - cv_obj
    }
    
    results_list[[k]] <- tibble(
      alpha1 = alpha1, alpha2 = alpha2, alpha3 = alpha3,
      beta1 = beta1, beta2 = beta2, beta3 = beta3,
      profit_median = median(profits, na.rm = TRUE),
      cv_min = cv_min,
      cv_mean = cv_mean,
      cv_median = cv_median,
      cv_max = cv_max,
      cv_obj = cv_obj,
      cv_inv = cv_inv
    )
    
    if (k %% 10 == 0 || k == total) {
      elapsed <- Sys.time() - start_time
      est_total <- elapsed / k * total
      est_remaining <- est_total - elapsed
      cat(sprintf("[%s | %s] Progress: %d / %d (%.1f%%) | Elapsed: %s | ETA: %s\n",
                  results_name, equity_mode,
                  k, total, 100 * k / total,
                  format(elapsed, digits = 2),
                  format(est_remaining, digits = 2)))
    }
  }
  
  bind_rows(results_list)
}

year_list <- prepare_year_list(df)

results_pareto_median <- run_grid(
  year_list = year_list,
  param_grid = param_grid,
  equity_mode = "median",
  results_name = "pareto_median"
)

results_pareto_max <- run_grid(
  year_list = year_list,
  param_grid = param_grid,
  equity_mode = "max",
  results_name = "pareto_max"
)

results_pareto_min <- run_grid(
  year_list = year_list,
  param_grid = param_grid,
  equity_mode = "min",
  results_name = "pareto_min"
)

results_pareto_mean <- run_grid(
  year_list = year_list,
  param_grid = param_grid,
  equity_mode = "mean",
  results_name = "pareto_mean"
)


#nrow(pareto_frontier)
pareto_frontier <- results_pareto_median %>%
  arrange(desc(cv_inv), desc(profit_median)) %>%
  filter(!duplicated(cummax(profit_median)))

# Endpoints of Pareto frontier
pareto_endpoints <- pareto_frontier %>%
  slice(c(1, n()))

p1 <- pareto_endpoints[1, ]
p2 <- pareto_endpoints[2, ]

line_vec <- c(
  p2$cv_inv - p1$cv_inv,
  p2$profit_median - p1$profit_median
)
line_length <- sqrt(sum(line_vec^2))

# Distance from point to endpoint line
calc_distance <- function(x, y, p1, line_vec, line_length) {
  if (is.na(line_length) || line_length == 0) return(0)
  
  vec_p <- c(x - p1$cv_inv, y - p1$profit_median)
  proj_len <- sum(vec_p * line_vec) / line_length
  proj_point <- c(p1$cv_inv, p1$profit_median) + (proj_len / line_length) * line_vec
  
  sqrt(sum((c(x, y) - proj_point)^2))
}

pareto_frontier <- pareto_frontier %>%
  mutate(
    distance = mapply(
      calc_distance,
      cv_inv, profit_median,
      MoreArgs = list(
        p1 = p1,
        line_vec = line_vec,
        line_length = line_length
      )
    )
  )

# Knee point solution
knee_point <- pareto_frontier %>%
  filter(distance == max(distance, na.rm = TRUE)) %>%
  slice(1)

# Max profit solution
max_profit_sol <- results_pareto_median %>%
  filter(profit_median == max(profit_median, na.rm = TRUE)) %>%
  arrange(desc(cv_inv)) %>%
  slice(1)

# Max equity solution
max_equity_sol <- results_pareto_median %>%
  filter(cv_inv == max(cv_inv, na.rm = TRUE)) %>%
  arrange(desc(profit_median)) %>%
  slice(1)

# Summary table
solution_summary <- bind_rows(
  max_profit_sol %>% mutate(solution_type = "Max profit"),
  max_equity_sol %>% mutate(solution_type = "Max equity"),
  knee_point %>% mutate(solution_type = "Knee point")
) %>%
  select(
    solution_type,
    alpha1, alpha2, alpha3,
    beta1, beta2, beta3,
    profit_median, cv_inv
  ) %>%
  mutate(
    profit_median_1e7 = profit_median / 1e7
  )

print(solution_summary)

ggplot(results_pareto_median, aes(x = cv_inv, y = profit_median / 1e7)) +
  geom_point(alpha = 0.3, color = "gray60") +
  geom_point(data = pareto_frontier, color = "red", size = 1.5) +
  geom_line(data = pareto_frontier, color = "red") +
  geom_point(
    data = pareto_endpoints,
    color = "red", shape = 4, size = 4, stroke = 1.5
  ) +
  geom_segment(
    aes(
      x = p1$cv_inv, xend = p2$cv_inv,
      y = p1$profit_median / 1e7, yend = p2$profit_median / 1e7
    ),
    color = "black", linetype = "dotted", linewidth = 0.8
  ) +
  geom_point(
    data = knee_point,
    color = "blue", size = 4
  ) +
  geom_text(
    data = knee_point,
    aes(
      label = paste0(
        "α1=", round(alpha1, 2), ", α2=", round(alpha2, 2), ", α3=", round(alpha3, 2), "\n",
        "β1=", round(beta1, 2), ", β2=", round(beta2, 2), ", β3=", round(beta3, 2)
      )
    ),
    vjust = -0.5, hjust = 1.2, size = 4.5, color = "black"
  ) +
  labs(
    x = "Equity (1 - Median CV)",
    y = "Median Profit (10 million USD)"
  ) +
  theme_minimal(base_size = 14)

# intake-capped reference point
# profit_median here is already in 10 million USD unit
intake_capped_df <- data.frame(
  cv_inv = 0.5735188,
  profit_median = 13.58503
)

pareto_plot <- pareto_frontier

base_plot <- ggplot() +
  geom_point(
    data = results_pareto_median,
    aes(x = cv_inv, y = profit_median / 1e7, color = "All Scenarios"),
    alpha = 0.3
  ) +
  geom_point(
    data = pareto_plot,
    aes(x = cv_inv, y = profit_median / 1e7, color = "Pareto Frontier"),
    size = 2.2
  ) +
  geom_line(
    data = pareto_plot,
    aes(x = cv_inv, y = profit_median / 1e7, color = "Pareto Frontier"),
    linewidth = 1.1
  ) +
  geom_point(
    data = intake_capped_df,
    aes(x = cv_inv, y = profit_median, fill = "Intake Capped"),
    color = "black", shape = 23, size = 4, stroke = 1.2
  ) +
  scale_color_manual(
    name = "Scenario Type",
    values = c(
      "All Scenarios" = "gray60",
      "Pareto Frontier" = "#E41A1C"
    )
  ) +
  scale_fill_manual(
    name = "Scenario Type",
    values = c("Intake Capped" = "#377EB8")
  ) +
  labs(
    x = "Equity",
    y = "Efficiency (10 million USD)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 15, face = "bold"),
    legend.text = element_text(size = 14),
    axis.text.x = element_text(size = 17),
    axis.text.y = element_text(size = 17),
    axis.title.x = element_text(size = 18, face = "bold"),
    axis.title.y = element_text(size = 18, face = "bold")
  )

ggMarginal(
  base_plot,
  type = "density",
  fill = "gray80",
  color = "gray50",
  alpha = 0.5
)


#######################################
results_list_NCNC_plot <- results_list_NCNC
results_list_CC_plot   <- results_list_CC

label_NCNC <- "Intake Capped by Supply"
label_CC   <- "Stage-wise Water Intake Policy"

make_profit_df_combined <- function(results_list, group_label) {
  out <- vector("list", length(results_list))
  
  for (i in seq_along(results_list)) {
    result_i <- results_list[[i]]
    
    out[[i]] <- tibble(
      Period = i,
      Region = c("Upstream", "Midstream", "Downstream", "Net Profit"),
      Value = c(
        result_i$upstream_profit,
        result_i$midstream_profit,
        result_i$downstream_profit,
        result_i$profit
      ),
      Policy = group_label
    )
  }
  
  bind_rows(out)
}

profit_df_NCNC_combined <- make_profit_df_combined(results_list_NCNC_plot, label_NCNC)
profit_df_CC_combined   <- make_profit_df_combined(results_list_CC_plot, label_CC)

combined_profit_panel_df <- bind_rows(profit_df_NCNC_combined, profit_df_CC_combined) %>%
  mutate(
    Region = factor(Region, levels = c("Upstream", "Midstream", "Downstream", "Net Profit")),
    Policy = factor(Policy, levels = c(label_NCNC, label_CC)),
    Value = Value / 1e7
  )

make_equity_df_combined <- function(results_list, group_label) {
  out <- vector("list", length(results_list))
  
  for (i in seq_along(results_list)) {
    avg_i <- results_list[[i]]$regions_avg
    
    out[[i]] <- tibble(
      Period = i,
      Region = c("Upstream", "Midstream", "Downstream", "Total"),
      Score = c(
        avg_i$upstream,
        avg_i$midstream,
        avg_i$downstream,
        avg_i$total
      ),
      Policy = group_label
    )
  }
  
  bind_rows(out)
}

equity_df_NCNC_combined <- make_equity_df_combined(results_list_NCNC_plot, label_NCNC)
equity_df_CC_combined   <- make_equity_df_combined(results_list_CC_plot, label_CC)

combined_equity_panel_df <- bind_rows(equity_df_NCNC_combined, equity_df_CC_combined) %>%
  mutate(
    Region = factor(Region, levels = c("Upstream", "Midstream", "Downstream", "Total")),
    Policy = factor(Policy, levels = c(label_NCNC, label_CC))
  )


profit_panel <- ggplot(
  combined_profit_panel_df,
  aes(x = Region, y = Value, fill = Policy)
) +
  geom_boxplot(
    position = position_dodge(width = 0.75),
    width = 0.65,
    alpha = 0.95,
    color = "black",
    outlier.shape = 16,
    outlier.size = 1.8
  ) +
  scale_fill_manual(
    values = c(
      "Intake Capped by Supply" = "gray80",
      "Stage-wise Water Intake Policy" = "gray40"
    )
  ) +
  labs(
    x = "Region",
    y = "Efficiency\n(10 million USD)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 11)
  )


equity_panel <- ggplot(
  combined_equity_panel_df,
  aes(x = Region, y = Score, fill = Policy)
) +
  geom_boxplot(
    position = position_dodge(width = 0.75),
    width = 0.65,
    alpha = 0.95,
    color = "black",
    outlier.shape = 16,
    outlier.size = 1.8
  ) +
  scale_fill_manual(
    values = c(
      "Intake Capped by Supply" = "gray80",
      "Stage-wise Water Intake Policy" = "gray40"
    )
  ) +
  labs(
    x = "Region",
    y = "Equity\n(Average Satisfaction Ratio)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 11)
  )


combined_policy_plot <- profit_panel / equity_panel +
  plot_annotation(tag_levels = "a")

combined_policy_plot

profit_median_table <- combined_profit_panel_df %>%
  group_by(Policy, Region) %>%
  summarise(
    Median_Profit_10M_USD = median(Value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Policy, Region)

profit_median_table

equity_median_table <- combined_equity_panel_df %>%
  group_by(Policy, Region) %>%
  summarise(
    Median_Supply_Demand = median(Score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Policy, Region)

equity_median_table
