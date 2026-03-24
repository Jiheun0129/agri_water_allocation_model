pareto_table <- pareto_frontier %>%
  select(alpha1, alpha2, alpha3, beta1, beta2, beta3,
         profit_median, cv_inv) %>%
  mutate(solution = row_number())


## Case1 = CC
## Case2 = CNC
## Case3 = NCC
## Case4 = NCNC

simulate_case_metrics <- function(year_list, case_name,
                                  alpha1 = NA, alpha2 = NA, alpha3 = NA,
                                  beta1 = NA, beta2 = NA, beta3 = NA) {
  
  n_periods <- length(year_list)
  
  total_profit_vec <- numeric(n_periods)
  upstream_profit_vec <- numeric(n_periods)
  midstream_profit_vec <- numeric(n_periods)
  downstream_profit_vec <- numeric(n_periods)
  cv_vec <- numeric(n_periods)
  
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
    cv_score <- equity_cv(zero_df, year)
    
    total_profit_vec[j] <- profit_info$total_profit
    upstream_profit_vec[j] <- profit_info$upstream_profit
    midstream_profit_vec[j] <- profit_info$midstream_profit
    downstream_profit_vec[j] <- profit_info$downstream_profit
    cv_vec[j] <- cv_score
  }
  
  tibble(
    case = case_name,
    total_profit = median(total_profit_vec, na.rm = TRUE),
    upstream_profit = median(upstream_profit_vec, na.rm = TRUE),
    midstream_profit = median(midstream_profit_vec, na.rm = TRUE),
    downstream_profit = median(downstream_profit_vec, na.rm = TRUE),
    cv_median = median(cv_vec, na.rm = TRUE),
    cv_inv = 1 - median(cv_vec, na.rm = TRUE)
  )
}

final_results_feas <- bind_rows(
  lapply(seq_len(nrow(pareto_table)), function(i) {
    sol <- pareto_table[i, ]
    
    bind_rows(
      simulate_case_metrics(
        year_list = year_list,
        case_name = "Case1",
        alpha1 = sol$alpha1, alpha2 = sol$alpha2, alpha3 = sol$alpha3,
        beta1 = sol$beta1, beta2 = sol$beta2, beta3 = sol$beta3
      ),
      simulate_case_metrics(
        year_list = year_list,
        case_name = "Case2",
        alpha1 = sol$alpha1, alpha2 = sol$alpha2, alpha3 = sol$alpha3
      ),
      simulate_case_metrics(
        year_list = year_list,
        case_name = "Case3",
        beta1 = sol$beta1, beta2 = sol$beta2, beta3 = sol$beta3
      ),
      simulate_case_metrics(
        year_list = year_list,
        case_name = "Case4"
      )
    ) %>%
      mutate(
        solution = sol$solution,
        alpha1 = sol$alpha1, alpha2 = sol$alpha2, alpha3 = sol$alpha3,
        beta1 = sol$beta1, beta2 = sol$beta2, beta3 = sol$beta3
      )
  })
)

final_results_feas$case <- factor(
  final_results_feas$case,
  levels = c("Case1", "Case2", "Case3", "Case4")
)


check_case_feasibility <- function(df_case) {
  row1 <- df_case %>% filter(case == "Case1")   # CC
  row2 <- df_case %>% filter(case == "Case2")   # CNC
  row3 <- df_case %>% filter(case == "Case3")   # NCC
  row4 <- df_case %>% filter(case == "Case4")   # NCNC baseline
  
  if (any(c(nrow(row1), nrow(row2), nrow(row3), nrow(row4)) == 0)) {
    return(c(`4to1` = FALSE, `4to2` = FALSE, `4to3` = FALSE))
  }
  
  loss <- function(base, target, var) max(0, base[[var]] - target[[var]])
  gain <- function(base, target, var) max(0, target[[var]] - base[[var]])
  
  feasible_4to2 <- loss(row4, row2, "upstream_profit") <= gain(row4, row2, "downstream_profit")
  
  feasible_4to3 <- loss(row4, row3, "midstream_profit") <= gain(row4, row3, "downstream_profit")
  
  feasible_4to1 <- (
    loss(row4, row1, "upstream_profit") +
      loss(row4, row1, "midstream_profit")
  ) <= gain(row4, row1, "downstream_profit")
  
  c(
    `4to1` = feasible_4to1,
    `4to2` = feasible_4to2,
    `4to3` = feasible_4to3
  )
}

feas_df <- bind_rows(
  lapply(pareto_table$solution, function(sol_id) {
    df_i <- final_results_feas %>% filter(solution == sol_id)
    flags <- check_case_feasibility(df_i)
    
    tibble(
      solution = sol_id,
      f_4to1 = isTRUE(flags[["4to1"]]),
      f_4to2 = isTRUE(flags[["4to2"]]),
      f_4to3 = isTRUE(flags[["4to3"]])
    )
  })
)

pareto_feas_plot_df <- pareto_table %>%
  left_join(feas_df, by = "solution") %>%
  mutate(
    y = profit_median / 1e7
  )

feasibility_summary <- pareto_feas_plot_df %>%
  summarise(
    n_total = n(),
    n_4to1 = sum(f_4to1, na.rm = TRUE),
    n_4to2 = sum(f_4to2, na.rm = TRUE),
    n_4to3 = sum(f_4to3, na.rm = TRUE)
  )

feasibility_summary


x_rng <- diff(range(pareto_feas_plot_df$cv_inv, na.rm = TRUE))
y_rng <- diff(range(pareto_feas_plot_df$y, na.rm = TRUE))

r_x <- x_rng * 0.018
r_y <- r_x * (y_rng / x_rng)

make_wedge <- function(x0, y0, wedge_id, feasible, r_x, r_y, n = 30) {
  angle_range <- switch(
    wedge_id,
    "4to1" = c(0, 2*pi/3),
    "4to2" = c(2*pi/3, 4*pi/3),
    "4to3" = c(4*pi/3, 2*pi)
  )
  
  theta <- seq(angle_range[1], angle_range[2], length.out = n)
  
  tibble(
    x = c(x0, x0 + r_x * cos(theta), x0),
    y = c(y0, y0 + r_y * sin(theta), y0),
    wedge = wedge_id,
    feasible = feasible
  )
}

poly_df <- bind_rows(
  lapply(seq_len(nrow(pareto_feas_plot_df)), function(i) {
    x0 <- pareto_feas_plot_df$cv_inv[i]
    y0 <- pareto_feas_plot_df$y[i]
    sol <- pareto_feas_plot_df$solution[i]
    
    bind_rows(
      make_wedge(x0, y0, "4to1", pareto_feas_plot_df$f_4to1[i], r_x, r_y),
      make_wedge(x0, y0, "4to2", pareto_feas_plot_df$f_4to2[i], r_x, r_y),
      make_wedge(x0, y0, "4to3", pareto_feas_plot_df$f_4to3[i], r_x, r_y)
    ) %>%
      mutate(solution = sol)
  })
) %>%
  mutate(
    group_id = interaction(solution, wedge, drop = TRUE),
    fill_key = ifelse(feasible, wedge, "none")
  )

fill_map <- c(
  "4to1" = "#F4A3A3",   # pastel red
  "4to2" = "#A7C7E7",   # pastel blue
  "4to3" = "#B7E4C7",   # pastel green
  "none" = "white"
)

p_feasibility <- ggplot() +
  geom_polygon(
    data = poly_df,
    aes(x = x, y = y, group = group_id, fill = fill_key),
    color = "gray30",
    linewidth = 0.25
  ) +
  geom_point(
    data = pareto_feas_plot_df,
    aes(x = cv_inv, y = y),
    size = 0.55,
    alpha = 0.7
  ) +
  scale_fill_manual(
    values = fill_map,
    breaks = c("4to1", "4to2", "4to3"),
    labels = c("Case 4 \u2192 Case 1", "Case 4 \u2192 Case 2", "Case 4 \u2192 Case 3")
  ) +
  labs(
    x = "Equity",
    y = "Profit (10 Million USD)",
    fill = "Feasible shift"
  ) +
  theme_minimal(base_size = 18) +
  theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 16),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 15),
    legend.position = c(0.23, 0.18),
    legend.background = element_rect(fill = alpha("white", 0.8), color = NA)
  )

p_feasibility

#############################
# Feasibility check
# Simple version: only Case4 -> Case1
#############################

pareto_table <- pareto_frontier %>%
  select(alpha1, alpha2, alpha3, beta1, beta2, beta3,
         profit_median, cv_inv) %>%
  mutate(solution = row_number())

simulate_case_metrics_simple <- function(year_list, case_name,
                                         alpha1 = NA, alpha2 = NA, alpha3 = NA,
                                         beta1 = NA, beta2 = NA, beta3 = NA) {
  
  n_periods <- length(year_list)
  
  total_profit_vec <- numeric(n_periods)
  upstream_profit_vec <- numeric(n_periods)
  midstream_profit_vec <- numeric(n_periods)
  downstream_profit_vec <- numeric(n_periods)
  cv_vec <- numeric(n_periods)
  
  for (j in seq_len(n_periods)) {
    year <- year_list[[j]]
    
    zero_df <- switch(
      case_name,
      "Case1" = up_C_mid_C(year, alpha1, alpha2, alpha3, beta1, beta2, beta3),
      "Case4" = up_NC_mid_NC(year)
    )
    
    profit_info <- calculate_profit(zero_df, year)
    cv_score <- equity_cv(zero_df, year)
    
    total_profit_vec[j] <- profit_info$total_profit
    upstream_profit_vec[j] <- profit_info$upstream_profit
    midstream_profit_vec[j] <- profit_info$midstream_profit
    downstream_profit_vec[j] <- profit_info$downstream_profit
    cv_vec[j] <- cv_score
  }
  
  tibble(
    case = case_name,
    total_profit = median(total_profit_vec, na.rm = TRUE),
    upstream_profit = median(upstream_profit_vec, na.rm = TRUE),
    midstream_profit = median(midstream_profit_vec, na.rm = TRUE),
    downstream_profit = median(downstream_profit_vec, na.rm = TRUE),
    cv_median = median(cv_vec, na.rm = TRUE),
    cv_inv = 1 - median(cv_vec, na.rm = TRUE)
  )
}

final_results_feas_simple <- bind_rows(
  lapply(seq_len(nrow(pareto_table)), function(i) {
    sol <- pareto_table[i, ]
    
    bind_rows(
      simulate_case_metrics_simple(
        year_list = year_list,
        case_name = "Case1",
        alpha1 = sol$alpha1, alpha2 = sol$alpha2, alpha3 = sol$alpha3,
        beta1 = sol$beta1, beta2 = sol$beta2, beta3 = sol$beta3
      ),
      simulate_case_metrics_simple(
        year_list = year_list,
        case_name = "Case4"
      )
    ) %>%
      mutate(
        solution = sol$solution,
        alpha1 = sol$alpha1, alpha2 = sol$alpha2, alpha3 = sol$alpha3,
        beta1 = sol$beta1, beta2 = sol$beta2, beta3 = sol$beta3
      )
  })
)


check_4to1_feasibility <- function(df_case) {
  row1 <- df_case %>% filter(case == "Case1")
  row4 <- df_case %>% filter(case == "Case4")
  
  if (nrow(row1) == 0 || nrow(row4) == 0) return(FALSE)
  
  upstream_loss <- max(0, row4$upstream_profit - row1$upstream_profit)
  midstream_loss <- max(0, row4$midstream_profit - row1$midstream_profit)
  downstream_gain <- max(0, row1$downstream_profit - row4$downstream_profit)
  
  (upstream_loss + midstream_loss) <= downstream_gain
}

feas_4to1_df <- bind_rows(
  lapply(pareto_table$solution, function(sol_id) {
    df_i <- final_results_feas_simple %>% filter(solution == sol_id)
    
    tibble(
      solution = sol_id,
      feasible_4to1 = check_4to1_feasibility(df_i)
    )
  })
)

pareto_4to1_plot_df <- pareto_table %>%
  left_join(feas_4to1_df, by = "solution") %>%
  mutate(
    feasible_group = ifelse(feasible_4to1, "Case 4 \u2192 Case 1", "Not feasible")
  )


p_4to1 <- ggplot(pareto_4to1_plot_df, aes(x = cv_inv, y = profit_median / 1e7)) +
  geom_point(aes(fill = feasible_group), shape = 21, size = 3, color = "gray30", alpha = 0.95) +
  scale_fill_manual(
    values = c(
      "Case 4 \u2192 Case 1" = "#F4A3A3",
      "Not feasible" = "white"
    )
  ) +
  labs(
    x = "Equity",
    y = "Profit (10 Million USD)",
    fill = "Feasible shift"
  ) +
  theme_minimal(base_size = 18) +
  theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 16),
    legend.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.position = c(0.22, 0.18),
    legend.background = element_rect(fill = alpha("white", 0.85), color = NA)
  )

p_4to1