library(dplyr)
library(ggplot2)
library(readr)
library(ggforce) 
library(ggrepel)
library(ggExtra)
library(gridExtra)
library(tidyr)
library(lubridate)
library(patchwork)
library(forcats)

df = read.csv("release_demand3.csv")  

#Intake Caped by Supply Function
max_intake = function(upper, demand){
  if (upper >= demand){
    intake = demand
  }
  else {
    intake = upper
    #print("***")
  }
  return(intake)
}

#Profit Function
calculate_profit <- function(zero_df, year) {
  Profit <- function(zero_df, year, profit) {
    Score = zero_df/year
    
    if (Score >= 1.0) {
      alpha <- 0
    } else if (Score >= 0.9) {
      alpha <- -0.014
    } else if (Score >= 0.8) {
      alpha <- -0.041
    } else if (Score >= 0.7) {
      alpha <- -0.068
    } else if (Score >= 0.6) {
      alpha <- -0.103
    } else if (Score >= 0.5) {
      alpha <- -0.157
    } else if (Score >= 0.4) {
      alpha <- -0.32
    } else if (Score >= 0.3) {
      alpha <- -0.45
    } else if (Score >= 0.2) {
      alpha <- -0.6
    } else if (Score >= 0.1) {
      alpha <- -0.75
    } else if (Score >= 0.05) {
      alpha <- -0.9
    } else {
      alpha <- -1
    }
    
    value = (profit * zero_df * (1 + alpha) * 1e6) / 1365
    return(value)
  }
  
  profit_vec <- c(
    Profit(sum(zero_df$A1), sum(year$A1), 2832),
    Profit(sum(zero_df$A2), sum(year$A2), 2832),
    Profit(sum(zero_df$A3), sum(year$A3), 2864),
    Profit(sum(zero_df$A4), sum(year$A4), 2540),
    Profit(sum(zero_df$A5), sum(year$A5), 2611),
    Profit(sum(zero_df$A6), sum(year$A6), 2611),
    Profit(sum(zero_df$A7), sum(year$A7), 2872),
    Profit(sum(zero_df$A8), sum(year$A8), 2872),
    Profit(sum(zero_df$A9), sum(year$A9), 2591),
    Profit(sum(zero_df$A10), sum(year$A10), 2591),
    Profit(sum(zero_df$A11), sum(year$A11), 2591),
    Profit(sum(zero_df$A12), sum(year$A12), 2591),
    Profit(sum(zero_df$A13), sum(year$A13), 3524),
    Profit(sum(zero_df$A14), sum(year$A14), 3524),
    Profit(sum(zero_df$A15), sum(year$A15), 3524),
    Profit(sum(zero_df$A16), sum(year$A16), 3524),
    
    sum(zero_df$I1) * 5583 * 1e6 / 1365,
    sum(zero_df$I2) * 5583 * 1e6 / 1365,
    sum(zero_df$I3) * 5583 * 1e6 / 1365,
    sum(zero_df$I4) * 5583 * 1e6 / 1365,
    sum(zero_df$I5) * 5583 * 1e6 / 1365
  )
  
  total_profit <- sum(profit_vec)
  
  upstream_profit <- sum(profit_vec[c(1, 2, 3, 4, 5, 6, 17, 9)])          # A1-A6, I1, A9
  midstream_profit <- sum(profit_vec[c(7, 8, 18, 19, 10, 11)])           # A7-8, I2-I3, A10-A11
  downstream_profit <- sum(profit_vec[c(20, 21, 12, 13, 14, 15, 16)])    # I4-5, A12-A16
  
  return(list(
    profit_vector = profit_vec,
    total_profit = total_profit,
    upstream_profit = upstream_profit,
    midstream_profit = midstream_profit,
    downstream_profit = downstream_profit
  ))
}

#Profit for each stakeholder group
region_scores <- function(zero_df, year) {
  # Upstream
  upstream_scores <- c(
    sum(zero_df$A1) / sum(year$A1), sum(zero_df$A2) / sum(year$A2),
    sum(zero_df$A3) / sum(year$A3), sum(zero_df$A4) / sum(year$A4),
    sum(zero_df$A5) / sum(year$A5), sum(zero_df$A6) / sum(year$A6),
    sum(zero_df$I1) / sum(year$I1), sum(zero_df$A9) / sum(year$A9)
  )
  
  # Midstream
  midstream_scores <- c(
    sum(zero_df$A7) / sum(year$A7), sum(zero_df$I2) / sum(year$I2),
    sum(zero_df$I3) / sum(year$I3), sum(zero_df$A8) / sum(year$A8),
    sum(zero_df$A10) / sum(year$A10), sum(zero_df$A11) / sum(year$A11)
  )
  
  # Downstream
  downstream_scores <- c(
    sum(zero_df$I4) / sum(year$I4), sum(zero_df$A12) / sum(year$A12),
    sum(zero_df$A13) / sum(year$A13), sum(zero_df$A14) / sum(year$A14),
    sum(zero_df$A15) / sum(year$A15), sum(zero_df$I5) / sum(year$I5),
    sum(zero_df$A16) / sum(year$A16)
  )
  
  #Total
  total_scores <- c(
    sum(zero_df$A1) / sum(year$A1), sum(zero_df$A2) / sum(year$A2),
    sum(zero_df$A3) / sum(year$A3), sum(zero_df$A4) / sum(year$A4),
    sum(zero_df$A5) / sum(year$A5), sum(zero_df$A6) / sum(year$A6),
    sum(zero_df$A7) / sum(year$A7), sum(zero_df$A8) / sum(year$A8),
    sum(zero_df$A9) / sum(year$A9), sum(zero_df$A10) / sum(year$A10),
    sum(zero_df$A11) / sum(year$A11), sum(zero_df$A12) / sum(year$A12),
    sum(zero_df$A13) / sum(year$A13), sum(zero_df$A14) / sum(year$A14),
    sum(zero_df$A15) / sum(year$A15), sum(zero_df$A16) / sum(year$A16),
    sum(zero_df$I1) / sum(year$I1), sum(zero_df$I2) / sum(year$I2), 
    sum(zero_df$I3) / sum(year$I3), sum(zero_df$I4) / sum(year$I4), 
    sum(zero_df$I5) / sum(year$I5)
  )
  
  return(list(
    upstream = mean(upstream_scores, na.rm = TRUE),
    midstream = mean(midstream_scores, na.rm = TRUE),
    downstream = mean(downstream_scores, na.rm = TRUE), # mean of stakeholder reliability for each year
    total  = mean(total_scores, na.rm = TRUE)
  ))
}


#Equity Index (CV)
equity_cv <- function(zero_df, year) { # for total basin
  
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
  sd_score <- sd(score_vec, na.rm = TRUE)
  if (mean_score == 0) return(NA)
  return(sd_score / mean_score)
}

upstream_intake <- function(storage, demand_total, demand, a1, a2, a3) {
  if (storage >= demand_total * 1.3) { #normal
    intake <- demand
    #print(" LV0 ")
  } else if (storage >= demand_total * 1.0) { #attention
    intake <- demand * a1
    #print(" LV1 ")
  } else if (storage >= demand_total * 0.4) { #caution
    intake <- demand * a2
    #print(" LV2 ")
  } else if (storage < demand_total * 0.1) { #critical
    intake <- 0
    #print(" No intake ")
  } else {
    intake <- demand * a3 #warning
    #print(" LV3 ")
  }
  return(min(intake, storage))
}

midstream_intake <- function(storage, demand_total, demand, b1, b2, b3) {
  if (storage >= demand_total * 1.3) { #normal
    intake <- demand
    #print(" LV0 ")
  } else if (storage >= demand_total * 1.0) { #attention
    intake <- demand * b1
    #print(" LV1 ")
  } else if (storage >= demand_total * 0.4) { #caution
    intake <- demand * b2
    #print(" LV2 ")
  } else if (storage < demand_total * 0.1) { #critical
    intake <- 0
    #print(" No intake ")
  } else { #warning
    intake <- demand * b3
    #print(" LV3 ")
  }
  return(min(intake, storage))
}

# Simulation Functions
up_NC_mid_NC <- function(year) {
  vars <- c(paste0("node", 1:9), paste0("A", 1:16), paste0("I", 1:5))
  zero_df <- as.data.frame(matrix(0, nrow = nrow(year), ncol = length(vars)))
  colnames(zero_df) <- vars
  
  for (t in 1:nrow(year)) {
    zero_df$A1[t] <- max_intake(year$JS[t], year$A1[t])
    zero_df$A2[t] <- max_intake(year$JS[t] - zero_df$A1[t], year$A2[t])
    zero_df$A3[t] <- max_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t], year$A3[t])
    zero_df$I1[t] <- max_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t], year$I1[t])
    zero_df$node3[t] <- year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t] - zero_df$I1[t]
    
    zero_df$A4[t] <- max_intake(year$DY[t], year$A4[t])
    zero_df$A5[t] <- max_intake(year$DY[t] - zero_df$A4[t], year$A5[t])
    zero_df$node1[t] <- year$DY[t] - zero_df$A4[t] - zero_df$A5[t]
    
    zero_df$A6[t] <- max_intake(year$GJ[t], year$A6[t])
    zero_df$node1[t] <- zero_df$node1[t] + year$GJ[t] - zero_df$A6[t]
    
    zero_df$A7[t] <- max_intake(zero_df$node1[t], year$A7[t])
    zero_df$I2[t] <- max_intake(zero_df$node1[t] - zero_df$A7[t], year$I2[t])
    zero_df$node2[t] <- zero_df$node1[t] - zero_df$A7[t] - zero_df$I2[t]
    
    zero_df$node2[t] <- zero_df$node2[t] + year$X500107[t]*0.4
    zero_df$A8[t] <- max_intake(zero_df$node2[t], year$A8[t])
    zero_df$I3[t] <- max_intake(zero_df$node2[t] - zero_df$A8[t], year$I3[t])
    zero_df$node3[t] <- zero_df$node3[t] + zero_df$node2[t] - zero_df$A8[t] - zero_df$I3[t]
    
    zero_df$A9[t] <- max_intake(year$NJ[t], year$A9[t])
    zero_df$node4[t] <- year$NJ[t] - zero_df$A9[t]
    
    zero_df$node4[t] <- zero_df$node4[t] + year$X500306[t]*0.4
    zero_df$A10[t] <- max_intake(zero_df$node4[t], year$A10[t])
    zero_df$A11[t] <- max_intake(zero_df$node4[t] - zero_df$A10[t], year$A11[t])
    zero_df$node5[t] <- zero_df$node4[t] - zero_df$A10[t] - zero_df$A11[t] + zero_df$node3[t]
    
    zero_df$A12[t] <- max_intake(zero_df$node5[t], year$A12[t])
    zero_df$I4[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t], year$I4[t])
    zero_df$A13[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t], year$A13[t])
    zero_df$A14[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t], year$A14[t])
    zero_df$node6[t] <- zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t] - zero_df$A14[t]
    
    zero_df$node6[t] <- zero_df$node6[t] + year$X500602[t]*0.4
    zero_df$A15[t] <- max_intake(zero_df$node6[t], year$A15[t])
    zero_df$I5[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t], year$I5[t])
    zero_df$A16[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t] - zero_df$I5[t], year$A16[t])
  }
  
  return(zero_df)
}


up_C_mid_NC <- function(year, alpha1, alpha2, alpha3) {
  vars <- c(paste0("node", 1:9), paste0("A", 1:16), paste0("I", 1:5))
  zero_df <- as.data.frame(matrix(0, nrow = nrow(year), ncol = length(vars)))
  colnames(zero_df) <- vars
  demand_total_JSto3 = year$A1 + year$A2 + year$A3 + year$I1
  demand_total_DYto1 = year$A4 + year$A5
  demand_total_GJto1 = year$A6
  demand_total_NJto4 = year$A9
  demand_total_1to2 = year$A7 + year$I2
  demand_total_2to3 = year$I3 + year$A8
  demand_total_4to5 = year$A10 + year$A11
  demand_total_5to6 = year$A12 + year$I4 + year$A13 + year$A14
  demand_total_6to7 = year$A15 + year$I5 + year$A16
  
  for (t in 1:nrow(year)) {
    zero_df$A1[t] <- upstream_intake(year$JS[t], demand_total_JSto3[t], year$A1[t], alpha1, alpha2, alpha3)
    zero_df$A2[t] <- upstream_intake(year$JS[t] - zero_df$A1[t], demand_total_JSto3[t], year$A2[t], alpha1, alpha2, alpha3)
    zero_df$A3[t] <- upstream_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t], demand_total_JSto3[t], year$A3[t], alpha1, alpha2, alpha3)
    zero_df$I1[t] <- upstream_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t], demand_total_JSto3[t], year$I1[t], alpha1, alpha2, alpha3)
    zero_df$node3[t] <- year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t] - zero_df$I1[t]
    
    zero_df$A4[t] <- upstream_intake(year$DY[t], demand_total_DYto1[t], year$A4[t], alpha1, alpha2, alpha3)
    zero_df$A5[t] <- upstream_intake(year$DY[t] - zero_df$A4[t], demand_total_DYto1[t], year$A5[t], alpha1, alpha2, alpha3)
    zero_df$node1[t] <- year$DY[t] - zero_df$A4[t] - zero_df$A5[t]
    
    zero_df$A6[t] <- upstream_intake(year$GJ[t], demand_total_GJto1[t], year$A6[t], alpha1, alpha2, alpha3)
    zero_df$node1[t] <- zero_df$node1[t] + year$GJ[t] - zero_df$A6[t]
    
    zero_df$A7[t] <- max_intake(zero_df$node1[t], year$A7[t])
    zero_df$I2[t] <- max_intake(zero_df$node1[t] - zero_df$A7[t], year$I2[t])
    zero_df$node2[t] <- zero_df$node1[t] - zero_df$A7[t] - zero_df$I2[t]
    
    zero_df$node2[t] <- zero_df$node2[t] + year$X500107[t]*0.4
    zero_df$A8[t] <- max_intake(zero_df$node2[t], year$A8[t])
    zero_df$I3[t] <- max_intake(zero_df$node2[t] - zero_df$A8[t], year$I3[t])
    zero_df$node3[t] <- zero_df$node3[t] + zero_df$node2[t] - zero_df$A8[t] - zero_df$I3[t]
    
    zero_df$A9[t] <- upstream_intake(year$NJ[t], demand_total_NJto4[t], year$A9[t], alpha1, alpha2, alpha3)
    zero_df$node4[t] <- year$NJ[t] - zero_df$A9[t]
    
    zero_df$node4[t] <- zero_df$node4[t] + year$X500306[t]*0.4
    zero_df$A10[t] <- max_intake(zero_df$node4[t], year$A10[t])
    zero_df$A11[t] <- max_intake(zero_df$node4[t] - zero_df$A10[t], year$A11[t])
    zero_df$node5[t] <- zero_df$node4[t] - zero_df$A10[t] - zero_df$A11[t] + zero_df$node3[t]
    
    zero_df$A12[t] <- max_intake(zero_df$node5[t], year$A12[t])
    zero_df$I4[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t], year$I4[t])
    zero_df$A13[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t], year$A13[t])
    zero_df$A14[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t], year$A14[t])
    zero_df$node6[t] <- zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t] - zero_df$A14[t]
    
    zero_df$node6[t] <- zero_df$node6[t] + year$X500602[t]*0.4
    zero_df$A15[t] <- max_intake(zero_df$node6[t], year$A15[t])
    zero_df$I5[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t], year$I5[t])
    zero_df$A16[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t] - zero_df$I5[t], year$A16[t])
  }
  
  return(zero_df)
}

up_NC_mid_C <- function(year, beta1, beta2, beta3) {
  vars <- c(paste0("node", 1:9), paste0("A", 1:16), paste0("I", 1:5))
  zero_df <- as.data.frame(matrix(0, nrow = nrow(year), ncol = length(vars)))
  colnames(zero_df) <- vars
  demand_total_JSto3 = year$A1 + year$A2 + year$A3 + year$I1
  demand_total_DYto1 = year$A4 + year$A5
  demand_total_GJto1 = year$A6
  demand_total_NJto4 = year$A9
  demand_total_1to2 = year$A7 + year$I2
  demand_total_2to3 = year$I3 + year$A8
  demand_total_4to5 = year$A10 + year$A11
  demand_total_5to6 = year$A12 + year$I4 + year$A13 + year$A14
  demand_total_6to7 = year$A15 + year$I5 + year$A16
  
  for (t in 1:nrow(year)) {
    zero_df$A1[t] <- max_intake(year$JS[t], year$A1[t])
    zero_df$A2[t] <- max_intake(year$JS[t] - zero_df$A1[t], year$A2[t])
    zero_df$A3[t] <- max_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t], year$A3[t])
    zero_df$I1[t] <- max_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t], year$I1[t])
    zero_df$node3[t] <- year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t] - zero_df$I1[t]
    
    zero_df$A4[t] <- max_intake(year$DY[t], year$A4[t])
    zero_df$A5[t] <- max_intake(year$DY[t] - zero_df$A4[t], year$A5[t])
    zero_df$node1[t] <- year$DY[t] - zero_df$A4[t] - zero_df$A5[t]
    
    zero_df$A6[t] <- max_intake(year$GJ[t], year$A6[t])
    zero_df$node1[t] <- zero_df$node1[t] + year$GJ[t] - zero_df$A6[t]
    
    zero_df$A7[t] <- midstream_intake(zero_df$node1[t], demand_total_1to2[t], year$A7[t], beta1, beta2, beta3)
    zero_df$I2[t] <- midstream_intake(zero_df$node1[t] - zero_df$A7[t], demand_total_1to2[t], year$I2[t], beta1, beta2, beta3)
    zero_df$node2[t] <- zero_df$node1[t] - zero_df$A7[t] - zero_df$I2[t]
    
    zero_df$node2[t] <- zero_df$node2[t] + year$X500107[t]*0.4
    zero_df$A8[t] <- midstream_intake(zero_df$node2[t], demand_total_2to3[t], year$A8[t], beta1, beta2, beta3)
    zero_df$I3[t] <- midstream_intake(zero_df$node2[t] - zero_df$A8[t], demand_total_2to3[t], year$I3[t], beta1, beta2, beta3)
    zero_df$node3[t] <- zero_df$node3[t] + zero_df$node2[t] - zero_df$A8[t] - zero_df$I3[t]
    
    zero_df$A9[t] <- max_intake(year$NJ[t], year$A9[t])
    zero_df$node4[t] <- year$NJ[t] - zero_df$A9[t]
    
    zero_df$node4[t] <- zero_df$node4[t] + year$X500306[t]*0.4
    zero_df$A10[t] <- midstream_intake(zero_df$node4[t], demand_total_4to5[t], year$A10[t], beta1, beta2, beta3)
    zero_df$A11[t] <- midstream_intake(zero_df$node4[t] - zero_df$A10[t], demand_total_4to5[t], year$A11[t], beta1, beta2, beta3)
    zero_df$node5[t] <- zero_df$node4[t] - zero_df$A10[t] - zero_df$A11[t] + zero_df$node3[t]
    
    zero_df$A12[t] <- max_intake(zero_df$node5[t], year$A12[t])
    zero_df$I4[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t], year$I4[t])
    zero_df$A13[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t], year$A13[t])
    zero_df$A14[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t], year$A14[t])
    zero_df$node6[t] <- zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t] - zero_df$A14[t] + year$X500602[t]*0.4
    
    zero_df$A15[t] <- max_intake(zero_df$node6[t], year$A15[t])
    zero_df$I5[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t], year$I5[t])
    zero_df$A16[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t] - zero_df$I5[t], year$A16[t])
  }
  
  return(zero_df)
}

up_C_mid_C <- function(year, alpha1, alpha2, alpha3, beta1, beta2, beta3) {
  vars <- c(paste0("node", 1:9), paste0("A", 1:16), paste0("I", 1:5))
  zero_df <- as.data.frame(matrix(0, nrow = nrow(year), ncol = length(vars)))
  colnames(zero_df) <- vars
  demand_total_JSto3 = year$A1 + year$A2 + year$A3 + year$I1
  demand_total_DYto1 = year$A4 + year$A5
  demand_total_GJto1 = year$A6
  demand_total_NJto4 = year$A9
  demand_total_1to2 = year$A7 + year$I2
  demand_total_2to3 = year$I3 + year$A8
  demand_total_4to5 = year$A10 + year$A11
  demand_total_5to6 = year$A12 + year$I4 + year$A13 + year$A14
  demand_total_6to7 = year$A15 + year$I5 + year$A16
  
  for (t in 1:nrow(year)) {
    zero_df$A1[t] <- upstream_intake(year$JS[t], demand_total_JSto3[t], year$A1[t], alpha1, alpha2, alpha3)
    zero_df$A2[t] <- upstream_intake(year$JS[t] - zero_df$A1[t], demand_total_JSto3[t], year$A2[t], alpha1, alpha2, alpha3)
    zero_df$A3[t] <- upstream_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t], demand_total_JSto3[t], year$A3[t], alpha1, alpha2, alpha3)
    zero_df$I1[t] <- upstream_intake(year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t], demand_total_JSto3[t], year$I1[t], alpha1, alpha2, alpha3)
    zero_df$node3[t] <- year$JS[t] - zero_df$A1[t] - zero_df$A2[t] - zero_df$A3[t] - zero_df$I1[t]
    
    zero_df$A4[t] <- upstream_intake(year$DY[t], demand_total_DYto1[t], year$A4[t], alpha1, alpha2, alpha3)
    zero_df$A5[t] <- upstream_intake(year$DY[t] - zero_df$A4[t], demand_total_DYto1[t], year$A5[t], alpha1, alpha2, alpha3)
    zero_df$node1[t] <- year$DY[t] - zero_df$A4[t] - zero_df$A5[t]
    
    zero_df$A6[t] <- upstream_intake(year$GJ[t], demand_total_GJto1[t], year$A6[t], alpha1, alpha2, alpha3)
    zero_df$node1[t] <- zero_df$node1[t] + year$GJ[t] - zero_df$A6[t]
    
    zero_df$A7[t] <- midstream_intake(zero_df$node1[t], demand_total_1to2[t], year$A7[t], beta1, beta2, beta3)
    zero_df$I2[t] <- midstream_intake(zero_df$node1[t] - zero_df$A7[t], demand_total_1to2[t], year$I2[t], beta1, beta2, beta3)
    zero_df$node2[t] <- zero_df$node1[t] - zero_df$A7[t] - zero_df$I2[t]
    
    zero_df$node2[t] <- zero_df$node2[t] + year$X500107[t]*0.4
    zero_df$A8[t] <- midstream_intake(zero_df$node2[t], demand_total_2to3[t], year$A8[t], beta1, beta2, beta3)
    zero_df$I3[t] <- midstream_intake(zero_df$node2[t] - zero_df$A8[t], demand_total_2to3[t], year$I3[t], beta1, beta2, beta3)
    zero_df$node3[t] <- zero_df$node3[t] + zero_df$node2[t] - zero_df$A8[t] - zero_df$I3[t]
    
    zero_df$A9[t] <- upstream_intake(year$NJ[t], demand_total_NJto4[t], year$A9[t], alpha1, alpha2, alpha3)
    zero_df$node4[t] <- year$NJ[t] - zero_df$A9[t]
    
    zero_df$node4[t] <- zero_df$node4[t] + year$X500306[t]*0.4
    zero_df$A10[t] <- midstream_intake(zero_df$node4[t], demand_total_4to5[t], year$A10[t], beta1, beta2, beta3)
    zero_df$A11[t] <- midstream_intake(zero_df$node4[t] - zero_df$A10[t], demand_total_4to5[t], year$A11[t], beta1, beta2, beta3)
    zero_df$node5[t] <- zero_df$node4[t] - zero_df$A10[t] - zero_df$A11[t] + zero_df$node3[t]
    
    zero_df$A12[t] <- max_intake(zero_df$node5[t], year$A12[t])
    zero_df$I4[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t], year$I4[t])
    zero_df$A13[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t], year$A13[t])
    zero_df$A14[t] <- max_intake(zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t], year$A14[t])
    zero_df$node6[t] <- zero_df$node5[t] - zero_df$A12[t] - zero_df$I4[t] - zero_df$A13[t] - zero_df$A14[t] + year$X500602[t]*0.4
    
    zero_df$A15[t] <- max_intake(zero_df$node6[t], year$A15[t])
    zero_df$I5[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t], year$I5[t])
    zero_df$A16[t] <- max_intake(zero_df$node6[t] - zero_df$A15[t] - zero_df$I5[t], year$A16[t])
  }
  
  return(zero_df)
}

#Now run the non-cooperative model for all 28 years (Simulation)
results_list_NCNC <- list()

for (i in seq(1, nrow(df), by = 12)) {
  year <- df[i:(i + 11), ]
  Downstream_Non_Irr_Season =0.7
  Downstream_Irr_Season =0.3
  
  year[1:7, 2:5] <- year[1:7, 2:5] * Downstream_Non_Irr_Season 
  year[8:12, 2:5] <- year[8:12, 2:5] * Downstream_Irr_Season 
  year[, 6:26] <- year[, 6:26] * 0.6 #Water withdrawal ratio (withdrawal 60% of Maximum water rights)
  
  zero_df <- up_NC_mid_NC(year)
  
  profit_info <- calculate_profit(zero_df, year)
  cv_score = equity_cv(zero_df, year)
  regions_average = region_scores(zero_df, year)
  
  results_list_NCNC[[paste0("Period_", i, "_to_", i + 11)]] <- list(
    profit = profit_info$total_profit,
    upstream_profit = profit_info$upstream_profit, 
    midstream_profit = profit_info$midstream_profit, 
    downstream_profit = profit_info$downstream_profit, 
    cv = cv_score,
    regions_avg = regions_average
  )
}

profit_df_NCNC <- tibble()

for (i in seq_along(results_list_NCNC)) {
  result_NCNC <- results_list_NCNC[[i]]
  
  profit_df_NCNC <- bind_rows(profit_df_NCNC, tibble(
    Period = names(results_list_NCNC)[i],
    Type = c("Upstream", "Midstream", "Downstream", "Net Profit"),
    Value = c(result_NCNC$upstream_profit, result_NCNC$midstream_profit, 
              result_NCNC$downstream_profit, result_NCNC$profit)
  ))
}

profit_df_NCNC <- profit_df_NCNC %>%
  mutate(
    Type = factor(Type, levels = c("Upstream", "Midstream", 
                                   "Downstream", "Net Profit")),
    Value = Value / 1e7
  )

region_df_NCNC <- tibble()

for (i in seq_along(results_list_NCNC)) {
  avg <- results_list_NCNC[[i]]$regions_avg
  region_df_NCNC <- bind_rows(region_df_NCNC,
                              tibble(
                                Period = i,
                                Region = c("Upstream", "Midstream", 
                                           "Downstream", "Total", "CV"),
                                Score = c(avg$upstream, avg$midstream, 
                                          avg$downstream, avg$total, 
                                          results_list_NCNC[[i]]$cv)
                              )
  )
}


results_list_CC <- list()
for (i in seq(1, nrow(df), by = 12)) {
  year <- df[i:(i + 11), ]
  
  Downstream_Non_Irr_Season =0.7
  Downstream_Irr_Season =0.3
  
  year[1:7, 2:5] <- year[1:7, 2:5] * Downstream_Non_Irr_Season 
  year[8:12, 2:5] <- year[8:12, 2:5] * Downstream_Irr_Season 
  
  year[, 6:26] <- year[, 6:26] * 0.6 #Water withdrawal ratio (withdrawal 60% of Maximum water rights)
  #Using the Knee point solution from the optimization results (these parameters are calculated in the later part)
  zero_df <- up_C_mid_C(year, 0.8, 0.6, 0.5, 1, 0.2, 0.1) 
  
  profit_info <- calculate_profit(zero_df, year)
  
  cv_score = equity_cv(zero_df, year)
  regions_average = region_scores(zero_df, year)
  
  results_list_CC[[paste0("Period_", i, "_to_", i + 11)]] <- list(
    profit = profit_info$total_profit,
    upstream_profit = profit_info$upstream_profit, 
    midstream_profit = profit_info$midstream_profit, 
    downstream_profit = profit_info$downstream_profit, 
    cv = cv_score,
    regions_avg = regions_average
  )
}

profit_df_CC <- tibble()

for (i in seq_along(results_list_CC)) {
  result_CC <- results_list_CC[[i]]
  
  profit_df_CC <- bind_rows(profit_df_CC, tibble(
    Period = names(results_list_CC)[i],
    Type = c("Upstream", "Midstream", "Downstream", "Net Profit"),
    Value = c(result_CC$upstream_profit, result_CC$midstream_profit, 
              result_CC$downstream_profit, result_CC$profit)
  ))
}

profit_df_CC <- profit_df_CC %>%
  mutate(
    Type = factor(Type, levels = c("Upstream", "Midstream", 
                                   "Downstream", "Net Profit")),
    Value = Value / 1e7
  )

region_df_CC <- tibble()

for (i in seq_along(results_list_CC)) {
  avg <- results_list_CC[[i]]$regions_avg
  region_df_CC <- bind_rows(region_df_CC,
                            tibble(
                              Period = i,
                              Region = c("Upstream", "Midstream", 
                                         "Downstream", "Total", "CV"),
                              Score = c(avg$upstream, avg$midstream, 
                                        avg$downstream, avg$total, 
                                        results_list_CC[[i]]$cv)
                            )
  )
}