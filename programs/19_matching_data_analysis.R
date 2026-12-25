# -------------------------- #
#   Match data analysis      #
# -------------------------- #


network_simulations <- readRDS("data_for_analysis/network_simulations.rds")
movement_breakdown <- readRDS("data_for_analysis/data_for_analysis.rds")
match_data <- dplyr::select(
  movement_breakdown, 
  c(
    transitivity, goal_reg_change,  
    rebstrength, n_groups,  
    milper, no_new_battle, 
    areainsquarekilometers, 
    year, 
    range, 
    cumulative_battles,
    actorid, gwno
  )
) %>% filter(
  !is.na(milper)
)
# Perform matching
m.out <- matchit(goal_reg_change ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = match_data, method = "nearest")
matched_data_for_analysis <- match.data(m.out)

biv_groups <- lme4::lmer(transitivity ~ n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|year) + (1|actorid), data = matched_data_for_analysis,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
biv_strength <- lme4::lmer(transitivity ~ rebstrength + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|year) + (1|actorid), data = matched_data_for_analysis,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
biv_goal <- lme4::lmer(transitivity ~ goal_reg_change + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|year) + (1|actorid), data = matched_data_for_analysis,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))


matched_data_regs <- data.frame(
  matched_data = c(
    "Number of\ngroups",
    "Strength",
    "Revolutionary"
    ),
  coef = c(
    fixef(biv_groups)[2],
    fixef(biv_strength)[2],
    fixef(biv_goal)[2]
  ),
  se = c(
    summary(biv_groups)$coefficient[2,2],
    summary(biv_strength)$coefficient[2,2],
    summary(biv_goal)$coefficient[2,2]
  )
) %>% mutate(
  lb = coef - 1.96 * se,
  ub = coef + 1.96 * se,
  label_dat = "Data matched on group goal"
)

ggplot(matched_data_regs, aes(x = coef, y = matched_data, xmin = lb, xmax = ub)) + 
  geom_errorbar(width = 0.2, size = 2) + 
  theme_bw() + 
  labs(x = "Coefficient estimate", y = "") + 
  facet_wrap(~label_dat) +
  theme(legend.position = "none",
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        strip.text = element_text(size = 14),
        legend.text = element_text(size = 12)) + 
  geom_vline(xintercept = 0, size = 2, linetype = "dashed")
ggsave("images/matched_data.png", width = 8, height = 6, units = "in")


network_simulations_plot <- filter(
  network_simulations, 
  group %in% movement_breakdown$group,
  density > 0.001
) %>% mutate(
  group = substr(group, 1, 30)
) %>% dplyr::select(
  -c(
    nodes, density, edges
  )
) %>% reshape2::melt(
  id = c("group", "transitivity", "hub_score", "authority_score", "degree_centralization")
) %>% mutate(
  variable = as.character(variable),
  measure  = NA,
  measure = ifelse(grepl("trans", variable), "Transitivity", measure),
  measure = ifelse(grepl("aut", variable), "Authority score", measure),
  measure = ifelse(grepl("hub", variable),  "Hub score", measure),
  measure = ifelse(grepl("deg", variable), "Degree centralization", measure),
  simulate = NA, 
  simulate = ifelse(grepl("_er", variable), "Random graph", simulate),
  simulate = ifelse(grepl("_ws", variable), "Watts-Strogatz", simulate),
  simulate = ifelse(grepl("_ba", variable), "Barabási-Albert", simulate)
) 

point_data <- bind_rows(
  data.frame(
    value = network_simulations$transitivity,
    group = network_simulations$group,
    fill = "Random graph", 
    measure = "Transitivity"
  ),
  data.frame(
    value = network_simulations$authority_score,
    group = network_simulations$group,
    fill = "Random graph", 
    measure = "Authority score"
  ),
  data.frame(
    value = network_simulations$hub_score,
    group = network_simulations$group,
    fill = "Random graph", 
    measure = "Hub score"
  ),
  data.frame(
    value = network_simulations$degree_centralization,
    group = network_simulations$group,
    fill = "Random graph", 
    measure = "Degree centralization"
  )
)


ggplot(subset(network_simulations_plot, measure == "Transitivity"), aes(x = value, y = reorder(group, transitivity), fill = simulate, col = simulate)) + 
  geom_boxplot() + 
  scale_colour_brewer(palette = "Dark2") + 
  scale_fill_brewer(palette = "Dark2") + 
  theme_bw() + 
  facet_grid(measure~simulate, scales = "free_x") + 
  geom_point(data = subset(network_simulations_plot, measure == "Transitivity"), aes(x = transitivity, y = group), col = "black", shape = 4, size = 2) + 
  theme(legend.position = "none",
        axis.text.y = element_text(size = 13),
        axis.text.x = element_text(size = 18),
        axis.title = element_text(size = 18),
        strip.text = element_text(size = 22),
        legend.text = element_text(size = 12)) + 
  labs(y = "", x = "Simulated measures against observed measures") 

ggsave("images/transitivity_simulations.png", width = 20, height = 14, units = "in")

ggplot(subset(network_simulations_plot, measure == "Degree centralization"), aes(x = value, y = reorder(group, degree_centralization), fill = simulate, col = simulate)) + 
  geom_boxplot() + 
  scale_colour_brewer(palette = "Dark2") + 
  scale_fill_brewer(palette = "Dark2") + 
  theme_bw() + 
  facet_grid(measure~simulate, scales = "free_x") + 
  geom_point(data = subset(network_simulations_plot, measure == "Degree centralization"), aes(x = degree_centralization, y = group), col = "black", shape = 4, size = 2) + 
  theme(legend.position = "none",
        axis.text.y = element_text(size = 13),
        axis.text.x = element_text(size = 18),
        axis.title = element_text(size = 18),
        strip.text = element_text(size = 22),
        legend.text = element_text(size = 12)) + 
  labs(y = "", x = "Simulated measures against observed measures") 

ggsave("images/deg_cent_simulations.png", width = 20, height = 14, units = "in")




goal_accuracy_trans   <- c()
goal_accuracy_capital <- c()
strength_accuracy_trans   <- c()
strength_accuracy_capital <- c()
n_groups_accuracy_trans   <- c()
n_groups_accuracy_capital <- c()
vip_trans_goal <- c()
vip_capti_goal <- c()
vip_trans_str  <- c()
vip_capti_str <- c()
vip_trans_mpcw <- c()
vip_capti_mpcw <- c()

set.seed(1)
for (i in 1:1000)
{
  # Bootstrap resample (with replacement); rows not drawn (~37%) form the out-of-bag test set
  train_data_rows <- sample(nrow(movement_breakdown), replace = T) 
  
  pred_trans                <- glm(goal_reg_change ~ transitivity + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,], family = "binomial")
  pred_cap_attacks          <- glm(goal_reg_change ~ capital_attacks + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,], family = "binomial")
  pred_trans_strength       <- glm(rebstrength ~ transitivity + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,])
  pred_cap_attacks_strength <- glm(rebstrength ~ capital_attacks + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,])
  pred_trans_n_groups       <- glm(n_groups ~ transitivity + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,])
  pred_cap_attacks_n_groups <- glm(n_groups ~ capital_attacks + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,])
  combined_reg              <- glm(goal_reg_change ~ transitivity + capital_attacks + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,], family = "binomial")
  combined_str              <- glm(rebstrength ~ transitivity + capital_attacks + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,])
  combined_mpw              <- glm(n_groups ~ transitivity + capital_attacks + poly(year, 2) + poly(range, 2) + offset(cumulative_battles), data = movement_breakdown[train_data_rows,])
  vip_reg <- vip(combined_reg)$data
  vip_str <- vip(combined_str)$data
  vip_mpw <- vip(combined_mpw)$data
  
  
  pred_values_trans         <- predict(pred_trans, newdata = movement_breakdown[-unique(train_data_rows),], type = "response")
  pred_values_cap           <- predict(pred_cap_attacks, newdata = movement_breakdown[-unique(train_data_rows),], type = "response")
  pred_values_trans_str     <- predict(pred_trans_strength, newdata = movement_breakdown[-unique(train_data_rows),])
  pred_values_cap_str       <- predict(pred_cap_attacks_strength, newdata = movement_breakdown[-unique(train_data_rows),])
  pred_values_trans_ngroup  <- predict(pred_trans_n_groups, newdata = movement_breakdown[-unique(train_data_rows),])
  pred_values_cap_ngroup    <- predict(pred_cap_attacks_n_groups, newdata = movement_breakdown[-unique(train_data_rows),])
  vip_reg$Importance[vip_reg$Variable == "transitivity"]
  vip_trans_goal[i] <- vip_reg$Importance[vip_reg$Variable == "transitivity"]
  vip_capti_goal[i] <- vip_reg$Importance[vip_reg$Variable == "capital_attacks"]
  vip_trans_str[i]  <- vip_str$Importance[vip_str$Variable == "transitivity"]
  vip_capti_str[i]  <- vip_str$Importance[vip_str$Variable == "capital_attacks"]
  vip_trans_mpcw[i] <- vip_mpw$Importance[vip_mpw$Variable == "transitivity"]
  vip_capti_mpcw[i] <- vip_mpw$Importance[vip_mpw$Variable == "capital_attacks"]
  
  goal_accuracy_trans[i] <- sum(diag(prop.table(table(round(pred_values_trans), movement_breakdown[-train_data_rows,]$goal_reg_change))))
  goal_accuracy_capital[i] <- sum(diag(prop.table(table(round(pred_values_cap), movement_breakdown[-train_data_rows,]$goal_reg_change))))
  strength_accuracy_trans[i] <- mean((pred_values_trans_str - movement_breakdown[-train_data_rows,]$rebstrength) ^ 2)
  strength_accuracy_capital[i] <- mean((pred_values_cap_str - movement_breakdown[-train_data_rows,]$rebstrength) ^ 2)
  n_groups_accuracy_trans[i]   <- mean((pred_values_trans_ngroup - movement_breakdown[-train_data_rows,]$n_groups) ^ 2)
  n_groups_accuracy_capital[i] <- mean((pred_values_cap_ngroup - movement_breakdown[-train_data_rows,]$n_groups) ^ 2)
  
  
  cat(paste0("\rPct: ", round(i/1000, 4) * 100, "%.        "))
}

accuracy_plot <- bind_rows(
  data.frame(
    dv = "Group goal",
    transitivity = goal_accuracy_trans,
    capital = goal_accuracy_capital,
    transitivity_vip = vip_trans_goal,
    capital_vip = vip_capti_goal,
    accuracy_perf = ifelse(goal_accuracy_trans > goal_accuracy_capital, "Transitivity model", "Capital model"),
    vip_perf = ifelse(vip_trans_goal > vip_capti_goal, "Transitivity model", "Capital model"),
    label = "Bootstrapped model accuracy (out-of-bag test sets)"
  ),
  data.frame(
    dv = "Rebel strength",
    transitivity = strength_accuracy_trans,
    capital = strength_accuracy_capital,
    transitivity_vip = vip_trans_str,
    capital_vip = vip_capti_str,
    accuracy_perf = ifelse(strength_accuracy_trans < strength_accuracy_capital, "Transitivity model", "Capital model"),
    vip_perf = ifelse(strength_accuracy_trans > strength_accuracy_capital, "Transitivity model", "Capital model"),
    label = "Bootstrapped model accuracy (out-of-bag test sets)"
  ),
  data.frame(
    dv = "Number of groups",
    transitivity = n_groups_accuracy_trans,
    capital = n_groups_accuracy_capital,
    transitivity_vip = vip_trans_mpcw,
    capital_vip = vip_capti_mpcw,
    accuracy_perf = ifelse(n_groups_accuracy_trans < n_groups_accuracy_capital, "Transitivity model", "Capital model"),
    vip_perf = ifelse(n_groups_accuracy_trans > n_groups_accuracy_capital, "Transitivity model", "Capital model"),
    label = "Bootstrapped model accuracy (out-of-bag test sets)"
  )
)


accuracy_summary <- accuracy_plot %>%
  group_by(dv) %>%
  summarise(
    transitivity_mse = mean(transitivity),
    capital_mse = mean(capital),
    min_trans = min(transitivity),
    min_cap = max(capital),
    mean_diff = transitivity_mse - capital_mse,
    p_value = "> 0.05",
    accuracy_perf = NA
  )

# # Merge the accuracy_summary data with the main data frame to ensure the values are available for plotting
# accuracy_plot <- accuracy_plot %>%
#   left_join(accuracy_summary, by = "dv")

# Perform t-tests for each dependent variable
accuracy_t_tests <- accuracy_plot %>%
  group_by(dv) %>%
  summarise(
    transitivity_mse = mean(transitivity),
    capital_mse = mean(capital),
    min_trans = min(transitivity),
    min_cap = min(capital),
    t_test = list(t.test(transitivity, capital)),
    t_stat = t_test[[1]]$statistic,
    p_value = t_test[[1]]$p.value,
    mean_diff = t_test[[1]]$estimate[1] - t_test[[1]]$estimate[2]
  ) %>% dplyr::select(-t_test)

# Merge the t-test results with the main data frame
accuracy_plot <- accuracy_plot %>%
  left_join(accuracy_t_tests, by = "dv")



ggplot(accuracy_plot, aes(x = transitivity, y = capital, col = accuracy_perf, shape = accuracy_perf)) + 
  geom_point(size = 3, alpha = 0.55) + 
  theme_bw() + 
  scale_color_manual(values = c("gray20", "purple")) + 
  labs(col = "Model is\nmore accurate:", shape = "Model is\nmore accurate:", x = "Transitivity", y = "Capital attacks", caption = "Regressions include offset measures for total battles") + 
  facet_wrap(~paste0(dv, " MSE"), scales = "free") +
  theme(legend.position = "bottom",
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        strip.text = element_text(size = 14),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 14))  
#geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black") +
# Add MSE, mean difference, and p-value annotations near bottom-left corner

ggsave("images/accuracy_check_mse.png", width = 11, height = 7, units = "in")

ggplot(accuracy_plot, aes(x = transitivity_vip, y = capital_vip, col = accuracy_perf, shape = accuracy_perf)) + 
  geom_point(size = 3, alpha = 0.55) + 
  theme_bw() + 
  scale_color_manual(values = c("gray20", "purple")) + 
  labs(col = "Model is\nmore accurate:", shape = "Model is\nmore accurate:", x = "Transitivity", y = "Capital attacks", caption = "Regressions include offset measures for total battles") + 
  facet_wrap(~paste0(dv, " VIP"), scales = "free") +
  theme(legend.position = "bottom",
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        strip.text = element_text(size = 14),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 14))  
#geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black") +
# Add MSE, mean difference, and p-value annotations near bottom-left corner

ggsave("images/accuracy_check_vip.png", width = 11, height = 7, units = "in")
