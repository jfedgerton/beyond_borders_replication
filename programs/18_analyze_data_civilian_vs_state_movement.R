# -------------------------- #
#   Civilian versus state    #
#   rebel movements          #
# -------------------------- #


dir.create("images", recursive = T, showWarnings = F)
dir.create("models", recursive = T, showWarnings = F)

## Extant work plot
article_data <- read.csv("data_for_analysis/article_data.csv")
article_data <- mutate(
  article_data,
  count = 1
) %>% aggregate(
  data = ., count ~ groups + dv + n + measure + extant, FUN = "sum"
) %>% mutate(
  measure = as.character(measure), 
  measure = ifelse(grepl("network", measure), "Geographic\nClustering/\nNetwork\nMeasure", measure),
  dv = as.character(dv), 
  dv = ifelse(grepl("Both", dv), "Separate\nanalysis of\ncivilians and\nstate-based\nviolence", dv),
  dv = ifelse(grepl("Combined", dv), "Combined\nanalysis of\ncivilians and\nstate-based\nviolence", dv),
  dv = factor(dv, levels = c("Other", "Civilian", "State", "Combined\nanalysis of\ncivilians and\nstate-based\nviolence", "Separate\nanalysis of\ncivilians and\nstate-based\nviolence"),
              labels = c("Other", "Civilian", "State", "Both\ncivilian/state", "Separate\ncivilian/state")),
  n  = gsub(" ", "\n", n),
  groups = as.character(groups),
  groups = ifelse(groups == "Revolutionary", "Revolu-\ntionary", groups),
  groups = ifelse(groups == "Secessionist", "Secess-\nionist", groups),
  groups = factor(groups, levels = c("Both", "Revolu-\ntionary", "Secess-\nionist"), labels = c("Both", "Revolutionary", "Secessionist")),
  n = factor(n, levels = c("Single\ncase", "Multiple\nstates", "Time-Series\nCross-Sectional"), labels = c("Single state", "Multiple states", "Time-series Cross-sectional")),
  measure = factor(measure, levels = c("Subnational", "Geographic\nClustering/\nNetwork\nMeasure"), labels = c("Subnational", "Clustering\nmeasure")),
  extant = factor(extant, levels = c("Our contribution", "Existing work"),  labels = c("Our contribution", "Existing scholarship"))
) 

ggplot(data = article_data,
       aes(axis1 = groups, axis2 = measure, axis3 = dv,
           y = count)) +
  scale_x_discrete(limits = c("Rebel goals", "Case selection", "Violence against"), expand = c(.05, .005)) +
  xlab("Research design") +
  ylab("Count of articles") +
  geom_alluvium(aes(fill = n)) +
  geom_stratum(fill = "gray99") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 4) +
  theme_bw() +
  theme(legend.position = "bottom",
        legend.title = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 12),
        strip.text = element_text(size = 12),
        legend.text = element_text(size = 10)) + 
  scale_fill_brewer(palette = "Dark2")

ggsave("images/extant_research.png", width = 9, height = 7, units = "in")


sum(article_data$count[article_data$groups != "Both"])/sum(article_data$count)
sum(article_data$count[article_data$measure == "Subnational"])/sum(article_data$count)
sum(article_data$count[article_data$dv == "Separate\ncivilian/state"])/sum(article_data$count)
sum(article_data$count[article_data$n == "Single state"])/sum(article_data$count)

## Load in the data 
all_movements <- readRDS("data_for_analysis/all_movements_v2.rds")
all_movements <- distinct(
  all_movements, 
  actorid, range, date, .keep_all = T
)

subset_all_data <- dplyr::select(
  all_movements, 
  actorid, range, file_name, date, year, month, 
  deaths_inflicted, deaths_sustained, deaths_civilians, 
  battles, group, type_violence_1, type_violence_2, type_violence_3,
  gwno, density, transitivity, transitivity_local, edges,
  authority_score, capital_attacks, degree_distribution, loops, 
  degree_centralization, degree_centralization_out, milper, 
  pec, tpop, upop, areainsquarekilometers, authority_score, hub_score,
  v2x_polyarchy, wbgdp2011est, wbgdppc2011est, gacronym,
  goalindep, goalauto, goalrights, goalrep, goalchange, goaldem, goalother
)

## Merge in other variables 
rebstrength   <- readRDS("data/rebel_strength_by_actorid.rds")
rebstrength   <- mutate(
  rebstrength,
  rebstrength = factor(
    rebstrength,
    levels = c(
      "much weaker",
      "weaker",
      "parity",
      "stronger",
      "much stronger"
    )
  ),
  rebstrength = as.numeric(rebstrength)
) %>%  plyr::ddply(
  .(actorid),
  summarize,
  rebesthigh  = mean(rebesthigh, na.rm = T),
  rebestlow   = mean(rebestlow, na.rm = T),
  rebestimate = mean(rebestimate, na.rm = T),
  rebstrength = mean(rebstrength, na.rm = T)
) 


all_movements <- left_join(
  all_movements, 
  rebstrength,
  multiple = "all",
  by = "actorid"
) %>% distinct()

all_movements <- arrange(
  all_movements, 
  actorid, range
) %>% group_by(
  actorid
) %>% mutate(
  cumulative_battles          = cumsum(battles),
  cumulative_deaths_inflicted = cumsum(deaths_inflicted),
  cumulative_deaths_civilians = cumsum(deaths_civilians),
  cumulative_deaths_sustained = cumsum(deaths_sustained),
  cumulative_capital_attacks  = cumsum(capital_attacks)
) %>% ungroup(.)

## Create unit for observation
all_movements_merge <- distinct(
  all_movements, 
  actorid, range, year, date, group,
  transitivity, transitivity_local,
  degree_centralization, density, authority_score, hub_score,
  degree_distribution, loops, battles,
  degree_centralization_out, edges, rebstrength,
  .keep_all = T
) %>% dplyr::select(
  actorid, range, year, 
  deaths_inflicted, 
  deaths_sustained, 
  type_violence_1, 
  type_violence_2, 
  type_violence_3,
  battles, 
  date, gwno, pec, tpop, upop,  milper,
  areainsquarekilometers, 
  gacronym, goalindep, goalauto, goalrights, 
  goalrep, goalchange, goaldem, goalother,
  v2x_polyarchy, wbgdp2011est, wbgdppc2011est, 
  third_party_troops_iepo, third_party_police_iepo, 
  third_party_observers_iepo, third_party_totals_iepo,
  warring_parties, cumulative_battles, cumulative_deaths_inflicted, 
  cumulative_deaths_civilians, cumulative_battles, 
  cumulative_deaths_sustained, cumulative_capital_attacks, 
  capital_attacks, rebstrength
) %>% transform(
  type_violence_1 = tidyr::replace_na(type_violence_1, 0),
  type_violence_2 = tidyr::replace_na(type_violence_2, 0),
  type_violence_3 = tidyr::replace_na(type_violence_3, 0),
  warring_parties = tidyr::replace_na(warring_parties, 0)
)

## Subset data
all_movements <- distinct(
  all_movements, 
  actorid, range, year, date, group,
  transitivity, transitivity_local,
  degree_centralization, density,
  degree_distribution, loops, authority_score, hub_score,
  degree_centralization_out, edges, 
  .keep_all = T
) %>% dplyr::select(
  c(
    actorid, range, year, date, group,
    transitivity, transitivity_local,
    degree_centralization, density,
    degree_distribution, loops, authority_score, hub_score,
    degree_centralization_out, edges
  )
) %>% left_join(
  all_movements_merge,
  by = c(
    "actorid", "range", "year", "date"
  )
) 

## Identify the number of groups that launch an attack in a month
active_groups <- filter(
  all_movements,
  battles != 0
) %>% distinct(
  actorid, date, gwno
) %>% mutate(
  n = 1
) %>% plyr::ddply(
  .(date, gwno),
  summarize,
  n_groups = sum(n)
)

all_movements <- left_join(
  all_movements, 
  active_groups,
  by = c(
    "gwno", "date"
  ),
  multiple = "all"
) %>% mutate(
  n_groups = tidyr::replace_na(n_groups, 0)
)

all_movements$multi_party_civil_war <- ifelse(all_movements$n_groups > 1, 1, 0)
all_movements$no_new_battle         <- ifelse(all_movements$n_groups == 0, 1, 0)

table(all_movements$multi_party_civil_war, all_movements$no_new_battle)

## Create a lagged dv
all_movements_lagged <- mutate(
  all_movements,
  range = range + 1
) %>% dplyr::select(
  transitivity,
  density,
  degree_centralization,
  degree_centralization_out, 
  actorid, 
  range,
  transitivity_local
) %>% dplyr::rename(
  transitivity_lag = transitivity,
  density_lag = density,
  degree_centralization_lag = degree_centralization,
  transitivity_local_lag = transitivity_local,
  degree_centralization_out_lag = degree_centralization_out
) 


## Log overdispersed data
all_movements$areainsquarekilometers <- log(all_movements$areainsquarekilometers)
all_movements$milper                 <- log(all_movements$milper + 1)
all_movements$n_groups               <- log(all_movements$n_groups + 1)
all_movements$cumulative_battles     <- log(all_movements$cumulative_battles)
all_movements$actorid                <- as.character(all_movements$actorid)
all_movements$gwno                   <- as.character(all_movements$gwno)

all_movements$goal_reg_change <- all_movements$goalchange + all_movements$goaldem 
all_movements$goal_reg_change[all_movements$goal_reg_change > 1] <- 1
all_movements$goal_indep <- all_movements$goalauto + all_movements$goalindep
all_movements$goal_indep[all_movements$goal_indep > 1] <- 1
all_movements$goal_reg_change <- ifelse(
  all_movements$goal_reg_change == 1 & 
    all_movements$goal_indep == 1, 
  0, all_movements$goal_reg_change
)

## Load in other data
rebel_state_violence <- readRDS("data_for_analysis/all_movements_type_of_violence_1.rds")
rebel_civil_violence <- readRDS("data_for_analysis/all_movements_type_of_violence_3.rds")

rebel_state_violence <- dplyr::select(
  rebel_state_violence, 
  actorid, date, range, 
  battles,
  transitivity, 
  transitivity_local, 
  density, 
  degree_centralization, 
  authority_score, hub_score,
  degree_centralization_out
) %>% dplyr::rename(
  state_range                           = range,  
  authority_score_rebel_state           = authority_score,
  hub_score_rebel_state                 = hub_score,
  transitivity_rebel_state              = transitivity,  
  transitivity_local_rebel_state        = transitivity_local,  
  density_rebel_state                   = density,  
  degree_centralization_rebel_state     = degree_centralization,  
  degree_centralization_out_rebel_state = degree_centralization_out,
  battles_rebel_state                   = battles
  ) %>% distinct(
  ) %>% mutate(
    actorid = as.character(actorid)
  )

rebel_civil_violence <- dplyr::select(
  rebel_civil_violence, 
  actorid, date, range, 
  battles,
  transitivity, 
  transitivity_local, 
  density, 
  degree_centralization, 
  authority_score, hub_score,
  degree_centralization_out
) %>% dplyr::rename(
  civil_range                           = range,  
  transitivity_rebel_civil              = transitivity,  
  transitivity_local_rebel_civil        = transitivity_local,  
  authority_score_rebel_civil           = authority_score,  
  hub_score_rebel_civil                 = hub_score,  
  density_rebel_civil                   = density,  
  degree_centralization_rebel_civil     = degree_centralization,  
  degree_centralization_out_rebel_civil = degree_centralization_out,
  battles_rebel_civil = battles
) %>% distinct(
) %>% mutate(
  actorid = as.character(actorid)
)

movement_breakdown <- left_join(
  all_movements, 
  rebel_state_violence
) %>% left_join(
  rebel_civil_violence
)

colnames(movement_breakdown)

movement_breakdown <- arrange(
  movement_breakdown, 
  actorid, date, range
) 

movement_breakdown <- filter(
  movement_breakdown, 
  actorid %in% c(rebel_state_violence$actorid, rebel_civil_violence$actorid),
  !is.na(goal_indep),
  !is.na(rebstrength)
)

unique_actors <- unique(movement_breakdown$actorid)

fix_missing <- list()
for (i in 1:length(unique_actors))
{
  temp_group <- filter(
    movement_breakdown, 
    actorid == unique_actors[i]
  ) %>% arrange(
    date
  ) %>% mutate(
    lagged_transitivity = NA,
    lagged_transitivity_state = NA,
    lagged_transitivity_civil = NA,
    lagged_transitivity_local_state = NA,
    lagged_transitivity_local_civil = NA,
    lagged_transitivity_local = NA
  )
  
  for (z in 1:nrow(temp_group))
  {
    if (z == 1)
    {
      temp_group$transitivity[z][is.na(temp_group$transitivity[z])] <- 0
      temp_group$transitivity_local[z][is.na(temp_group$transitivity_local[z])] <- 0
      temp_group$density[z][is.na(temp_group$density[z])] <- 0
      temp_group$degree_centralization[z][is.na(temp_group$degree_centralization[z])] <- 0
      temp_group$degree_centralization_out[z][is.na(temp_group$degree_centralization_out[z])] <- 0
      temp_group$hub_score[z][is.na(temp_group$hub_score[z])] <- 0
      temp_group$authority_score[z][is.na(temp_group$authority_score[z])] <- 0
      temp_group$battles[z][is.na(temp_group$battles[z])] <- 0 
      temp_group$state_range[z][is.na(temp_group$state_range[z])] <- 0 
      temp_group$civil_range[z][is.na(temp_group$civil_range[z])] <- 0 
      
      temp_group$transitivity_rebel_state[z][is.na(temp_group$transitivity_rebel_state[z])] <- 0
      temp_group$transitivity_local_rebel_state[z][is.na(temp_group$transitivity_local_rebel_state[z])] <- 0
      temp_group$density_rebel_state[z][is.na(temp_group$density_rebel_state[z])] <- 0
      temp_group$degree_centralization_rebel_state[z][is.na(temp_group$degree_centralization_rebel_state[z])] <- 0
      temp_group$degree_centralization_out_rebel_state[z][is.na(temp_group$degree_centralization_out_rebel_state[z])] <- 0
      temp_group$hub_score_rebel_state[z][is.na(temp_group$hub_score_rebel_state[z])] <- 0
      temp_group$authority_score_rebel_state[z][is.na(temp_group$authority_score_rebel_state[z])] <- 0
      
      temp_group$battles_rebel_state[z][is.na(temp_group$battles_rebel_state[z])] <- 0  
      
      temp_group$transitivity_rebel_civil[z][is.na(temp_group$transitivity_rebel_civil[z])] <- 0
      temp_group$transitivity_local_rebel_civil[z][is.na(temp_group$transitivity_local_rebel_civil[z])] <- 0
      temp_group$density_rebel_civil[z][is.na(temp_group$density_rebel_civil[z])] <- 0
      temp_group$degree_centralization_rebel_civil[z][is.na(temp_group$degree_centralization_rebel_civil[z])] <- 0
      temp_group$degree_centralization_out_rebel_civil[z][is.na(temp_group$degree_centralization_out_rebel_civil[z])] <- 0
      temp_group$battles_rebel_civil[z][is.na(temp_group$battles_rebel_civil[z])] <- 0
      temp_group$hub_score_rebel_civil[z][is.na(temp_group$hub_score_rebel_civil[z])] <- 0
      temp_group$authority_score_rebel_civil[z][is.na(temp_group$authority_score_rebel_civil[z])] <- 0
      
    } else {
      temp_group$transitivity[z][is.na(temp_group$transitivity[z])] <- temp_group$transitivity[z - 1]
      temp_group$transitivity_local[z][is.na(temp_group$transitivity_local[z])] <- temp_group$transitivity_local[z - 1]
      temp_group$density[z][is.na(temp_group$density[z])] <- temp_group$density[z - 1]
      temp_group$degree_centralization[z][is.na(temp_group$degree_centralization[z])] <- temp_group$degree_centralization[z - 1]
      temp_group$degree_centralization_out[z][is.na(temp_group$degree_centralization_out[z])] <- temp_group$degree_centralization_out[z - 1]
      temp_group$battles[z][is.na(temp_group$battles[z])] <- 0
      temp_group$hub_score[z][is.na(temp_group$hub_score[z])] <- temp_group$hub_score[z - 1]
      temp_group$authority_score[z][is.na(temp_group$authority_score[z])] <- temp_group$authority_score[z - 1]
      
      temp_group$transitivity_rebel_state[z][is.na(temp_group$transitivity_rebel_state[z])] <- temp_group$transitivity_rebel_state[z - 1]
      temp_group$transitivity_local_rebel_state[z][is.na(temp_group$transitivity_local_rebel_state[z])] <- temp_group$transitivity_local_rebel_state[z - 1]
      temp_group$density_rebel_state[z][is.na(temp_group$density_rebel_state[z])] <- temp_group$density_rebel_state[z -1]
      temp_group$degree_centralization_rebel_state[z][is.na(temp_group$degree_centralization_rebel_state[z])] <- temp_group$degree_centralization_rebel_state[z - 1]
      temp_group$degree_centralization_out_rebel_state[z][is.na(temp_group$degree_centralization_out_rebel_state[z])] <- temp_group$degree_centralization_out_rebel_state[z -1]
      temp_group$battles_rebel_state[z][is.na(temp_group$battles_rebel_state[z])] <- 0  
      temp_group$hub_score_rebel_state[z][is.na(temp_group$hub_score_rebel_state[z])] <- temp_group$hub_score_rebel_state[z - 1]
      temp_group$authority_score_rebel_state[z][is.na(temp_group$authority_score_rebel_state[z])] <- temp_group$authority_score_rebel_state[z - 1]
      
      
      temp_group$state_range[z][is.na(temp_group$state_range[z])] <- temp_group$state_range[z - 1]
      temp_group$civil_range[z][is.na(temp_group$civil_range[z])] <- temp_group$civil_range[z - 1]
      
      temp_group$lagged_transitivity[z][is.na(temp_group$lagged_transitivity[z])] <- temp_group$transitivity[z - 1]
      temp_group$lagged_transitivity_state[z][is.na(temp_group$lagged_transitivity_state[z])] <- temp_group$transitivity_rebel_state[z - 1]
      temp_group$lagged_transitivity_civil[z][is.na(temp_group$lagged_transitivity_civil[z])] <- temp_group$transitivity_rebel_civil[z - 1]
      
      temp_group$lagged_transitivity_local[z][is.na(temp_group$lagged_transitivity_local[z])] <- temp_group$transitivity_local[z - 1]
      temp_group$lagged_transitivity_local_state[z][is.na(temp_group$lagged_transitivity_local_state[z])] <- temp_group$transitivity_local_rebel_state[z - 1]
      temp_group$lagged_transitivity_local_civil[z][is.na(temp_group$lagged_transitivity_local_civil[z])] <- temp_group$transitivity_local_rebel_civil[z - 1]
      
      
      temp_group$hub_score_rebel_civil[z][is.na(temp_group$hub_score_rebel_civil[z])] <- temp_group$hub_score_rebel_civil[z - 1]
      temp_group$authority_score_rebel_civil[z][is.na(temp_group$authority_score_rebel_civil[z])] <- temp_group$authority_score_rebel_civil[z - 1]
      
      temp_group$transitivity_rebel_civil[z][is.na(temp_group$transitivity_rebel_civil[z])] <- temp_group$transitivity_rebel_civil[z - 1]
      temp_group$transitivity_local_rebel_civil[z][is.na(temp_group$transitivity_local_rebel_civil[z])] <- temp_group$transitivity_local_rebel_civil[z - 1]
      temp_group$density_rebel_civil[z][is.na(temp_group$density_rebel_civil[z])] <- temp_group$density_rebel_civil[z - 1]
      temp_group$degree_centralization_rebel_civil[z][is.na(temp_group$degree_centralization_rebel_civil[z])] <- temp_group$degree_centralization_rebel_civil[z - 1]
      temp_group$degree_centralization_out_rebel_civil[z][is.na(temp_group$degree_centralization_out_rebel_civil[z])] <- temp_group$degree_centralization_out_rebel_civil[z - 1]
      temp_group$battles_rebel_civil[z][is.na(temp_group$battles_rebel_civil[z])] <- 0
    }
  }
  fix_missing[[i]] <- temp_group
}

movement_breakdown <- do.call(bind_rows, fix_missing)

movement_breakdown <- arrange(
  movement_breakdown, 
  actorid, range
) %>% group_by(
  actorid
) %>% mutate(
  cumulative_battles_rebel_civil = log(cumsum(battles_rebel_civil) + 1),
  cumulative_battles_rebel_state = log(cumsum(battles_rebel_state) + 1),
  rebstrength = rebstrength - 3
) %>% ungroup(.) %>% filter(
  goal_indep + goal_reg_change > 0
)

named_actors <- distinct(
  all_movements,
  actorid, group
)

movement_breakdown <- left_join(
  movement_breakdown, 
  named_actors
)

extract.re <- function(model,
                       include.deviance = TRUE,
                       include.nobs = TRUE,
                       include.loglik = TRUE,
                           ...) {
  require(lme4)
  s <- summary(model)
  coefficient.names <- rownames(s$coefficients)
  coefficient.names[coefficient.names == "goal_indep"] <- "Secessionist"
  coefficient.names[coefficient.names == "goal_reg_change"] <- "Revolutionary"
  coefficient.names[coefficient.names == "rebstrength"] <- "Rebel strength"
  coefficient.names[coefficient.names == "n_groups"] <- "Count of rebel groups$^1$"
  coefficient.names[coefficient.names == "areainsquarekilometers"] <- "Square kilometers$^2$"
  coefficient.names[coefficient.names == "milper"] <- "Military personnel$^1$"
  coefficient.names[grepl("cumulative", coefficient.names)] <- "Cumulative battles"
  coefficient.names[grepl("goal_reg_change:", coefficient.names)] <- "Revolutionary $\\times$ Strength"
  coefficient.names[grepl("no_new_battle", coefficient.names)] <- "No battles"
  coefficient.names[grepl("intercept", coefficient.names, ignore.case = T)] <- "Constant"
  
  co   <- s$coefficients[, 1]
  se   <- s$coefficients[, 2]
  pval <- 2 * pt(q = abs(s$coefficients[, 3]), s$devcomp$dims[4], lower.tail = FALSE)
  
  
  gof <- numeric()
  gof.names <- character()
  gof.decimal <- logical()
  
  if (include.deviance == TRUE) {
    gof <- c(gof, REMLcrit(model))
    gof.names <- c(gof.names, "Deviance")
    gof.decimal <- c(gof.decimal, FALSE)
  }
  if (include.nobs == TRUE) {
    n <- s$devcomp$dims[1]
    gof <- c(gof, n)
    gof.names <- c(gof.names, "Num. obs.")
    gof.decimal <- c(gof.decimal, FALSE)
  }
  
  if (include.loglik == TRUE) {
    gof <- c(gof, as.numeric(logLik(model)))
    gof.names <- c(gof.names, "Log likelihood")
    gof.decimal <- c(gof.decimal, FALSE)
  }
  
  
  tr <- createTexreg(
    coef.names = coefficient.names[!grepl("poly|lagged", coefficient.names)],
    coef = co[!grepl("poly|lagged", coefficient.names)],
    se = se[!grepl("poly|lagged", coefficient.names)],
    pvalues = pval[!grepl("poly|lagged", coefficient.names)],
    gof.names = gof.names,
    gof = gof,
    gof.decimal = gof.decimal
  )
  return(tr)
}

summarize_data <- data.frame(
  variable    = NA, 
  obs         = NA,
  min         = NA, 
  first_quart = NA, 
  median      = NA, 
  mean        = NA, 
  third_quart = NA,
  max         = NA
)

variables_to_loop <- c("transitivity", "transitivity_rebel_civil", "transitivity_rebel_state", "goal_reg_change", "rebstrength", "n_groups", "milper", "areainsquarekilometers", "no_new_battle")

for (i in 1:length(variables_to_loop))
{
  movement_breakdown <- data.frame(movement_breakdown)
  temp_data <- data.frame(
    variable    = variables_to_loop[i], 
    obs         = sum(!is.na(movement_breakdown[,variables_to_loop[i]])),
    min         = round(min(as.vector(movement_breakdown[,variables_to_loop[i]]), na.rm = T), 2), 
    first_quart = round(quantile(as.vector(movement_breakdown[,variables_to_loop[i]]) , 0.25, na.rm = T), 2), 
    median      = round(median(as.vector(movement_breakdown[,variables_to_loop[i]]), na.rm = T), 2), 
    mean        = round(mean(as.vector(movement_breakdown[,variables_to_loop[i]]), na.rm = T), 2), 
    third_quart = round(quantile(as.vector(movement_breakdown[,variables_to_loop[i]]), 0.75, na.rm = T), 2),
    max         = round(max(as.vector(movement_breakdown[,variables_to_loop[i]]), na.rm = T), 2)
  )
  
  summarize_data <- bind_rows(
    summarize_data,
    temp_data
  )
}

summarize_data <- subset(summarize_data, !is.na(variable))
summarize_data$variable <- c("Transitivity for all violence", 
                             "Transitivity for civilian violence", 
                             "Transitivity for state violence", 
                             "Revolutionary group", 
                             "Rebel strength", 
                             "Log count of rebel groups", 
                             "Log count of military personnel", 
                             "Log of state area in km", 
                             "No battles")
rownames(summarize_data) <- NULL

summarize_data[,2] <- paste0("&$", summarize_data[,2], "$")
summarize_data[,3] <- paste0("&$", sprintf("%.2f", summarize_data[,3]), "$")
summarize_data[,4] <- paste0("&$", sprintf("%.2f", summarize_data[,4]), "$")
summarize_data[,5] <- paste0("&$", sprintf("%.2f", summarize_data[,5]), "$")
summarize_data[,6] <- paste0("&$", sprintf("%.2f", summarize_data[,6]), "$")
summarize_data[,7] <- paste0("&$", sprintf("%.2f", summarize_data[,7]), "$")
summarize_data[,8] <- paste0("&$", sprintf("%.2f", summarize_data[,8]), "$\\\\")
write.table(summarize_data, file = "models/summarize_data.txt", row.names = F, sep="\t", quote = FALSE)

length(unique(movement_breakdown$actorid))
length(unique(movement_breakdown$gwno))
length(unique(movement_breakdown$year))
round(prop.table(table(movement_breakdown$goal_reg_change)), 2)
summary(movement_breakdown$n_groups)

rev_civil <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|gwno) + (1|actorid) + (1|year) + lagged_transitivity_civil, data = subset(movement_breakdown, goal_reg_change == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
rev_state <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|gwno) + (1|actorid) + (1|year) + lagged_transitivity_state, data = subset(movement_breakdown, goal_reg_change == 1),control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_civil <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|gwno) + (1|actorid) + (1|year) + lagged_transitivity_civil, data = subset(movement_breakdown, goal_indep == 1),control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_state <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|gwno) + (1|actorid) + (1|year) + lagged_transitivity_state, data = subset(movement_breakdown, goal_indep == 1),control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))

rev_civil_no_lag <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|gwno) + (1|actorid) + (1|year), data = subset(movement_breakdown, goal_reg_change == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
rev_state_no_lag <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|gwno) + (1|actorid) + (1|year), data = subset(movement_breakdown, goal_reg_change == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_civil_no_lag <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|gwno) + (1|actorid) + (1|year), data = subset(movement_breakdown, goal_indep == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_state_no_lag <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|gwno) + (1|actorid) + (1|year), data = subset(movement_breakdown, goal_indep == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))


texreg_rev_civil <- extract.re(rev_civil)
texreg_rev_state <- extract.re(rev_state)
texreg_ind_civil <- extract.re(ind_civil)
texreg_ind_state <- extract.re(ind_state)



table_3 <- texreg(
  list(
    texreg_rev_civil, 
    texreg_rev_state, 
    texreg_ind_civil,
    texreg_ind_state
  ), stars = 0.05, reorder.coef = c(2, 3, 4, 6, 5, 1)
)

write.table(table_3, file = "models/table_3.txt", row.names = F)

texreg_rev_civil_no_lag <- extract.re(rev_civil_no_lag)
texreg_rev_state_no_lag <- extract.re(rev_state_no_lag)
texreg_ind_civil_no_lag <- extract.re(ind_civil_no_lag)
texreg_ind_state_no_lag <- extract.re(ind_state_no_lag)


table_no_lag <- texreg(
  list(
    texreg_rev_civil_no_lag, 
    texreg_rev_state_no_lag, 
    texreg_ind_civil_no_lag,
    texreg_ind_state_no_lag
  ), stars = 0.05, reorder.coef = c(2, 3, 4, 6, 5, 1)
)

write.table(table_no_lag, file = "models/si_heter_table_no_lag.txt", row.names = F)

rev_civil_local  <- lme4::lmer(transitivity_local_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|gwno) + (1|actorid) + (1|year) +  lagged_transitivity_local_civil, data = subset(movement_breakdown, goal_reg_change == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
rev_state_local  <- lme4::lmer(transitivity_local_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|gwno) + (1|actorid) + (1|year) +  lagged_transitivity_local_state, data = subset(movement_breakdown, goal_reg_change == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_civil_local  <- lme4::lmer(transitivity_local_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|gwno) + (1|actorid) + (1|year) +  lagged_transitivity_local_civil, data = subset(movement_breakdown, goal_indep == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_state_local  <- lme4::lmer(transitivity_local_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|gwno) + (1|actorid) + (1|year) +  lagged_transitivity_local_state, data = subset(movement_breakdown, goal_indep == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))

goal_local          <- lme4::lmer(transitivity_local ~ goal_reg_change + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year)+ lagged_transitivity_local, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
strength_local      <- lme4::lmer(transitivity_local ~ rebstrength + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity_local, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
n_groups_local      <- lme4::lmer(transitivity_local ~ n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity_local, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
reduced_model_local <- lme4::lmer(transitivity_local ~ goal_reg_change + rebstrength + n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity_local, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
full_model_local    <- lme4::lmer(transitivity_local ~ goal_reg_change + rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity_local, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))


goal                <- lme4::lmer(transitivity ~ goal_reg_change + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year)+ lagged_transitivity, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
strength            <- lme4::lmer(transitivity ~ rebstrength + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
n_groups            <- lme4::lmer(transitivity ~ n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
reduced_model       <- lme4::lmer(transitivity ~ goal_reg_change + rebstrength + n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
full_model          <- lme4::lmer(transitivity ~ goal_reg_change + rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year) + lagged_transitivity, data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))

goal_no_lag                <- lme4::lmer(transitivity ~ goal_reg_change + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year), data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
strength_no_lag            <- lme4::lmer(transitivity ~ rebstrength + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year), data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
n_groups_no_lag            <- lme4::lmer(transitivity ~ n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year), data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
reduced_model_no_lag       <- lme4::lmer(transitivity ~ goal_reg_change + rebstrength + n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year), data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
full_model_no_lag          <- lme4::lmer(transitivity ~ goal_reg_change + rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid)+ (1|year), data = movement_breakdown, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))


texreg_goal     <- extract.re(goal)
texreg_strength <- extract.re(strength)
texreg_n_group  <- extract.re(n_groups)
texreg_reduced  <- extract.re(reduced_model)
texreg_full     <- extract.re(full_model)

table_2 <- texreg(
  list(
    texreg_goal, 
    texreg_strength, 
    texreg_n_group,
    texreg_reduced, 
    texreg_full
  ), stars = 0.05, reorder.coef = c(2, 3, 4, 5, 7, 6, 1)
)

write.table(table_2, file = "models/table_2.txt", row.names = F)

texreg_goal_no_lag     <- extract.re(goal_no_lag)
texreg_strength_no_lag <- extract.re(strength_no_lag)
texreg_n_group_no_lag  <- extract.re(n_groups_no_lag)
texreg_reduced_no_lag  <- extract.re(reduced_model_no_lag)
texreg_full_no_lag     <- extract.re(full_model_no_lag)

table_no_lag <- texreg(
  list(
    texreg_goal_no_lag, 
    texreg_strength_no_lag, 
    texreg_n_group_no_lag,
    texreg_reduced_no_lag, 
    texreg_full_no_lag
  ), stars = 0.05, reorder.coef = c(2, 3, 4, 5, 7, 6, 1)
)

write.table(table_no_lag, file = "models/si_main_table_no_lag.txt", row.names = F)

texreg_goal_local     <- extract.re(goal_local)
texreg_strength_local <- extract.re(strength_local)
texreg_n_group_local  <- extract.re(n_groups_local)
texreg_reduced_local  <- extract.re(reduced_model_local)
texreg_full_local     <- extract.re(full_model_local)


table_local <- texreg(
  list(
    texreg_goal_local, 
    texreg_strength_local, 
    texreg_n_group_local,
    texreg_reduced_local, 
    texreg_full_local
  ), stars = 0.05, reorder.coef = c(2, 3, 4, 5, 6, 7, 1)
)

write.table(table_local, file = "models/si_main_table_local.txt", row.names = F)


texreg_rev_civil_local <- extract.re(rev_civil_local)
texreg_rev_state_local <- extract.re(rev_state_local)
texreg_ind_civil_local <- extract.re(ind_civil_local)
texreg_ind_state_local <- extract.re(ind_state_local)


table_local_dv <- texreg(
  list(
    texreg_rev_civil_local, 
    texreg_rev_state_local, 
    texreg_ind_civil_local,
    texreg_ind_state_local
  ), stars = 0.05, reorder.coef = c(2, 3, 4, 5, 6, 1)
)

write.table(table_local_dv, file = "models/table_local_dv_full.txt", row.names = F)

saveRDS(movement_breakdown, file = "data_for_analysis/data_for_analysis.rds")


drop_groups <- c(1, 5, 10, 25, 50)
pseudo_jackknife <- list()
set.seed(1)
for (z in drop_groups)
{
  drop_groups_num <- list()
  cat(paste0("\rStarting group drop ", z, "...     \n"))
  for (i in 1:200)
  {
    cat(paste0("\r\tPct done: ", i/200 * 100, "%.     "))
    suppressMessages({
      suppressWarnings({
        random_groups_to_drop <- sample(movement_breakdown$actorid, z)
        movement_breakdown_temp <- subset(
          movement_breakdown,
          !(actorid %in% random_groups_to_drop)
          )
        sim_rev_civil  <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_civil, data = subset(movement_breakdown_temp, goal_reg_change == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
        sim_rev_state  <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_state, data = subset(movement_breakdown_temp, goal_reg_change == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
        sim_ind_civil  <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_civil, data = subset(movement_breakdown_temp, goal_indep == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
        sim_ind_state  <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_state, data = subset(movement_breakdown_temp, goal_indep == 1), control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
        sim_full_model <- lme4::lmer(transitivity ~ goal_reg_change + rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|gwno) + (1|actorid) + lagged_transitivity, data = movement_breakdown_temp, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
        drop_groups_num[[i]] <- data.frame(
          groups_dropped = z,
          model = c(
            rep("Revolutionary-Civilian", 2),
            rep("Revolutionary-State", 2),
            rep("Secessionist-Civilian", 2),
            rep("Secessionist-State", 2),
            rep("Both-All violence", 3)
            ),
          var.name =  c(rep(c("Rebel strength", "Groups"), 4), c("Goals", "Rebel strength", "Groups")),
          coef.est = c(
            fixef(sim_rev_civil)[2:3],
            fixef(sim_rev_state)[2:3],
            fixef(sim_ind_civil)[2:3],
            fixef(sim_ind_state)[2:3],
            fixef(sim_full_model)[2:4]
            ),
          se = c(
            summary(sim_rev_civil)$coefficients[2:3,2],
            summary(sim_rev_state)$coefficients[2:3,2],
            summary(sim_ind_civil)$coefficients[2:3,2],
            summary(sim_ind_state)$coefficients[2:3,2],
            summary(sim_full_model)$coefficients[2:4,2]
            ),
          sim = i
          )
      })})
  }  
  pseudo_jackknife[[length(pseudo_jackknife) + 1]] <- do.call(bind_rows, drop_groups_num)
}

pseudo_jackknife_results <- do.call(bind_rows, pseudo_jackknife)
saveRDS(pseudo_jackknife_results, file = "models/pseudo_jackknife_results.rds")
pseudo_jackknife_results <- readRDS("models/pseudo_jackknife_results.rds")

pseudo_jackknife_results$groups_dropped <- paste0("Groups dropped: ", pseudo_jackknife_results$groups_dropped)
pseudo_jackknife_results$groups_dropped <- factor(
  pseudo_jackknife_results$groups_dropped, 
  levels = c(
    "Groups dropped: 1",
    "Groups dropped: 5",
    "Groups dropped: 10",
    "Groups dropped: 25",
    "Groups dropped: 50"
  )
)

pseudo_jackknife_results_overall <- mutate( 
  pseudo_jackknife_results, 
  lb = coef.est - 1.96 * se,
  ub = coef.est + 1.96 * se,
  consistent = NA, 
  consistent = ifelse(model == "Both-All violence" & ub < 0,"Consistent", consistent),
  consistent = ifelse(model == "Both-All violence" & ub >= 0,"Not\nconsistent", consistent)
) %>% filter( 
  model == "Both-All violence"
) %>% plyr::ddply(
  .(groups_dropped, var.name),
  summarize,
  negative = sum(coef.est < 0),
  consistent = sum(consistent == "Consistent")
) %>% mutate(
  positive = 200 - negative,
  not_consistent = 200 - consistent
) %>% reshape2::melt(
  id = c(
    "groups_dropped", "var.name"
    )
) %>% mutate(
  type = NA,
  type = ifelse(variable == "not_consistent", "Not statistically\nsignficant", type),
  type = ifelse(variable == "consistent", "Statistically\nsignficant and\nnegative", type),
  type = ifelse(variable == "negative", "Negative\ncoefficient", type),
  type = ifelse(variable == "positive", "Positive\ncoefficient", type),
  type = factor(
    type,
    levels = c(
      "Statistically\nsignficant and\nnegative",
      "Not statistically\nsignficant",
      "Negative\ncoefficient",
      "Positive\ncoefficient"
    )
  ),
  facet_lab = "Statistical singificance",
  facet_lab = ifelse(grepl("Pos|Neg", type), "Positive-Negative", facet_lab),
  var.name = gsub(" ", "\n", var.name)
)



ggplot(pseudo_jackknife_results_overall, aes(y = value, x = reorder(var.name, value), fill = type)) + 
  geom_col() + 
  facet_grid(facet_lab~groups_dropped) + 
  theme_bw() + 
  labs(x = "Coefficient estimate", y = "Simulation results") +
  theme(legend.position = "bottom",
        legend.title = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 12),
        strip.text = element_text(size = 12),
        legend.text = element_text(size = 10)) + 
  scale_fill_brewer(palette = "Dark2") +
  guides(fill=guide_legend(nrow=2,byrow=TRUE))


ggsave("images/simulation_pseudo_jackknife.png", units = "in", width = 11, height = 8)

movement_breakdown$multi_party <- ifelse(movement_breakdown$n_groups > log(2), "Multiple rebel groups", "One rebel group")
movement_breakdown$goal        <- NA
movement_breakdown$goal        <- ifelse(movement_breakdown$goal_indep == 1, "Secessionist", movement_breakdown$goal)
movement_breakdown$goal        <- ifelse(movement_breakdown$goal_reg_change == 1, "Revolutionary", movement_breakdown$goal)


movement_breakdown_plot <- group_by(
  movement_breakdown, 
  actorid
) %>% mutate(
  max_civ   = max(transitivity_rebel_civil),
  max_state = max(transitivity_rebel_state),
  max_trans = max(transitivity),
  max_range = max(range)
) %>% ungroup() %>% mutate(
  group = ifelse(max_range > 24, group, NA),
  group = ifelse(range == max_range, group, NA)
) %>% filter(
  goal_reg_change + goal_indep > 0
)


movement_breakdown_plot$group[nchar(movement_breakdown_plot$group) > 10] <- NA

movement_breakdown_plot_fac <- dplyr::select(
  movement_breakdown_plot,
  c(
    range, transitivity, transitivity_rebel_civil, transitivity_rebel_state, goal, rebstrength, multi_party, group
  )
) %>% reshape2::melt(
  id = c("goal", "rebstrength", "multi_party", "group", "range")
) %>% mutate(
  variable = as.character(variable),
  variable = ifelse(variable == "transitivity", "Clustering of all violence", variable),
  variable = ifelse(variable == "transitivity_rebel_state", "Clustering of rebel-state violence", variable),
  variable = ifelse(variable == "transitivity_rebel_civil", "Clustering of rebel-civilian violence", variable),
  rebstrength = factor(round(rebstrength),
    levels = -2:2,
    labels = c(
      "Much\nweaker",
      "Weaker",
      "Parity",
      "Stronger", 
      "Much\nstronger"
    )
  )
)

unique_groups <- unique(movement_breakdown_plot_fac$group)
unique_groups <- unique_groups[!is.na(unique_groups)]
set.seed(12345)
for (i in 1:length(unique_groups))
{
  rows_sample <- which(movement_breakdown_plot_fac$group == unique_groups[i])
  rows_sample <- sample(rows_sample, length(rows_sample) - 1)
  movement_breakdown_plot_fac$group[rows_sample] <- NA
}

transitivity <- ggplot(movement_breakdown_plot_fac, aes(x = range, y = value, col = goal, shape = rebstrength, label = group)) + 
  geom_point(alpha = I(1/8), size = 2) + 
  facet_grid(multi_party~variable) + 
  scale_colour_brewer(palette = "Dark2") + 
  theme_bw() + 
  labs(x = "Months of conflict", y = "Transitivity of rebel strategic movements", col = "Rebel\ngoal", shape = "Relative\nstrength") + 
  theme(legend.position = "bottom",
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        strip.text = element_text(size = 14),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 13)) + 
  geom_label_repel(show.legend = FALSE, size = 4) + 
  guides(colour = guide_legend(override.aes = list(alpha = 1, size = 4)),
         shape = guide_legend(override.aes = list(alpha = 1, size = 4)))


ggsave("images/transitivity_breakdown.png", transitivity, units = "in", width = 12, height = 8)


pred_data <- data.frame(
  rebstrength = c(rep(-2, 100), rep(-1, 100), rep(0, 100), rep(1, 100), rep(2, 100)),
  n_groups = rep(exp(seq(min(movement_breakdown$n_groups), max(movement_breakdown$n_groups), length.out = 100)), 5) - 1,
  milper = mean(movement_breakdown$milper, na.rm = T),
  no_new_battle = mean(movement_breakdown$no_new_battle, na.rm = T),
  areainsquarekilometers = mean(movement_breakdown$areainsquarekilometers, na.rm = T),
  cumulative_battles_rebel_civil = mean(movement_breakdown$cumulative_battles_rebel_civil, na.rm = T),
  cumulative_battles_rebel_state = mean(movement_breakdown$cumulative_battles_rebel_state, na.rm = T),
  state_range = mean(movement_breakdown$state_range, na.rm = T),
  civil_range = mean(movement_breakdown$civil_range, na.rm = T),
  gwno  = "704",
  year = 2000,
  actorid = 11111111111,
  lagged_transitivity_civil = mean(movement_breakdown$lagged_transitivity_civil, na.rm = T),
  lagged_transitivity_state = mean(movement_breakdown$lagged_transitivity_state, na.rm = T)
) 

set.seed(1)
pred_rev_civil <- predictInterval(rev_civil, newdata = pred_data,  n.sims = 10000)
pred_rev_state <- predictInterval(rev_state, newdata = pred_data,  n.sims = 10000)
pred_ind_civil <- predictInterval(ind_civil, newdata = pred_data,  n.sims = 10000)
pred_ind_state <- predictInterval(ind_state, newdata = pred_data,  n.sims = 10000)

pred_data$rev_civil_pred <- pred_rev_civil[,1]
pred_data$rev_civil_lb   <- pred_rev_civil[,3]
pred_data$rev_civil_ub   <- pred_rev_civil[,2]

pred_data$rev_state_pred <- pred_rev_state[,1]
pred_data$rev_state_lb   <- pred_rev_state[,3]
pred_data$rev_state_ub   <- pred_rev_state[,2]

pred_data$ind_civil_pred <- pred_ind_civil[,1]
pred_data$ind_civil_lb   <- pred_ind_civil[,3]
pred_data$ind_civil_ub   <- pred_ind_civil[,2]

pred_data$ind_state_pred <- pred_ind_state[,1]
pred_data$ind_state_lb   <- pred_ind_state[,3]
pred_data$ind_state_ub   <- pred_ind_state[,2]

plot_preds <- dplyr::select(
  pred_data, 
  c(
    n_groups, rebstrength,
    rev_civil_pred, rev_civil_lb, rev_civil_ub,
    rev_state_pred, rev_state_lb, rev_state_ub,
    ind_civil_pred, ind_civil_lb, ind_civil_ub,
    ind_state_pred, ind_state_lb, ind_state_ub
  )
) %>% reshape2::melt(
  id = c("n_groups", "rebstrength")
) %>% mutate(
  variable    = as.character(variable),
  rebstrength = as.character(rebstrength),
  rebstrength = ifelse(rebstrength == "-2", "Much weaker", rebstrength),
  rebstrength = ifelse(rebstrength == "2", "Much stronger", rebstrength),
  rebstrength = ifelse(rebstrength == "0", "Parity", rebstrength),
  rebstrength = ifelse(rebstrength == "-1", "Weaker", rebstrength),
  rebstrength = ifelse(rebstrength == "1", "Stronger", rebstrength),
  goal = NA, 
  goal = ifelse(grepl("rev", variable), "Revolutionary", "Secessionist"),
  target = NA,
  target = ifelse(grepl("civil", variable), "Civilian violence", "State violence"),
  type = NA, 
  type = ifelse(grepl("pred", variable), "fit", type),
  type = ifelse(grepl("lb", variable), "lb", type),
  type = ifelse(grepl("ub", variable), "ub", type)
)


plot_preds_fit <- filter(
  plot_preds, 
  type == "fit"
) %>% dplyr::select(
  -c(
    type, variable
  )
) %>% dplyr::rename(
  fit = value
)

plot_preds_lb <- filter(
  plot_preds, 
  type == "lb"
) %>% dplyr::select(
  -c(
    type, variable
  )
) %>% dplyr::rename(
  lb = value
)

plot_preds_ub <- filter(
  plot_preds, 
  type == "ub"
) %>% dplyr::select(
  -c(
    type, variable
  )
) %>% dplyr::rename(
  ub = value
)

plot_preds <- left_join(
  plot_preds_fit,
  plot_preds_lb,
  multiple = "all"
) %>% left_join(
  plot_preds_ub,
  multiple = "all"
) 

plot_preds$rebstrength <- factor(
  plot_preds$rebstrength, 
  levels = c(
    "Much weaker", 
    "Weaker", 
    "Parity",
    "Stronger",
    "Much stronger"
  )
)

rev_data <- ggplot(filter(plot_preds, rebstrength %in% c("Much weaker", "Much stronger"), goal == "Revolutionary"), aes(x = n_groups, y = fit, ymin = lb, ymax = ub, fill = rebstrength, col = rebstrength)) + 
  geom_line(size = 1.2) +
  geom_ribbon(alpha = I(5/10), size = 1.2, linetype = "dashed") +
  facet_grid(target~goal, scales = "free_y") + 
  theme_bw() + 
  theme(legend.position = "bottom",
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        strip.text = element_text(size = 14),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 13))+ 
  scale_fill_manual(values = c("#7570B3", "#E7298A")) +
  scale_color_manual(values = c("#7570B3", "#E7298A")) +
  labs(x = "Number of rebel groups", y = "Clustering of violence", fill = "Rebel strength", col = "Rebel strength") 

sec_data <- ggplot(filter(plot_preds, rebstrength %in% c("Much weaker", "Much stronger"), goal != "Revolutionary"), aes(x = n_groups, y = fit, ymin = lb, ymax = ub, fill = rebstrength, col = rebstrength)) + 
  geom_line(size = 1.2) +
  geom_ribbon(alpha = I(5/10), size = 1.2, linetype = "dashed") +
  facet_grid(target~goal, scales = "free_y") + 
  theme_bw() + 
  theme(legend.position = "bottom",
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        strip.text = element_text(size = 14),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 13))+ 
  scale_fill_manual(values = c("#7570B3", "#E7298A")) +
  scale_color_manual(values = c("#7570B3", "#E7298A")) +
  labs(x = "Number of rebel groups", y = "Clustering of violence", fill = "Rebel strength", col = "Rebel strength") 


plot_both <- cowplot::plot_grid(rev_data, sec_data, ncol = 2)

ggsave("images/predicted_clustering.png", plot_both, units = "in", width = 11, height = 6)

saveRDS(goal, file = "models/goal.rds")
saveRDS(strength, file = "models/strength.rds")
saveRDS(n_groups, file = "models/n_groups.rds")
saveRDS(reduced_model, file = "models/reduced_model.rds")
saveRDS(full_model_local, file = "models/full_model_local.rds")
saveRDS(full_model, file = "models/full_model.rds")
saveRDS(rev_civil_local, file = "models/rev_civil_local.rds")
saveRDS(rev_state_local, file = "models/rev_state_local.rds")
saveRDS(ind_civil_local, file = "models/ind_civil_local.rds")
saveRDS(ind_state_local, file = "models/ind_state_local.rds")
saveRDS(rev_civil, file = "models/rev_civil.rds")
saveRDS(rev_state, file = "models/rev_state.rds")
saveRDS(ind_civil, file = "models/ind_civil.rds")
saveRDS(ind_state, file = "models/ind_state.rds")

