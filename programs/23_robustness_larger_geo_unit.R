# -------------------------- #
#   Robustness check:        #
#   100 km geographic units #
# -------------------------- #
# Produces SI Tables 5-6 (models/table_larger_unit_main.txt, models/table_larger_unit.txt).
# Run after 18_analyze_data_civilian_vs_state_movement.R (packages loaded in master_file.r).

dir.create("models", recursive = T, showWarnings = F)


## Load in the data 
all_movements <- readRDS("data_for_analysis/all_movements_v2_larger_geo_unit.rds")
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
) |>  plyr::ddply(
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
) |> group_by(
  actorid
) |> mutate(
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
) |> dplyr::select(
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
) |> transform(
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
) |> dplyr::select(
  c(
    actorid, range, year, date, group,
    transitivity, transitivity_local,
    degree_centralization, density,
    degree_distribution, loops, authority_score, hub_score,
    degree_centralization_out, edges
  )
) |> left_join(
  all_movements_merge,
  by = c(
    "actorid", "range", "year", "date"
  )
) 

## Identify the number of groups that launch an attack in a month
active_groups <- filter(
  all_movements,
  battles != 0
) |> distinct(
  actorid, date, gwno
) |> mutate(
  n = 1
) |> plyr::ddply(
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
) |> mutate(
  n_groups = tidyr::replace_na(n_groups, 0)
)

all_movements$multi_party_civil_war <- ifelse(all_movements$n_groups > 1, 1, 0)
all_movements$no_new_battle         <- ifelse(all_movements$n_groups == 0, 1, 0)

table(all_movements$multi_party_civil_war, all_movements$no_new_battle)

## Create a lagged dv
all_movements_lagged <- mutate(
  all_movements,
  range = range + 1
) |> dplyr::select(
  transitivity,
  density,
  degree_centralization,
  degree_centralization_out, 
  actorid, 
  range,
  transitivity_local
) |> dplyr::rename(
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
rebel_state_violence <- readRDS("data_for_analysis/all_movements_type_of_violence_1_larger_geo_unit.rds")
rebel_civil_violence <- readRDS("data_for_analysis/all_movements_type_of_violence_3_larger_geo_unit.rds")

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
) |> dplyr::rename(
  state_range                           = range,  
  authority_score_rebel_state           = authority_score,
  hub_score_rebel_state                 = hub_score,
  transitivity_rebel_state              = transitivity,  
  transitivity_local_rebel_state        = transitivity_local,  
  density_rebel_state                   = density,  
  degree_centralization_rebel_state     = degree_centralization,  
  degree_centralization_out_rebel_state = degree_centralization_out,
  battles_rebel_state                   = battles
  ) |> distinct(
  ) |> mutate(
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
) |> dplyr::rename(
  civil_range                           = range,  
  transitivity_rebel_civil              = transitivity,  
  transitivity_local_rebel_civil        = transitivity_local,  
  authority_score_rebel_civil           = authority_score,  
  hub_score_rebel_civil                 = hub_score,  
  density_rebel_civil                   = density,  
  degree_centralization_rebel_civil     = degree_centralization,  
  degree_centralization_out_rebel_civil = degree_centralization_out,
  battles_rebel_civil = battles
) |> distinct(
) |> mutate(
  actorid = as.character(actorid)
)

movement_breakdown <- left_join(
  all_movements, 
  rebel_state_violence
) |> left_join(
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
) |> group_by(
  actorid
) |> mutate(
  cumulative_battles_rebel_civil = log(cumsum(battles_rebel_civil) + 1),
  cumulative_battles_rebel_state = log(cumsum(battles_rebel_state) + 1),
  rebstrength = rebstrength - 3
) %>% ungroup(.) |> filter(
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

rev_civil <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_civil, data = subset(movement_breakdown, goal_reg_change == 1),  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
rev_state <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_state, data = subset(movement_breakdown, goal_reg_change == 1),  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_civil <- lme4::lmer(transitivity_rebel_civil ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(civil_range, 2) + offset(cumulative_battles_rebel_civil) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_civil, data = subset(movement_breakdown, goal_indep == 1),  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
ind_state <- lme4::lmer(transitivity_rebel_state ~ rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(state_range, 2) + offset(cumulative_battles_rebel_state) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity_state, data = subset(movement_breakdown, goal_indep == 1),  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))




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

write.table(table_3, file = "models/table_larger_unit.txt", row.names = F)


goal                <- lme4::lmer(transitivity ~ goal_reg_change + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity, data = movement_breakdown,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
strength            <- lme4::lmer(transitivity ~ rebstrength + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity, data = movement_breakdown,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
n_groups            <- lme4::lmer(transitivity ~ n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity, data = movement_breakdown,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
reduced_model       <- lme4::lmer(transitivity ~ goal_reg_change + rebstrength + n_groups + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity, data = movement_breakdown,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
full_model          <- lme4::lmer(transitivity ~ goal_reg_change + rebstrength + n_groups + milper + no_new_battle + areainsquarekilometers + poly(year, 2) + poly(range, 2) + offset(cumulative_battles) + (1|year) + (1|gwno) + (1|actorid) + lagged_transitivity, data = movement_breakdown,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))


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

write.table(table_2, file = "models/table_larger_unit_main.txt", row.names = F)
