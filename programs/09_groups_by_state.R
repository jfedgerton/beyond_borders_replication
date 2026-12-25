
world.cities <-readRDS("data/world.cities.rds")
plotcities <- subset(world.cities, capital == 1)
plotcities <- bind_rows(
  plotcities,
  data.frame(
    name = "Juba", 
    country.etc = "South Sundan",
    pop = 525953,
    lat = 4.8594,
    long = 31.5713,
    capital = 1
  )
)
plotcities$xcoord <- round((plotcities$long + 0.25) * 2) / 2 - 0.25
plotcities$ycoord <- round((plotcities$lat + 0.25) * 2) / 2 - 0.25

## Format GED
load("data/GEDEvent_v21_1.RData")
load("data/ucdp-dyadic-221.RData")
drop_dyads <- filter(
  ucdp_dyadic_221, 
  type_of_conflict == 2
)


drop_ids <- unique(c(drop_dyads$side_a_id, drop_dyads$side_b_id))

GEDEvent_v21_1 <- filter(
  GEDEvent_v21_1, 
  !(dyad_dset_id %in% drop_dyads$dyad_id & !grepl("civilian", conflict_name, ignore.case = T))
)


GEDEvent_v21_1$xcoord <- round((GEDEvent_v21_1$longitude + 0.25) * 2) / 2 - 0.25
GEDEvent_v21_1$ycoord <- round((GEDEvent_v21_1$latitude + 0.25) * 2) / 2 - 0.25
GEDEvent_v21_1 <- dplyr::select(
  GEDEvent_v21_1, 
  -c(
    priogrid_gid
  )
) 



add_gwno <- distinct(
  GEDEvent_v21_1,
  country, year
)

add_gwno$gwno <- NA
add_gwno$gwno <- as.numeric(add_gwno$gwno)
for (i in 1:nrow(add_gwno))
{
  try({
    add_gwno[i,]$gwno <- countrycode(add_gwno[i,]$country, origin = 'country.name', destination = 'gwn')
  })
}

add_gwno <- transform(
  add_gwno,
  gwno = ifelse(is.na(gwno) & grepl("serbia", country, ignore.case = T), 340, gwno)
)

GEDEvent_v21_1 <- left_join(
  GEDEvent_v21_1, 
  add_gwno,
  by = c(
    "country", "year"
  )
)

## Load in PRIO
prio.yearly <- read.csv("data/PRIO-GRID Yearly Variables for 1989-2014 - 2022-05-23.csv", stringsAsFactors = FALSE)
colnames(prio.yearly)[1] <- colnames(prio.yearly)[1] <- "priogrid_gid"
prio.yearly.temp <- dplyr::select(
  prio.yearly,
  c(
    year, priogrid_gid, gwno
  )
)
prio.yearly <- dplyr::select(
  prio.yearly, 
  -gwno
)

prio.static <- read.csv("data/PRIO-GRID Static Variables - 2022-05-23.csv", stringsAsFactors = FALSE)
colnames(prio.static)[1] <- colnames(prio.yearly)[1] <- "priogrid_gid"

## Country size data
country.size <- haven::read_dta("data/Banks.dta")
country.size$country <- tolower(country.size$country)

merge_countries <- distinct(
  country.size,
  ccode, country
) %>% transform(
  gwn = countrycode(ccode, origin = 'cown', destination = 'gwn'),
  state_check = countrycode(ccode, origin = 'cown', destination = 'country.name')
)

sum(country.size$gwn != merge_countries$ccode)

country.size <- dplyr::select(
  country.size, 
  -country
) %>% transform(
  ccode = ifelse(ccode == 255 & year >= 1990, 260, ccode)
) %>% transform(
  ccode = ifelse(ccode == 679 & year >= 1990, 678, ccode)
) %>% transform(
  ccode = ifelse(ccode == 946, 970, ccode)
) %>% transform(
  ccode = ifelse(ccode == 970, 971, ccode)
) %>% transform(
  ccode = ifelse(ccode == 947, 973, ccode)
) %>% transform(
  ccode = ifelse(ccode == 955, 972, ccode)
) 

check_doubles <- mutate(
  country.size,
  n = 1
) %>% plyr::ddply(
  .(ccode, year),
  summarize, 
  count = sum(n)
) %>% filter(
  count > 1
)
check_doubles <- unique(check_doubles$ccode)   

check_countries <- unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob))[unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob)) %in% check_doubles]

## Succession versus revolutionary
forge_v1_0_public <- haven::read_dta("data/forge_v1.0_public.dta", encoding = "UTF8")
forge_merge <- dplyr::select(
  forge_v1_0_public,
  c(
    actorid, gacronym, gname,
    foundmo, foundday, fightyear, 
    fightmo, fightday, goalnominal, 
    goalindep, goalauto, goalrights, goalrep,     
    goalchange, goaldem, goalother,  goalnote,    
    ideology, ideolcom, ideolleft, ideolright, 
    ideolnat, ideolanti, ideolrel, ideoloth, 
    ideolnote, religious, religion, ethnic, ethnicity,
    preorg, preorgno, preorgreb, preorgter, preorgpar,
    preorgmvt, preorgyou, preorglab, preorgmil, 
    preorggov, preorgfmr, preorgrel, preorgfor,
    preorgref, preorgeth, preorgoth, preorgname,
    merger, splinter
  )
) %>% distinct(
  actorid, .keep_all = T
)

check_merge <- distinct(
  GEDEvent_v21_1, 
  side_a,  .keep_all = T
) %>% dplyr::select(
  c(
    year, side_a, side_a_dset_id
  )
) %>% left_join(
  forge_merge, 
  c(
    "side_a_dset_id" = "actorid"
  )
) %>% filter(
  year <= 2011,
  !grepl("government", side_a, ignore.case = T),
  tolower(side_a) != tolower(gname),
  tolower(side_a) != tolower(gacronym)
)

## Military data
cow_nmc <- readRDS("data/cow_nmc.rds") 
## Fix (Dec 2026): align COW codes with GW codes used by gwno
cow_nmc <- cow_nmc[!(cow_nmc$ccode == 678 & cow_nmc$year >= 1990), ]
cow_nmc$ccode <- ifelse(cow_nmc$ccode == 679 & cow_nmc$year >= 1990, 678, cow_nmc$ccode)
cow_nmc$ccode <- ifelse(cow_nmc$ccode == 345 & cow_nmc$year >= 2006, 340, cow_nmc$ccode)
stopifnot(!any(duplicated(cow_nmc[, c("ccode", "year")])))

## VDem data
vdem <- readRDS("data/V-Dem-CY-Core-v12.rds")
vdem <- dplyr::select(
  vdem, 
  c(
    COWcode, 
    year, 
    v2x_polyarchy, 
    v2x_polyarchy_codelow, 
    v2x_libdem_codehigh            
  )
) %>% plyr::ddply(
  .(COWcode, year),
  summarize, 
  v2x_polyarchy = mean(v2x_polyarchy), 
  v2x_polyarchy_codelow = mean(v2x_polyarchy_codelow), 
  v2x_libdem_codehigh = mean(v2x_libdem_codehigh)    
) %>% transform(
  COWcode = ifelse(COWcode == 255 & year >= 1990, 260, COWcode)
) %>% transform(
  COWcode = ifelse(COWcode == 679 & year >= 1990, 678, COWcode)
) %>% transform(
  COWcode = ifelse(COWcode == 946, 970, COWcode)
) %>% transform(
  COWcode = ifelse(COWcode == 970, 971, COWcode)
) %>% transform(
  COWcode = ifelse(COWcode == 947, 973, COWcode)
) %>% transform(
  COWcode = ifelse(COWcode == 955, 972, COWcode)
) 

check_doubles <- mutate(
  vdem,
  n = 1
) %>%plyr::ddply(
  .(COWcode, year),
  summarize, 
  count = sum(n)
) %>% filter(
  count > 1
)
check_doubles <- unique(check_doubles$ccode)   

check_countries <- unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob))[unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob)) %in% check_doubles]

## GDP data
gw_sdp_gdp <- readRDS("data/gw_sdp_gdp.rds")
gw_sdp_gdp <- dplyr::select(
  gw_sdp_gdp, 
  c(
    gwcode, year, wbgdp2011est, wbgdppc2011est
  )
)

## UN Peacekeeping
un.peacekeeping <- haven::read_dta("data/UN and Non-UN Peacekeeping_v2-2019.dta", encoding="UTF8")


un.peacekeeping.merge <- transform(
  un.peacekeeping,
  ccode = ifelse(ccode == 255 & year >= 1990, 260, ccode)
) %>% transform(
  ccode = ifelse(ccode == 679 & year >= 1990, 678, ccode)
) %>% transform(
  ccode = ifelse(ccode == 946, 970, ccode)
) %>% transform(
  ccode = ifelse(ccode == 970, 971, ccode)
) %>% transform(
  ccode = ifelse(ccode == 947, 973, ccode)
) %>% transform(
  ccode = ifelse(ccode == 955, 972, ccode) 
) %>% transform(
  month = date %% 12 + 1
) %>% distinct(
  conflictid, org, troops_iepo, police_iepo, observers_iepo, totals_iepo, year, ccode, month
) %>% plyr::ddply(
  .(ccode, month, year),
  summarize,
  troops_iepo = sum(troops_iepo), 
  police_iepo = sum(police_iepo), 
  observers_iepo = sum(observers_iepo), 
  totals_iepo = sum(totals_iepo)
)
colnames(un.peacekeeping.merge) <- paste0("third_party_", colnames(un.peacekeeping.merge))


sum(!(un.peacekeeping$conflictid %in% GEDEvent_v21_1$conflict_new_id))


## Merge data
ged_data <- left_join(
  GEDEvent_v21_1,
  prio.static, 
  by = c(
    "xcoord", "ycoord"
  )
) %>% left_join(
  prio.yearly, 
  by = c(
    "priogrid_gid",
    "year"
  )
) %>% left_join(
  country.size,
  by = c(
    "gwno" = "ccode",
    "year"
  )
) %>% left_join(
  forge_merge,
  by = c(
    "side_a_dset_id" = "actorid" 
  )
) %>% left_join(
  forge_merge,
  by = c(
    "side_b_dset_id" = "actorid" 
  )
) %>% left_join(
  cow_nmc, 
  by = c(
    "gwno" = "ccode",
    "year"
  )
) %>% left_join(
  vdem, 
  by = c(
    "gwno" = "COWcode",
    "year"
  )
) %>% left_join(
  gw_sdp_gdp, 
  by = c(
    "gwno" = "gwcode",
    "year"
  )
) 

colnames(ged_data)[grepl("\\.x", colnames(ged_data))] <- gsub("\\.x", "_side_a", colnames(ged_data)[grepl("\\.x", colnames(ged_data))]) 
colnames(ged_data)[grepl("\\.y", colnames(ged_data))] <- gsub("\\.y", "_side_b", colnames(ged_data)[grepl("\\.y", colnames(ged_data))]) 
ged_data$capital <- 0
ged_data$capital[paste0(ged_data$xcoord, "-", ged_data$ycoord) %in% paste0(plotcities$xcoord, "-", plotcities$ycoord)] <- 1
gc()

## Fix prio 
prio_net_data <- distinct(
  prio.yearly.temp,
  priogrid_gid,
  year,
  gwno
) %>% left_join(
  ged_data, 
  by = c(
    "year", "priogrid_gid"
  ),
  multiple = "all"
) %>% transform(
  gwno = ifelse(!is.na(gwno.y), gwno.y, gwno.x)
) %>% distinct(
  year, priogrid_gid, gwno
) %>% filter(
  !is.na(gwno)
)

prio_net_data <- left_join(
  prio_net_data, 
  prio.static,
  by = c(
    "priogrid_gid"
  )
) %>% distinct(
  year, priogrid_gid, gwno, xcoord, ycoord
)

ucdp_ged_actor_1 <- dplyr::select(
  ged_data,
  c(
    year, side_a, side_a_dset_id, xcoord, ycoord, priogrid_gid, country, date_start, gwno, capital,
    type_of_violence, deaths_a, deaths_b, deaths_civilians, side_a_dset_id#, 
    # excluded, nlights_calib_mean, pop_gpw_sum, urban_ih
  )
) %>% dplyr::rename(
  group = side_a,
  date = date_start,
  longitude = xcoord, 
  latitude = ycoord,
  deaths_inflicted = deaths_b,
  deaths_sustained = deaths_a,
  actorid = side_a_dset_id
) 

ucdp_ged <- dplyr::select(
  ged_data,
  c(
    year, side_b, side_b_dset_id, xcoord, ycoord, priogrid_gid, country, date_start, gwno, capital, 
    type_of_violence, deaths_a, deaths_b, deaths_civilians, side_b_dset_id#, 
    #excluded, nlights_calib_mean, pop_gpw_sum, urban_ih
  )
) %>% dplyr::rename(
  group = side_b,
  date = date_start,
  longitude = xcoord, 
  latitude = ycoord,
  deaths_inflicted = deaths_a,
  deaths_sustained = deaths_b,
  actorid = side_b_dset_id
) %>% bind_rows(
  ucdp_ged_actor_1
) %>% arrange(
  group, date
) %>% transform(
  date
) %>% filter(
  year <= max(prio.yearly$year, na.rm = T),
  !grepl("unidentified|government|civilian", group, ignore.case = T),
  !(group %in% c(
    "Republic of Georgia", 
    "Republic of Armenia", 
    "Republic of Bosnia-Herzegovina", 
    "Republic of Croatia",
    "Republic of Slovenia",
    "Republic of South Sudan")
    )
) 

count_of_groups <- filter(
  ged_data,
  side_a %in% ucdp_ged$group | 
    side_b %in% ucdp_ged$group,
  !grepl("civilian", side_b, ignore.case = T),
  !grepl("civilian", side_b, ignore.case = T),
  !grepl("unidentified", side_a, ignore.case = T),
  !grepl("unidentified", side_a, ignore.case = T) 
) %>% group_by(
  year, gwno
) %>% mutate(
  warring_parties = length(unique(c(side_a, side_b)))
) %>% ungroup() %>% distinct(
  gwno, year, warring_parties
)

group_data <- data.frame(
  group = as.character(NA),
  actor_id = as.numeric(NA),
  active_years = as.character(NA),
  count_of_states = as.numeric(NA),
  states = as.character(NA)
) 
for (i in 1:length(unique(ucdp_ged$actorid)))
{
  gc()
  
  ## Subset by group
  temp_group <- subset(
    ucdp_ged,
    actorid == paste0(unique(ucdp_ged$actorid)[i])
  ) %>% distinct(
    group, gwno, year, actorid
  )
  
  ## Identify regional actions
  if (length(unique(temp_group$gwno)) > 5)
  {
    states_ops <- mutate(
      temp_group,
      n = 1
    ) %>% plyr::ddply(
      ~gwno,
      summarize,
      attacks_per_state = sum(n)
    ) %>% arrange(
      -attacks_per_state
    )
    
    temp_group <- filter(
      temp_group, 
      gwno %in% states_ops$gwno[states_ops$attacks_per_state/sum(states_ops$attacks_per_state) > 0.05]
    )
  }
  
  temp_data <- data.frame(
    group = unique(temp_group$group),
    actor_id = unique(ucdp_ged$actorid)[i],
    active_years = ifelse(length(unique(temp_group$year)) > 1, paste0(min(unique(temp_group$year)), "-", max(unique(temp_group$year))), paste0(unique(temp_group$year))),
    count_of_states = length(unique(temp_group$gwno)),
    states = paste0(unique(GEDEvent_v21_1$country[GEDEvent_v21_1$gwno %in% temp_group$gwno]), collapse = ", ")
  )
  
  group_data <- bind_rows(
    group_data, 
    temp_data
  ) %>% filter(
    !is.na(group)
  )
}
export_data <- group_data
export_data$actor_id <- paste0("&$", export_data$actor_id, "$") 
export_data$active_years <- paste0("&", export_data$active_years)
export_data$count_of_states <- paste0("&$", export_data$count_of_states, "$")
export_data$states <- paste0("&", export_data$states, "\\\\")

export_data$group <- ifelse(
  nchar(export_data$group) > 25, paste0(substr(export_data$group, 1, 25), "."), export_data$group
)

export_data$group <- gsub(",.*", "", export_data$group)
export_data$group <- gsub("subclan.*", "", export_data$group, ignore.case = T)
export_data$group <- gsub("brigade.*", "", export_data$group, ignore.case = T)
export_data$group <- gsub("legion.*", "", export_data$group, ignore.case = T)
write.table(export_data, file = "data_for_analysis/group_table.txt", row.names = F)
