# ------------------------------- #
#    Strategic rebel movements    #
# ------------------------------- #

world.cities <- readRDS("data/world.cities.rds")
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


## Resume (Dec 2026): skip groups already finished by an earlier run of this script.
actor_order <- as.character(unique(ucdp_ged$actorid))
resume_after <- 0
for (d in list.files("GED")) {
  fs <- paste0("GED/", d, "/network/", c("aggregate_measures", "networked_data", "distance_data"), ".rds")
  if (!all(file.exists(fs))) next
  if (any(file.mtime(fs) < as.POSIXct("2026-12-16"))) next
  agg <- tryCatch({ a <- readRDS(fs[1]); readRDS(fs[2]); readRDS(fs[3]); a }, error = function(e) NULL)
  if (is.null(agg)) next
  resume_after <- max(c(resume_after, match(as.character(agg$actorid), actor_order)), na.rm = TRUE)
}
stopifnot(resume_after >= 0, resume_after <= length(actor_order))
cat("Resume: skipping the first", resume_after, "of", length(actor_order), "groups\n")
for (i in 1:length(unique(ucdp_ged$actorid)))
{
  if (i <= resume_after) next
  gc()
  
  ## Subset by group
  temp_group <- subset(
    ucdp_ged,
    actorid == paste0(unique(ucdp_ged$actorid)[i])
  ) %>% arrange(
    date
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
  
  
  ## Fill in missing PRIO
  if (any(is.na(temp_group$priogrid_gid)))
  {
    temp_group_prio_missing <- filter(
      temp_group, 
      is.na(priogrid_gid)
    )
    
    prio.static.temp <- prio.static
    prio.static.temp$dist <- sqrt((temp_group_prio_missing$latitude - prio.static.temp$ycoord) ^ 2 + (temp_group_prio_missing$longitude - prio.static.temp$xcoord)^ 2)
    for (fix_miss in 1:nrow(temp_group_prio_missing))
    {
      temp_group_prio_missing$priogrid_gid[fix_miss] <- prio.static.temp$priogrid_gid[which(prio.static.temp$dist == min(prio.static.temp$dist))][1]
    }
    temp_group <- filter(
      temp_group,
      !is.na(priogrid_gid)
    ) %>% bind_rows(
      temp_group_prio_missing
    ) %>% arrange(
      date
    ) 
  }
  
  prio_cells <- unique(filter(
    prio_net_data,
    year %in% temp_group$year,
    gwno %in% temp_group$gwno
  )$priogrid_gid)
  
  
  ## Create a network grid
  dyads <- data.frame(expand.grid(
    prio_cells, 
    prio_cells
  ))
  
  colnames(dyads) <- c("sender", "reciever")
  
  prio_net_data_temp <- distinct(
    prio_net_data, 
    priogrid_gid, xcoord, ycoord
  )
  
  dyads <- left_join(
    dyads, 
    prio_net_data_temp,
    by = c(
      "sender" = "priogrid_gid"
    )
  ) %>% left_join(
    prio_net_data_temp,
    by = c(
      "reciever" = "priogrid_gid"
    )
  )
  
  colnames(dyads)[grepl("\\.x", colnames(dyads))] <- gsub("\\.x", "_sender", colnames(dyads)[grepl("\\.x", colnames(dyads))]) 
  colnames(dyads)[grepl("\\.y", colnames(dyads))] <- gsub("\\.y", "_reciever", colnames(dyads)[grepl("\\.y", colnames(dyads))]) 
  
  dyads$distance <- sqrt((dyads$xcoord_sender - dyads$xcoord_reciever) ^ 2 + (dyads$ycoord_sender - dyads$ycoord_reciever) ^ 2)
  dyads$capital  <- ifelse(dyads$sender  %in% subset(ged_data, capital == 1 & gwno %in% temp_group$gwno)$priogrid_gid & 
                             dyads$reciever %in% subset(ged_data, capital == 1 & gwno %in% temp_group$gwno)$priogrid_gid, 1, 0) 
  unique_dates <- sort(unique(temp_group$date))
  reorder_data <- data.frame()
  
  
  ## Order the data by most likely movements over time. 
  ## If attacks happen at the same time the closest geographic region is used 
  ## as a best estimate for the directed movement of the group. 
  for (v in 1:length(unique_dates))
  {
    reorder_data_temp <- temp_group %>% 
      data.frame(.) %>% 
      subset(date == unique_dates[v])
    if (length(unique(reorder_data_temp$priogrid_gid)) > 1)
    {
      if (v == 1)
      {
        prio_sort <- data.frame(
          priogrid_gid = unique(reorder_data_temp$priogrid_gid),
          dist_temp = NA
        )
        
        for (dist in 1:nrow(prio_sort))
        {
          dist_temp <- subset(dyads, sender == subset(dyads, capital == 1)$sender[1] & reciever == prio_sort$priogrid_gid[dist])$distance
          if (length(dist_temp) == 0){dist_temp = 0}
          prio_sort$dist_temp[dist] <- dist_temp
        }
        
        prio_sort <- arrange(
          prio_sort, 
          dist_temp
        )$priogrid_gid
        
        reorder_data_temp <- transform(
          reorder_data_temp,
          priogrid_gid = factor(
            priogrid_gid,
            levels = rev(prio_sort)
          )
        ) %>% arrange(
          priogrid_gid
        ) %>% transform(
          priogrid_gid = as.character(priogrid_gid)
        ) %>% transform(
          priogrid_gid = as.numeric(priogrid_gid)
        )
        
        reorder_data <- bind_rows(
          reorder_data,
          reorder_data_temp
        ) 
        
      } else
      {
        prio_sort <- data.frame(
          priogrid_gid = unique(reorder_data_temp$priogrid_gid),
          dist_temp = NA
        )
        
        for (dist in 1:nrow(prio_sort))
        {
          dist_temp <- subset(dyads, sender == subset(dyads, capital == 1)$sender[1] & reciever == prio_sort$priogrid_gid[dist])$distance
          if (length(dist_temp) == 0){dist_temp = 0}
          prio_sort$dist_temp[dist] <- dist_temp
        }
        prio_sort <- arrange(
          prio_sort, 
          dist_temp
        )$priogrid_gid
        
        reorder_data_temp <- transform(
          reorder_data_temp,
          priogrid_gid = factor(
            priogrid_gid,
            levels = prio_sort
          )
        ) %>% arrange( 
          priogrid_gid
        ) %>% transform( 
          priogrid_gid = as.character(priogrid_gid)
        ) %>% transform( 
          priogrid_gid = as.numeric(priogrid_gid)
        )
        
        reorder_data <- bind_rows(
          reorder_data,
          reorder_data_temp
        ) 
        
      }
    } else 
    {
      reorder_data <- bind_rows(
        reorder_data,
        reorder_data_temp
      )  
    }
  }
  
  ## Creating a working directory to export group data. 
  temp_group <- reorder_data
  dir_group <- tolower(unique(temp_group$group)[1])
  dir_group <- gsub("government", "gov", dir_group)
  dir_group <- gsub(":.*", "", dir_group)
  dir_group <- gsub("-|\\|/|,|:|,|'|/|\\)|\\(", "_", dir_group)
  dir_group <- trimws(gsub(" ", "_", dir_group))
  ## Fix (Dec 2026): short names were never checked for collisions; suffix until unique
  if (nchar(dir_group) <= 15 && dir_group %in% list.files("GED/")) { suffix <- 2; while (paste0(dir_group, "_", suffix) %in% list.files("GED/")) suffix <- suffix + 1; dir_group <- paste0(dir_group, "_", suffix) }
  if (nchar(dir_group) > 15)
  {
    chars = 15
    check_name <- T
    while (check_name == T)
    {
      if (!(substr(dir_group, 1, chars) %in% list.files("GED/")))
      {
        dir_group <- substr(dir_group, 1, chars)
        check_name = F
      } else
      {
        chars = chars + 1
      }
    }
  }
  
  
  
  dir.create(paste0("GED/", dir_group), recursive = T, showWarnings = F)
  dir.create(paste0("GED/", dir_group, "/GIF"), recursive = T, showWarnings = F)
  dir.create(paste0("GED/", dir_group, "/network"), recursive = T, showWarnings = F)
  
  ## Create network for analysis 
  temp_net_data <- temp_group
  temp_net_data$order <- 1:nrow(temp_net_data)
  temp_net_data$month <- lubridate::month(temp_net_data$date)
  
  temp_net_data <- transform(
    temp_net_data,
    month_date = as.Date(paste0(year, "-", month, "-15"))
  )
  
  
  ## Create network summary statistics for group movement
  time_range                <- seq(from = min(temp_net_data$month_date), to = max(temp_net_data$month_date), by = "month")
  transitivity              <- c()
  transitivity_local        <- c()
  degree_distribution       <- c()
  degree_centralization     <- c()
  degree_centralization_out <- c()
  density                   <- c()
  authority_score           <- c()
  hub_score                 <- c()
  edges                     <- c()
  capital_attacks           <- c()
  loops_in_net              <- c()
  loops_in_net_cs           <- c()
  for (nets in 1:length(time_range))
  {
    
    if (time_range[nets] %in% temp_net_data$month_date)
    {
      if (nets == 1)
      {
        temp_mat <- matrix(0, nrow = length(prio_cells), ncol = length(prio_cells))
        colnames(temp_mat) <- rownames(temp_mat) <- prio_cells
        net_edges <- filter(
          temp_net_data,
          month_date <= time_range[nets]
          )
        
        if (nrow(net_edges) > 1)
          {
          for (nets_temp in 2:nrow(net_edges))
            {
            gc()
            temp_mat[rownames(temp_mat) == net_edges$priogrid_gid[nets_temp - 1], colnames(temp_mat) == net_edges$priogrid_gid[nets_temp]] <- temp_mat[rownames(temp_mat) == net_edges$priogrid_gid[nets_temp - 1], colnames(temp_mat) == net_edges$priogrid_gid[nets_temp]] + 1
          }
        }
      
      edges[nets] <- sum(temp_mat > 0)
      loops_in_net[nets] <- sum(diag(temp_mat))
      temp_mat[temp_mat > 0] <- 1
      net <- igraph::graph_from_adjacency_matrix(temp_mat, mode = "directed")
      density[nets] <- igraph::edge_density(net)
      degree_distribution[nets] <- max(igraph::degree_distribution(net, loops = T, mode = "out"))
      transitivity[nets] <- igraph::transitivity(net)
      transitivity_local[nets] <- igraph::transitivity(net, type  = "localaverage")
      degree_centralization[nets] <- igraph::centr_degree(net, loops = T)$centralization 
      degree_centralization_out[nets] <- igraph::centr_degree(net, loops = T, mode = "out")$centralization 
      authority_score[nets] <- igraph::authority_score(net)$value
      hub_score[nets] <- igraph::hub_score(net)$value
      capital_attacks[nets] <- sum(subset(net_edges,  month_date == time_range[nets])$priogrid_gid %in% subset(temp_group, capital == 1)$priogrid_gid) 
      rm(net)#; rm(temp_mat)
      } else 
      {
        net_edges <- filter(
          temp_net_data,
          month_date <= time_range[nets]
        )
        
        if (nrow(net_edges) > 1)
        {
          min_check_loop <- max(which(net_edges$month_date != time_range[nets])) + 1
          for (nets_temp in min_check_loop:nrow(net_edges))
          {
            gc()
            temp_mat[rownames(temp_mat) == net_edges$priogrid_gid[nets_temp - 1], colnames(temp_mat) == net_edges$priogrid_gid[nets_temp]] <- temp_mat[rownames(temp_mat) == net_edges$priogrid_gid[nets_temp - 1], colnames(temp_mat) == net_edges$priogrid_gid[nets_temp]] + 1
          }
        }
        
        edges[nets] <- sum(temp_mat > 0)
        loops_in_net[nets] <- sum(diag(temp_mat))
        temp_mat[temp_mat > 0] <- 1
        net <- igraph::graph_from_adjacency_matrix(temp_mat, mode = "directed")
        density[nets] <- igraph::edge_density(net)
        degree_distribution[nets] <- max(igraph::degree_distribution(net, loops = T, mode = "out"))
        transitivity[nets] <- igraph::transitivity(net)
        transitivity_local[nets] <- igraph::transitivity(net, type  = "localaverage")
        degree_centralization[nets] <- igraph::centr_degree(net, loops = T)$centralization 
        degree_centralization_out[nets] <- igraph::centr_degree(net, loops = T, mode = "out")$centralization 
        authority_score[nets] <- igraph::authority_score(net)$value
        hub_score[nets] <- igraph::hub_score(net)$value
        capital_attacks[nets] <- sum(subset(net_edges,  month_date == time_range[nets])$priogrid_gid %in% subset(temp_group, capital == 1)$priogrid_gid) 
        rm(net)
        } 
      } else
        {
          edges[nets] <- edges[nets - 1]
          loops_in_net[nets] <- loops_in_net[nets - 1]
          loops_in_net_cs[nets] <- loops_in_net_cs[nets - 1]
          density[nets] <- density[nets - 1]
          degree_distribution[nets] <- degree_distribution[nets - 1]
          transitivity[nets] <- transitivity[nets - 1]
          transitivity_local[nets] <- transitivity_local[nets - 1]
          degree_centralization[nets] <- degree_centralization[nets - 1]
          authority_score[nets] <- authority_score[nets - 1]
          hub_score[nets] <- hub_score[nets - 1]
          capital_attacks[nets] <- 0  ## Fix (Dec 2026): monthly count, no events this month
          degree_centralization_out[nets] <- degree_centralization_out[nets - 1]
    }
  }
  
  if (exists("temp_mat")){rm(temp_mat)}
  
  dyads_temp <- filter(
    dyads, 
    sender %in% prio_cells,
    reciever %in% prio_cells
  ) %>% mutate(
    sender = as.character(sender),
    reciever = as.character(reciever)
  ) %>%
    dplyr::slice(base::order(sender, reciever))
  
  dist_adj_mat <- graph_from_edgelist(as.matrix(dyads_temp[,colnames(dyads_temp) %in% c("sender", "reciever")]), directed = TRUE)
  E(dist_adj_mat)$distance <- dyads_temp$distance
  tergm_analysis <- list()
  for (nets in 1:length(time_range))
  {
    temp_mat <- matrix(0, nrow = length(prio_cells), ncol = length(prio_cells))
    colnames(temp_mat) <- rownames(temp_mat) <- sort(as.character(prio_cells))
    net_edges <- filter(
      temp_net_data,
      month_date == time_range[nets]
    )
    
    if (nrow(net_edges) > 1)
    {
      if (any(net_edges$priogrid_gid[1:(nrow(net_edges) - 1)] != net_edges$priogrid_gid[2:(nrow(net_edges))]))
      {
        edges_set <- data.frame(
          sender = net_edges$priogrid_gid[1:(nrow(net_edges) - 1)],
          reciever = net_edges$priogrid_gid[2:(nrow(net_edges))]
        ) %>% distinct() %>% mutate_all(as.character())
        
        for (fill_in in 1:nrow(edges_set))
        {
          temp_mat[rownames(temp_mat) == edges_set$sender[fill_in], colnames(temp_mat) == edges_set$sender[fill_in]] <- 1      
        }
      }
    }
    
    attacks_node <- net_edges %>% 
      as_tibble() %>% 
      mutate( n = 1 ) %>% 
      group_by( priogrid_gid ) %>% 
      mutate( battles = sum(n) ) %>% 
      ungroup( ) %>% 
      distinct( priogrid_gid, battles, capital ) %>% 
      mutate( priogrid_gid = as.character(priogrid_gid) ) %>% 
      as.data.frame()
    
    
    
    igraph_net <- igraph::graph_from_adjacency_matrix(temp_mat, mode = "directed")
    V(igraph_net)$battles <- 0
    V(igraph_net)$capital <- ifelse(V(igraph_net)$name %in% unique(subset(temp_group, capital == 1)$priogrid_gid), 1, 0)
    
    for (fix_battle in 1:nrow(attacks_node))
    {
      V(igraph_net)$battles[V(igraph_net)$name == attacks_node$priogrid_gid[fix_battle]] <- attacks_node$battles[fix_battle]    
    }
    tergm_analysis[[nets]] <- igraph_net
  }
  
  if (exists("temp_mat")){rm(temp_mat)}
  
  density[is.na(density)] <- 0
  transitivity[is.na(transitivity)] <- 0
  transitivity_local[is.na(transitivity_local)] <- 0
  authority_score[is.na(authority_score)] <- 0
  degree_distribution[is.na(degree_distribution)] <- 0
  degree_centralization_out[is.na(degree_centralization_out)] <- 0
  loops_in_net[is.na(loops_in_net)] <- 0
  degree_centralization[is.na(degree_centralization)] <- 0
  degree_centralization[is.na(degree_centralization)] <- 0
  hub_score[is.na(hub_score)] <- 0
  
  ## Export the data
  network_df <- data.frame(
    group = paste0(unique(temp_group$group)[1]),
    date = time_range, 
    gwno = as.numeric(rev(names(sort(table(temp_group$gwno)))))[1],
    actorid = temp_group$actorid[1],
    density,
    transitivity,
    transitivity_local,
    edges,
    authority_score,
    capital_attacks,
    degree_distribution,
    loops = loops_in_net,
    degree_centralization,
    degree_centralization_out,
    hub_score
  )
  
  temp_net_data$n <- 1
  temp_net_data <- plyr::ddply(
    temp_net_data,
    .(year, month),
    summarize, 
    total_deaths_inflicted = sum(deaths_inflicted),
    total_deaths_civilians = sum(deaths_civilians),
    total_deaths_sustained = sum(deaths_sustained),
    type_violence_1 = sum(type_of_violence == 1, na.rm = T),
    type_violence_2 = sum(type_of_violence == 2, na.rm = T),
    type_violence_3 = sum(type_of_violence == 3, na.rm = T),
    battles = sum(n)
  ) %>% transform(
    date = as.Date(paste0(year, "-", month, "-15"))
  ) %>% right_join(
    network_df,
    by = c(
      "date"
    )
  ) %>% arrange(
    date
  ) %>% transform(
    total_deaths_inflicted  = ifelse(is.na(total_deaths_inflicted), 0, total_deaths_inflicted),
    total_deaths_civilians  = ifelse(is.na(total_deaths_inflicted), 0, total_deaths_civilians),
    total_deaths_sustained  = ifelse(is.na(total_deaths_sustained ), 0, total_deaths_sustained ),
    gwno  = ifelse(is.na(gwno ), as.numeric(rev(names(sort(table(temp_group$gwno)))))[1], gwno ),
    battles  = ifelse(is.na(battles), 0, battles),
    month = ifelse(is.na(month),  lubridate::month(date), month),
    year = ifelse(is.na(year),  lubridate::year(date), year)
  )
  temp_net_data$range <- 1:nrow(temp_net_data)
  
  
  ## Merge in other relevant information
  temp_net_data <- left_join(
    temp_net_data, 
    cow_nmc,
    by = c(
      "gwno" = "ccode",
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
      "actorid" 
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
  ) %>% left_join(
    un.peacekeeping.merge,
    by = c(
      "gwno" = "third_party_ccode",
      "year" = "third_party_year",
      "month" = "third_party_month"
    )
  ) %>% left_join(
    count_of_groups,
    by = c(
      "gwno",
      "year"
    )
  ) %>% dplyr::select(
    -c(
      milex, irst, cinc, areainsquaremiles,
      gname, foundmo, foundday, fightyear, fightmo, fightday, goalnominal, ethnicity,
      merger, splinter, preorgname,  goalnote
    )
  )
  
  temp_net_data$third_party_troops_iepo[is.na(temp_net_data$third_party_troops_iepo)] <- 0
  temp_net_data$third_party_police_iepo[is.na(temp_net_data$third_party_police_iepo)] <- 0
  temp_net_data$third_party_observers_iepo[is.na(temp_net_data$third_party_observers_iepo)] <- 0
  temp_net_data$third_party_totals_iepo[is.na(temp_net_data$third_party_totals_iepo)] <- 0
  
  #temp_net_data[is.na(temp_net_data)] <- 0
  colnames(temp_net_data)[grepl("total", colnames(temp_net_data))] <- gsub("total_", "", colnames(temp_net_data)[grepl("total", colnames(temp_net_data))])
  saveRDS(temp_net_data, file = paste0("GED/", dir_group, "/network/aggregate_measures.rds"))
  saveRDS(tergm_analysis, file = paste0("GED/", dir_group, "/network/networked_data.rds"))
  saveRDS(dist_adj_mat, file = paste0("GED/", dir_group, "/network/distance_data.rds"))
  
  cat("\r")
  cat(paste0("\r", dir_group, " finished pct done: ", round(i / length(unique(ucdp_ged$group)), 4) * 100, "%.          "))
}


all.files <- list.files("GED")
net_data <- data.frame()
for (i in 1:length(all.files))
{
  net_data_temp <- readRDS(paste0("GED/", all.files[i], "/network/aggregate_measures.rds"))
  net_data_temp$file_name = all.files[i]
  net_data <- bind_rows(
    net_data,
    net_data_temp
  ) %>% distinct(
    actorid, date, .keep_all = T
  ) 
}


missing_data <- unique(ucdp_ged$group)[!(unique(ucdp_ged$group) %in% net_data$group)]
saveRDS(net_data, file = "data_for_analysis/all_movements_v2.rds")

