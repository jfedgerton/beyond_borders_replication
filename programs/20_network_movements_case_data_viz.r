# ------------------------------- #
#    Strategic rebel movements    #
# ------------------------------- #



dir.create("images", recursive = TRUE, showWarnings = FALSE)
world      <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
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
) |> transform(
  gwn = countrycode(ccode, origin = 'cown', destination = 'gwn'),
  state_check = countrycode(ccode, origin = 'cown', destination = 'country.name')
)

sum(country.size$gwn != merge_countries$ccode)

country.size <- dplyr::select(
  country.size, 
    -country
) |> transform(
  ccode = ifelse(ccode == 255 & year >= 1990, 260, ccode)
) |> transform(
  ccode = ifelse(ccode == 679 & year >= 1990, 678, ccode)
) |> transform(
  ccode = ifelse(ccode == 946, 970, ccode)
) |> transform(
  ccode = ifelse(ccode == 970, 971, ccode)
) |> transform(
  ccode = ifelse(ccode == 947, 973, ccode)
) |> transform(
  ccode = ifelse(ccode == 955, 972, ccode)
) 

check_doubles <- plyr::ddply(
  country.size,
  .(ccode, year),
  summarize, 
  count = n()
) |> filter(
  count > 1
)
check_doubles <- unique(check_doubles$ccode)   

check_countries <- unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob))[unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob)) %in% check_doubles]

## Succession versus revolutionary
forge_v1_0_public <- haven::read_dta("data/forge_v1.0_public.dta", encoding = "latin1")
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
) |> distinct(
  actorid, .keep_all = T
)

check_merge <- distinct(
  GEDEvent_v21_1, 
  side_a,  .keep_all = T
) |> dplyr::select(
  c(
    year, side_a, side_a_dset_id
  )
) |> left_join(
  forge_merge, 
  c(
    "side_a_dset_id" = "actorid"
  )
) |> filter(
  year <= 2011,
  !grepl("government", side_a, ignore.case = T),
  tolower(side_a) != tolower(gname),
  tolower(side_a) != tolower(gacronym)
)


check_merge <- distinct(
  GEDEvent_v21_1, 
  side_b,  .keep_all = T
) |> dplyr::select(
  c(
    year, side_b, side_b_dset_id
  )
) |> left_join(
  forge_merge, 
  c(
    "side_b_dset_id" = "actorid"
  )
) |> filter(
  year <= 2011,
  !grepl("government", side_b, ignore.case = T),
  tolower(side_b) != tolower(gname),
  tolower(side_b) != tolower(gacronym)
) |> bind_rows(
  check_merge
)



## Military data
cow_nmc <- readRDS("data/cow_nmc.rds")
head(cow_nmc)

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
) |> plyr::ddply(
  .(COWcode, year),
  summarize, 
  v2x_polyarchy = mean(v2x_polyarchy), 
  v2x_polyarchy_codelow = mean(v2x_polyarchy_codelow), 
  v2x_libdem_codehigh = mean(v2x_libdem_codehigh)    
) |> transform(
  COWcode = ifelse(COWcode == 255 & year >= 1990, 260, COWcode)
) |> transform(
  COWcode = ifelse(COWcode == 679 & year >= 1990, 678, COWcode)
) |> transform(
  COWcode = ifelse(COWcode == 946, 970, COWcode)
) |> transform(
  COWcode = ifelse(COWcode == 970, 971, COWcode)
) |> transform(
  COWcode = ifelse(COWcode == 947, 973, COWcode)
) |> transform(
  COWcode = ifelse(COWcode == 955, 972, COWcode)
) 


check_doubles <- plyr::ddply(
  vdem,
  .(COWcode, year),
  summarize, 
  count = n()
) |> filter(
  count > 1
)
check_doubles <- unique(check_doubles$ccode)   

check_countries <- unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob))[unique(c(GEDEvent_v21_1$gwnoa, GEDEvent_v21_1$gwnob)) %in% check_doubles]

## GDP data
gw_sdp_gdp <- readRDS("data/gw_sdp_gdp.rds")
head(gw_sdp_gdp)
gw_sdp_gdp <- dplyr::select(
  gw_sdp_gdp, 
    c(
      gwcode, year, wbgdp2011est, wbgdppc2011est
    )
)

## UN Peacekeeping
un.peacekeeping <- haven::read_dta("data/UN and Non-UN Peacekeeping_v2-2019.dta")

un.peacekeeping.merge <- transform(
  un.peacekeeping,
    ccode = ifelse(ccode == 255 & year >= 1990, 260, ccode)
) |> transform(
    ccode = ifelse(ccode == 679 & year >= 1990, 678, ccode)
) |> transform(
    ccode = ifelse(ccode == 946, 970, ccode)
) |> transform(
    ccode = ifelse(ccode == 970, 971, ccode)
) |> transform(
    ccode = ifelse(ccode == 947, 973, ccode)
) |> transform(
    ccode = ifelse(ccode == 955, 972, ccode) 
) |> transform(
  month = date %% 12 + 1
) |> distinct(
  conflictid, org, troops_iepo, police_iepo, observers_iepo, totals_iepo, year, ccode, month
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
) |> left_join(
  prio.yearly, 
  by = c(
    "priogrid_gid",
    "year"
    )
) |> left_join(
  country.size,
  by = c(
    "gwno" = "ccode",
    "year"
  )
) |> left_join(
  forge_merge,
  by = c(
    "side_a_dset_id" = "actorid" 
  )
) |> left_join(
  forge_merge,
  by = c(
    "side_b_dset_id" = "actorid" 
  )
) |> left_join(
  cow_nmc, 
  by = c(
    "gwno" = "ccode",
    "year"
  )
) |> left_join(
  vdem, 
  by = c(
    "gwno" = "COWcode",
    "year"
  )
) |> left_join(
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
) |> left_join(
  ged_data, 
  by = c(
    "year", "priogrid_gid"
  )
) |> transform(
  gwno = ifelse(!is.na(gwno.y), gwno.y, gwno.x)
) |> distinct(
  year, priogrid_gid, gwno
) |> filter(
  !is.na(gwno)
)

prio_net_data <- left_join(
  prio_net_data, 
  prio.static,
  by = c(
    "priogrid_gid"
  )
) |> distinct(
  year, priogrid_gid, gwno, xcoord, ycoord
)

ucdp_ged_actor_1 <- dplyr::select(
  ged_data,
  c(
    year, side_a, xcoord, ycoord, priogrid_gid, country, date_start, gwno, capital,
    type_of_violence, deaths_a, deaths_b, deaths_civilians, side_a_dset_id, 
    latitude, longitude
  )
) %>% dplyr::rename(
  latitude_orig = latitude, 
  longitude_orig = longitude,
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
    year, side_b, xcoord, ycoord, priogrid_gid, country, date_start, gwno, capital, 
    type_of_violence, deaths_a, deaths_b, deaths_civilians, side_b_dset_id, 
    latitude, longitude
  )
) %>% dplyr::rename(
  latitude_orig = latitude, 
  longitude_orig = longitude,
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
) |> filter(
  year <= max(prio.yearly$year, na.rm = T),
  !grepl("unidentified|government|civilian", group, ignore.case = T)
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

## Subset by group
temp_group <- subset(
    ucdp_ged,
    actorid %in% c(743)
  ) |> arrange(
    date
  ) 
  
  ## Identify regional actions
  if (length(unique(temp_group$gwno)) > 5)
  {
    states_ops <- mutate(
      temp_group,
      n = 1
    ) |> plyr::ddply(
      ~gwno,
      summarize,
      attacks_per_state = sum(n)
    ) |> arrange(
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
    ) |> bind_rows(
      temp_group_prio_missing
    ) |> arrange(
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
  ) |> left_join(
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
    reorder_data_temp <- subset(
      temp_group, 
      date == unique_dates[v]
    )
    if (nrow(reorder_data_temp) > 1)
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
          if(length(dist_temp) == 0){dist_temp = 0}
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
        ) |> arrange(
          priogrid_gid
        ) |> transform(
          priogrid_gid = as.character(priogrid_gid)
        ) |> transform(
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
          if(length(dist_temp) == 0){dist_temp = 0}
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
        ) |> arrange( 
          priogrid_gid
        ) |> transform( 
          priogrid_gid = as.character(priogrid_gid)
        ) |> transform( 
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
  
  
  
  temp_lines <- data.frame()
  temp_group <- temp_group[c(which(temp_group[1:(nrow(temp_group) - 1), c("longitude", "latitude")] != temp_group[2:nrow(temp_group), c("longitude", "latitude")]), which(temp_group[1:(nrow(temp_group) - 1), c("longitude", "latitude")] != temp_group[2:nrow(temp_group), c("longitude", "latitude")]) - 1),]
  if (nrow(temp_group) > 1)
  {
    
    if (nrow(temp_group) > 50)
    {
      map_loop <- 50
    } else 
    {
      map_loop <- nrow(temp_group)
    }
    
    for (z in 2:map_loop)
    {
      temp_lines <- bind_rows(
        temp_lines,
        data.frame(
          xstart = temp_group$longitude[z - 1],
          xend = temp_group$longitude[z],
          ystart = temp_group$latitude[z - 1],
          yend = temp_group$latitude[z]
        )
      )
    }
  }
  temp_lines$group = "Revolutionary Armed Forces of Colombia (FARC)"
  temp_lines_mps <- temp_lines
  
  adj_mat <- mutate(
    dyads, 
    obs = ifelse(
      paste0(xcoord_sender, "-", xcoord_reciever, "-", ycoord_sender, "-", ycoord_reciever) %in% 
        paste0(temp_lines_mps$xstart, "-", temp_lines_mps$xend, "-", temp_lines_mps$ystart, "-", temp_lines_mps$yend),
      1, 0)
  ) 
  
  unique_coords <- data.frame(
    x_coord = c(temp_lines_mps$xstart, temp_lines_mps$xend),
    y_coord = c(temp_lines_mps$ystart, temp_lines_mps$yend)
  )
  
  adj_mat_farc <- filter(
    adj_mat,
      paste0(xcoord_sender, "-", ycoord_sender) %in% paste0(unique_coords$x_coord, "-", unique_coords$y_coord),
      paste0(xcoord_reciever, "-", ycoord_reciever) %in% paste0(unique_coords$x_coord, "-", unique_coords$y_coord)
  ) |> mutate(
    facet_lab = "FARC conflict network"
  )
  
  
  min_lat <- min(c(temp_lines_mps$ystart, temp_lines_mps$yend)) - 1.5
  max_lat <- max(c(temp_lines_mps$ystart, temp_lines_mps$yend)) + 1.5
  min_lon <- min(c(temp_lines_mps$xstart, temp_lines_mps$xend)) - 1.5
  max_lon <- max(c(temp_lines_mps$xstart, temp_lines_mps$xend))  + 1.5
  
  
  
  adj_mat_farc <- ggplot(adj_mat_farc, aes(x = factor(reciever), y = factor(sender), fill = factor(obs))) + 
    geom_tile(color = "black",
              lwd = 1,
              linetype = 1) + 
    scale_fill_manual(values = c("#fbf9f3", "#E7298A")) + 
    theme_bw() + 
    theme(axis.text = element_blank(),
          axis.title = element_text(size = 15, margin = margin(r = 0)),
          plot.subtitle = element_text(size = 14),
          strip.text = element_text(size = 12),
          legend.position = "none",
          legend.title = element_blank(),
          legend.text = element_text(size = 11),
          plot.title = element_text(size = 11)) + 
    labs(y = "Sender", x = "Reciever") + 
    facet_wrap(~facet_lab)
  
  
  temp_capitals <- filter(
    plotcities,
    lat >= min_lat - 0.05, 
    lat <= max_lat + 0.05, 
    long >= min_lon - 0.05,
    long <= max_lon + 0.05
  )
  
  temp_lines_mps$xstart <- temp_lines_mps$xstart + rnorm(nrow(temp_lines_mps), 0, 0.0001)
  temp_lines_mps$xend   <- temp_lines_mps$xend + rnorm(nrow(temp_lines_mps), 0, 0.0001)
  temp_lines_mps$ystart <- temp_lines_mps$ystart + rnorm(nrow(temp_lines_mps), 0, 0.0001)
  temp_lines_mps$yend   <- temp_lines_mps$yend + rnorm(nrow(temp_lines_mps), 0, 0.0001)
  temp_lines_mps$fade <- (1:nrow(temp_lines_mps)/nrow(temp_lines_mps))^2
  world$facet_lab <- "Battle progress of FARC"
  farc_plot <- ggplot(data = world) +
    geom_sf(fill = "#66A61E", size = 2.5, alpha = 0.25) +
    geom_point(
      data = subset(temp_group, paste0(longitude, "-", latitude) %in% paste0(c(temp_lines$xstart, temp_lines$xend), "-", c(temp_lines$ystart, temp_lines$yend))), 
      aes(x = longitude, y = latitude), size = 3, 
      fill = "#7570B3") +
    coord_sf(xlim = c(min_lon, max_lon), 
             ylim = c(min_lat, max_lat)) + 
    geom_vline(xintercept = seq(min_lon + 0.25, max_lon, 0.5), color = "black", size = 0.5, alpha = 0.5) +
    geom_hline(yintercept = seq(min_lat + 0.25, max_lat, 0.5), color = "black", size = 0.5, alpha = 0.5) + 
    geom_curve(data = temp_lines_mps, aes(x = xstart, y = ystart, xend = xend, yend = yend, alpha = fade), col = "#E7298A",
               arrow = arrow(length = unit(0.3, "cm")), curvature =  0.2, size = 1.25) + 
    theme_bw() + 
    labs(x = "Longitude", y = "Latitude") + 
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 12),
          plot.subtitle = element_text(size = 14),
          strip.text = element_text(size = 12),
          legend.position = "bottom",
          legend.title = element_blank(),
          legend.text = element_text(size = 11),
          plot.title = element_text(size = 11),
          panel.background = element_rect(fill = "lightblue",
                                          colour = "lightblue",
                                          size = 0.5, linetype = "solid"))  + 
    #geom_point(data = temp_capitals, aes(x = long, y = lat), col = "black", size = 4, shape = 8, stroke = 1) + 
    geom_label(data = temp_capitals, aes(x = long, y = lat, label = name), col = "black", fontface = "bold", size = 4)  + 
    facet_wrap(~facet_lab) + 
    scale_alpha_continuous(breaks = c(0.1, 0.5, 1), labels = c("Initial battle", "Mid point", "Last battle"))
  
  heat_map_fill <- mutate(
    temp_group,
    n = 1
  ) |> aggregate(
    n ~ longitude_orig + latitude_orig, FUN = "sum"
  )
  
  world$facet_lab <- "Heat map of FARC violence"
  farc_heat_map <- ggplot(data = world) +
    geom_sf(fill = "#66A61E", size = 2.5, alpha = 0.25) +
    coord_sf(xlim = c(min_lon, max_lon), 
             ylim = c(min_lat, max_lat)) + 
    theme_bw() + 
    labs(x = "Longitude", y = "Latitude") + 
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 12),
          plot.subtitle = element_text(size = 14),
          strip.text = element_text(size = 12),
          legend.position = "bottom",
          legend.title = element_blank(),
          legend.text = element_text(size = 11),
          plot.title = element_text(size = 11),
          panel.background = element_rect(fill = "lightblue",
                                          colour = "lightblue",
                                          size = 0.5, linetype = "solid"))  + 
    facet_wrap(~facet_lab)
  
  farc_heat_map <- farc_heat_map + 
    stat_density2d(
      data = heat_map_fill, 
      mapping = aes(
        x = longitude_orig, 
        y = latitude_orig, 
        fill = n
      ), geom="polygon", alpha = 0.25, fill = "#E7298A"
    ) + geom_label(data = temp_capitals, aes(x = long, y = lat, label = name), col = "black", fontface = "bold", size = 4)  
  
  
  temp_group <- subset(
    ucdp_ged,
    actorid %in% c(352)
  ) |> arrange(
    date
  ) 
  
  ## Identify regional actions
  if (length(unique(temp_group$gwno)) > 5)
  {
    states_ops <- mutate(
      temp_group,
      n = 1
    ) |> plyr::ddply(
      ~gwno,
      summarize,
      attacks_per_state = sum(n)
    ) |> arrange(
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
    ) |> bind_rows(
      temp_group_prio_missing
    ) |> arrange(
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
  ) |> left_join(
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
    reorder_data_temp <- subset(
      temp_group, 
      date == unique_dates[v]
    )
    if (nrow(reorder_data_temp) > 1)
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
          if(length(dist_temp) == 0){dist_temp = 0}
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
        ) |> arrange(
          priogrid_gid
        ) |> transform(
          priogrid_gid = as.character(priogrid_gid)
        ) |> transform(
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
          if(length(dist_temp) == 0){dist_temp = 0}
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
        ) |> arrange( 
          priogrid_gid
        ) |> transform( 
          priogrid_gid = as.character(priogrid_gid)
        ) |> transform( 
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
  
  ## Create maps to check
  
  temp_lines <- data.frame()
  temp_group_chech <- temp_group[c(which(temp_group[1:(nrow(temp_group) - 1), c("longitude", "latitude")] != temp_group[2:nrow(temp_group), c("longitude", "latitude")]), which(temp_group[1:(nrow(temp_group) - 1), c("longitude", "latitude")] != temp_group[2:nrow(temp_group), c("longitude", "latitude")]) - 1),]
  if (nrow(temp_group_chech) > 1)
  {
    
    # if (nrow(temp_group) > 50)
    # {
    #   map_loop <- 50
    # } else 
    # {
    #   map_loop <- nrow(temp_group)
    # }
    
    for (z in 2:map_loop)
    {
      temp_lines <- bind_rows(
        temp_lines,
        data.frame(
          xstart = temp_group_chech$longitude[z - 1],
          xend = temp_group_chech$longitude[z],
          ystart = temp_group_chech$latitude[z - 1],
          yend = temp_group_chech$latitude[z]
        )
      )
    }
  }
  temp_lines$group <- "Chechen Republic of Ichkeri"
  gc()
  chechnya <- filter(
    temp_lines,
    grepl("Chech", group)
  )
  gc()
  chechnya$fade <- (1:nrow(chechnya)/nrow(chechnya))^2
  
  adj_mat <- mutate(
    dyads, 
    obs = ifelse(
      paste0(xcoord_sender, "-", xcoord_reciever, "-", ycoord_sender, "-", ycoord_reciever) %in% 
        paste0(chechnya$xstart, "-", chechnya$xend, "-", chechnya$ystart, "-", chechnya$yend),
      1, 0)
  ) 
  
  unique_coords <- data.frame(
    x_coord = c(chechnya$xstart, chechnya$xend),
    y_coord = c(chechnya$ystart, chechnya$yend)
  )
  
  adj_mat_chech <- filter(
    adj_mat,
    paste0(xcoord_sender, "-", ycoord_sender) %in% paste0(unique_coords$x_coord, "-", unique_coords$y_coord),
    paste0(xcoord_reciever, "-", ycoord_reciever) %in% paste0(unique_coords$x_coord, "-", unique_coords$y_coord)
  ) |> mutate(
    facet_lab = "Chechen conflict network"
  )
  
  adj_mat_chech <- mutate(
    adj_mat_chech,
    obs = ifelse(
      paste0(xcoord_sender, "-", xcoord_reciever, "-", ycoord_sender, "-", ycoord_reciever) %in% 
        paste0(chechnya$xstart, "-", chechnya$xend, "-", chechnya$ystart, "-", chechnya$yend),
      1, 0)
  )
  
  min_lat <- min(c(chechnya$ystart, chechnya$yend)) - 0.75
  max_lat <- max(c(chechnya$ystart, chechnya$yend)) + 4.0
  min_lon <- min(c(chechnya$xstart, chechnya$xend)) - 6.5
  max_lon <- max(c(chechnya$xstart, chechnya$xend))  + 0.25
  
  adj_mat_chech_plot <- ggplot(adj_mat_chech, aes(x = factor(reciever), y = factor(sender), fill = factor(obs))) + 
    geom_tile(color = "black",
              lwd = 1,
              linetype = 1) + 
    scale_fill_manual(values = c("#fbf9f3", "#D95F02")) + 
    theme_bw() + 
    theme(axis.text = element_blank(),
          axis.title = element_text(size = 15, margin = margin(r = -1)),
          plot.subtitle = element_text(size = 14),
          strip.text = element_text(size = 12),
          legend.position = "none",
          legend.title = element_blank(),
          legend.text = element_text(size = 11),
          plot.title = element_text(size = 11)) + 
    labs(y = "Sender", x = "Reciever") + 
    facet_wrap(~facet_lab)
  
  temp_capitals <- filter(
    plotcities,
    lat >= min_lat - 0.05, 
    lat <= max_lat + 0.05, 
    long >= min_lon - 0.05,
    long <= max_lon + 0.05
  ) |> bind_rows(
    data.frame(
      name = c("Grozny"),
      long =  c(45.6865),
      lat = c(43.3188)
    )
  )
  
  world$facet_lab <- "Battle progress of Chechens"
  chechen_plot <- ggplot(data = world) +
    geom_sf(fill = "#66A61E", size = 2.5, alpha = 0.25) +
    geom_point(
      data = subset(temp_group_chech, paste0(longitude, "-", latitude) %in% paste0(c(temp_lines$xstart, temp_lines$xend), "-", c(temp_lines$ystart, temp_lines$yend))), 
      aes(x = longitude, y = latitude), size = 3, 
      fill = "#7570B3") +
    coord_sf(xlim = c(min_lon, max_lon), 
             ylim = c(min_lat, max_lat)) + 
    geom_vline(xintercept = seq(min_lon + 0.25, max_lon, 0.5), color = "black", size = 0.5, alpha = 0.5) +
    geom_hline(yintercept = seq(min_lat, max_lat, 0.5), color = "black", size = 0.5, alpha = 0.5) + 
    geom_curve(data = chechnya, aes(x = xstart, y = ystart, xend = xend, yend = yend, alpha = fade), col = "#D95F02", 
               arrow = arrow(length = unit(0.3, "cm")), curvature =  0.2, size = 1) + 
    theme_bw() + 
    labs(x = "Longitude", y = "Latitude") + 
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 12),
          plot.subtitle = element_text(size = 14),
          strip.text = element_text(size = 12),
          legend.position = "bottom",
          legend.title = element_blank(),
          legend.text = element_text(size = 11),
          plot.title = element_text(size = 11),
          panel.background = element_rect(fill = "lightblue",
                                          colour = "lightblue",
                                          size = 0.5, linetype = "solid")) + 
    #geom_point(data = temp_capitals, aes(x = long, y = lat), col = "black", size = 4, shape = 8, stroke = 1) + 
    geom_label(data = temp_capitals, aes(x = long, y = lat, label = name), col = "black", fontface = "bold", size = 4)  + 
    facet_wrap(~facet_lab)  + 
    scale_alpha_continuous(breaks = c(0.1, 0.5, 1), labels = c("Initial battle", "Mid point", "Last battle"))
  
  heat_map_fill <- mutate(
    temp_group,
    n = 1
  ) |> aggregate(
    n ~ longitude_orig + latitude_orig, FUN = "sum"
  )
  
  world$facet_lab <- "Heat map of Chechen violence"
  chech_heat_map <- ggplot(data = world) +
    geom_sf(fill = "#66A61E", size = 2.5, alpha = 0.25) +
    coord_sf(xlim = c(min_lon, max_lon), 
             ylim = c(min_lat, max_lat)) + 
    theme_bw() + 
    labs(x = "Longitude", y = "Latitude") + 
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 12),
          plot.subtitle = element_text(size = 14),
          strip.text = element_text(size = 12),
          legend.position = "bottom",
          legend.title = element_blank(),
          legend.text = element_text(size = 11),
          plot.title = element_text(size = 11),
          panel.background = element_rect(fill = "lightblue",
                                          colour = "lightblue",
                                          size = 0.5, linetype = "solid"))  + 
    facet_wrap(~facet_lab)
  
  check_heat_map <- chech_heat_map + 
    stat_density2d(
      data = heat_map_fill, 
      mapping = aes(
        x = longitude_orig, 
        y = latitude_orig, 
        fill = n
      ), geom="polygon", alpha = 0.25, fill = "#D95F02"
    ) + geom_label(data = temp_capitals, aes(x = long, y = lat, label = name), col = "black", fontface = "bold", size = 4)  
  
  
  library('patchwork')
  
  check_heat_map + farc_heat_map + 
    chechen_plot + farc_plot  +
    adj_mat_chech_plot + adj_mat_farc + 
    plot_layout(ncol = 2)
  
  ggsave("images/group_movement.png", width = 20, height = 14, units = "in")
  ggsave("images/chechen_heat_map.png", check_heat_map, width = 8, height = 5, units = "in")
  ggsave("images/farc_heat_map.png", farc_heat_map, width = 8, height = 5, units = "in")
  ggsave("images/chechen_battle_network.png", chechen_plot, width = 8, height = 5, units = "in")
  ggsave("images/farc_battle_movement.png", farc_plot, width = 8, height = 5, units = "in")
  ggsave("images/chechen_adj_mat.png", adj_mat_chech_plot, width = 5, height = 5, units = "in")
  ggsave("images/farc_adj_mat.png", adj_mat_farc, width = 5, height = 5, units = "in")
  
  