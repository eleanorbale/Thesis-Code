##### R Code  for Paper Two ####
# Loading Packages #
 library(tidyverse)
 library(sf)
 library(dplyr)
 library(xlsx)
 library(haven)
 library(sp)
 library(data.table)
 library(tmap)
 library(ggplot2)
 library(spdep)
 library(igraph)
 library(matrixcalc)
 library(sna)
 library(Hmisc)
 source('Source/FUNCTION_dataprocessing.R')
 source('Source/FUNCTION_otherbits.R')
 source('Source/FUNCTION_frontiers_creation.R')
 source('Source/FUNCTION_frontiers_graphics_region.R')

 pkgs <- c('sf', 'tidyverse', 'tmap',
          'spdep',
          # 'foreach',
          # 'doParallel',
          'INLA')

 lapply(pkgs, library, character.only = T)


# Income Cut offs - Specifying Thresholds #
 # 1999 (To be repeated for every year) #
 Year1999 <- read_dta('pers_spat_demogr_econ_1999.dta')

 Med_20_Threshold <- quantile(na.omit(Year1999$bruto_year_all), c(.2))
 High_20_Threshold <- quantile(na.omit(Year1999$bruto_year_all), c(.9))

 Agg_1999 <- Year1999 %>%  
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Population = n(),
            People_in_employment = sum(!is.na(employed)),
            Non_Western = sum(non_west),
            Work_Age = sum(work_age))  

 Employ_Ben_1999 <- Year1999 %>%
  filter(!is.na(bruto_year_all)) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Number_Employed_or_Benefits = n(),
            Med_Income_Employed_Benefits = median(bruto_year_all),
            Mean_Income_Employed_Benefits = mean(bruto_year_all))

 Employ_1999 <- Year1999 %>%
  filter(months_worked == 12 & months_stud == 0 & work_age == 1) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Number_Employed = n(),
            Med_Income_Employed = median(bruto_year_all),
            Mean_Income_Employed = mean(bruto_year_all))

 Employ_1999_NW <- Year1999 %>%
  filter(non_west == 1) %>% 
  filter(months_worked == 12 & months_stud == 0 & work_age == 1) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Number_Employed_NW = n(),
            Med_Income_Employed_NW = median(bruto_year_all),
            Mean_Income_Employed_NW = mean(bruto_year_all))

 Employ_1999_West <- Year1999 %>%
  filter(non_west == 1) %>% 
  filter(months_worked == 12 & months_stud == 0 & work_age == 1) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Number_Employed_West = n(),
            Med_Income_Employed_West = median(bruto_year_all),
            Mean_Income_Employed_West = mean(bruto_year_all))

 Unemploy_1999 <- Year1999 %>%
  filter(is.na(months_worked) & work_age == 1) %>%
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Number_Unemployed = n())

 Work_Age_No_students <- Year1999 %>%
  filter(work_age == 1) %>%
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Work_Age_No_Students = n())

 Work_Age_No_students_NW <- Year1999 %>%
  filter(work_age == 1) %>%
  filter(non_west == 1) %>% 
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Work_Age_No_Students_NW = n())

 LowIncome_1999 <- Year1999 %>%
  filter(work_age == 1) %>%
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  filter(bruto_year_all < Med_20_Threshold) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west", "low_inc_glo_med02") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Low_Income = n())

 HighIncome_1999 <- Year1999 %>%
  filter(work_age == 1) %>%
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  filter(bruto_year_all > High_20_Threshold) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(High_Income = n())

 NW_Unemploy_1999 <- Year1999 %>%
  filter(non_west == 1) %>% 
  filter(is.na(months_worked) & work_age == 1) %>%
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Number_Unemployed_NW = n())

  Low_Income_NW_1999 <- Year1999 %>%
  filter(non_west == 1) %>% 
  filter(work_age == 1) %>%
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  filter(bruto_year_all < Med_20_Threshold) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(Low_Income_NW = n())

 High_Income_NW_1999 <- Year1999 %>%
  filter(non_west == 1) %>% 
  filter(work_age == 1) %>%
  filter(months_stud == 0 | is.na(months_stud)) %>% 
  filter(bruto_year_all > High_20_Threshold) %>% 
  select("rinpersoon","VIERKANT100M", "months_worked", "employed", "bruto_year_work", "bruto_year_all",
         "age", "work_age", "gem2020", "glo_p20", "glo_med", "loc_p20", "loc_med", "non_west") %>% 
  group_by(VIERKANT100M) %>% 
  summarise(High_Income_NW = n())

  Aggregate_1999 <- merge(Agg_1999, Employ_Ben_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, Employ_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, Unemploy_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, Work_Age_No_students, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, Work_Age_No_students_NW, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, LowIncome_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, HighIncome_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, NW_Unemploy_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, Low_Income_NW_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, High_Income_NW_1999, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, Employ_1999_NW, by = "VIERKANT100M", all = TRUE)
  Aggregate_1999 <- merge(Aggregate_1999, Employ_1999_West, by = "VIERKANT100M", all = TRUE)


 Amsterdam_Agg_1999 <- merge(Ams_List, Aggregate_1999,
                            by.x = "c28992", by.y = "VIERKANT100M",
                            all.x = TRUE)

 Hague_Agg_1999 <- merge(Hague_List, Aggregate_1999,
                        by.x = "c28992", by.y = "VIERKANT100M",
                        all.x = TRUE)



# Identifying Lee and Mitchell Social Frontiers - Repeat for each year and the Hague #
 # 1999 #
 # Non-Western
 unique(Amsterdam_1999$compnnt)
 table(Amsterdam_1999$compnnt)

  for(i in 'Non_Western'){
    for(i in varz){
  
    debugonce(getfrontiers)
  
    #List with variable name and the list of results for all components
    varesults[[length(varesults)+1]] <- list(
      'variable' = i,
      'resultset' = getfrontiers(
        Amsterdam_1999,
        countcolumn = i,
        trialscolumn = 'Popultn',
        zoneidcolumn = "C28992R",
        iterationcolumn = 'compnnt'))
  
  }
  
 saveRDS(varesults,'Amsterdam_region_1999_frontierresultslist_nonwestern.rds')

 # Unemployment
 varesults = list()
 unique(Amsterdam_1999$compnnt)
 table(Amsterdam_1999$compnnt)

  for(i in 'Nmbr_Un'){
    for(i in varz){
  
    debugonce(getfrontiers)
  
    #List with variable name and the list of results for all components
    varesults[[length(varesults)+1]] <- list(
      'variable' = i,
      'resultset' = getfrontiers(
        Amsterdam_1999,
        countcolumn = i,
        trialscolumn = 'Wr_A_N_S',
        zoneidcolumn = "C28992R",
        iterationcolumn = 'compnnt'))
  
  }
  
 saveRDS(varesults,'Amsterdam_region_1999_frontierresultslist_unemployed.rds')

 # Low Income
 varesults = list()
 for(i in 'Lw_Incm'){
  for(i in varz){

  # debugonce(getfrontiers)

  #List with variable name and the list of results for all components
  varesults[[length(varesults)+1]] <- list(
    'variable' = i,
    'resultset' = getfrontiers(
      Amsterdam_1999,
      countcolumn = i,
      trialscolumn = 'Wr_A_N_S',
      zoneidcolumn = "C28992R",
      iterationcolumn = 'compnnt'))

 }

 saveRDS(varesults,'Amsterdam_region_1999_frontierresultslist_low_income.rds')

 # High Income
 varesults = list()
 for(i in 'Hgh_Inc'){
   for(i in varz){
   
   # debugonce(getfrontiers)
   
   #List with variable name and the list of results for all components
   varesults[[length(varesults)+1]] <- list(
     'variable' = i,
     'resultset' = getfrontiers(
       Amsterdam_1999, 
       countcolumn = i, 
       trialscolumn = 'Wr_A_N_S', 
       zoneidcolumn = "C28992R",
       iterationcolumn = 'compnnt'))
   
 }
 
 saveRDS(varesults,'Amsterdam_region_1999_frontierresultslist_high_income.rds')
 
 # Changing SF List #
 AMS_NW_1999 <- read_rds("Amsterdam_region_1999_frontierresultslist_nonwestern.rds")
 borders.ams_1999 <- do.call(rbind,lapply(AMS_NW_1999[[1]]$resultset, function(x) x$borders))
 borders.ams_1999 <-
  st_collection_extract(borders.ams_1999, type = 'LINE') 

 # Adding social frontier label #
 borders.ams_1999$SF <- FALSE
 Threshold <- mean(borders.ams_1999$abs_phi_scaled) + 1*sd(borders.ams_1999$abs_phi_scaled)
 borders.ams_1999$SF[borders.ams_1999$frontier == T & borders.ams_1999$abs_phi_scaled > Threshold] <- TRUE
 st_write(borders.ams_1999, "Amsterdam Non Western SF in 1999.shp", append = FALSE)

 AMS_LI_1999 <- read_rds("Amsterdam_region_1999_frontierresultslist_low_income.rds")
 borders.ams_1999 <- do.call(rbind,lapply(AMS_LI_1999[[1]]$resultset, function(x) x$borders))
  borders.ams_1999 <-
  st_collection_extract(borders.ams_1999, type = 'LINE') 
 
 # Adding social frontier label #
 borders.ams_1999$SF <- FALSE
 Threshold <- mean(borders.ams_1999$abs_phi_scaled) + 1*sd(borders.ams_1999$abs_phi_scaled)
 borders.ams_1999$SF[borders.ams_1999$frontier == T & borders.ams_1999$abs_phi_scaled > Threshold] <- TRUE
 st_write(borders.ams_1999, "Amsterdam Low Income SF in 1999.shp", append = FALSE)

 AMS_HI_1999 <- read_rds("Amsterdam_region_1999_frontierresultslist_high_income.rds")
 borders.ams_1999 <- do.call(rbind,lapply(AMS_HI_1999[[1]]$resultset, function(x) x$borders))
  borders.ams_1999 <-
  st_collection_extract(borders.ams_1999, type = 'LINE') 
 
 # Adding social frontier label #
 borders.ams_1999$SF <- FALSE
 Threshold <- mean(borders.ams_1999$abs_phi_scaled) + 1*sd(borders.ams_1999$abs_phi_scaled)
 borders.ams_1999$SF[borders.ams_1999$frontier == T & borders.ams_1999$abs_phi_scaled > Threshold] <- TRUE
 st_write(borders.ams_1999, "Amsterdam High Income SF in 1999.shp", append = FALSE)

 AMS_UN_1999 <- read_rds("Amsterdam_region_1999_frontierresultslist_unemployed.rds")
 borders.ams_1999 <- do.call(rbind,lapply(AMS_UN_1999[[1]]$resultset, function(x) x$borders))
  borders.ams_1999 <-
  st_collection_extract(borders.ams_1999, type = 'LINE') 
 
 # Adding social frontier label #
 borders.ams_1999$SF <- FALSE
 Threshold <- mean(borders.ams_1999$abs_phi_scaled) + 1*sd(borders.ams_1999$abs_phi_scaled)
 borders.ams_1999$SF[borders.ams_1999$frontier == T & borders.ams_1999$abs_phi_scaled > Threshold] <- TRUE
 st_write(borders.ams_1999, "Amsterdam Unemployed SF in 1999.shp", append = FALSE)

# L + M Prevalence - Repeat for each year, dimension, and the Hague #
 Amsterdam_SF <- read_dta("Amsterdam Non Western SF in 1999.shp")
 Frontier_Prev <- array(NA, c(23, 8))
 colnames(Frontier_Prev) <- c("Year", "Num_Borders", "Num_SF", 
                             "Per_SF", "Median Length", "Mean Length",
                             "Abs Phi Scaled Median", "Dif Median")

 Frontier_Prev[1,1] <- "1999"
 Frontier_Prev[1,2] <- sum(!is.na(Amsterdam_SF$SF))
 Frontier_Prev[1,3] <- sum(na.omit(Amsterdam_SF$SF))

 Frontier_Prev <- as.data.frame(Frontier_Prev)
 Frontier_Prev$Num_Borders <- as.numeric(Frontier_Prev$Num_Borders)
 Frontier_Prev$Num_SF <- as.numeric(Frontier_Prev$Num_SF)

 for (i in 1:nrow(Frontier_Prev))
 {
   Frontier_Prev[i,4] <- Frontier_Prev[i,3]/Frontier_Prev[i,2]
 }

 # Adjacent length (selecting all True frontiers)
 SF_1999 <- Amsterdam_SF[!is.na(Amsterdam_SF$SF),]
 SF_1999 <- SF_1999[SF_1999$SF == 1,]
 touching_list <- st_intersects(SF_1999, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 SF_1999$identity <- clusters(g)$membership

 Length_1999 <- SF_1999 %>% 
  group_by(identity) %>% 
  summarise(total_length = sum(Length))

 Frontier_Prev[1,5] <- median(Length_1999$total_length)
 Frontier_Prev[1,6] <- mean(Length_1999$total_length)
 Frontier_Prev[1,8] <- median(SF_1999$Dif)

 write.xlsx(Frontier_Prev, "Frontier_Prev_NW_1999.xlsx")

# Duration - Repeat for each year, each dimension, and the Hague #
 # Load frontiers
 Amsterdam_SF_NW <- read_dta("Amsterdam NW SF.dta")

 NWBorders <- Amsterdam_SF_NW
 NWBorders$TotalBorderDuration <- NA
 # Finding permanently empty rows 
 for (i in 1:nrow(NWBorders))
  {
   NWBorders$TotalBorderDuration[i] <- sum(!is.na(st_drop_geometry(NWBorders[i, 2:24])))
  }

 # Removing the ones where they never have a border (e.g. not enough neighbours or no pop)
 NWBorders <- NWBorders[NWBorders$TotalBorderDuration != 0,]
 Borders_NW <- NWBorders

 ## Adding 0 to the NA for the summing purpose
 NWBorders[is.na(NWBorders)] <- 0

 NWBorders$Duration <- NWBorders$NW_Frontier99 + NWBorders$NW_Frontier00 +
  NWBorders$NW_Frontier01 + NWBorders$NW_Frontier02 + NWBorders$NW_Frontier03 +
  NWBorders$NW_Frontier04 + NWBorders$NW_Frontier05+ NWBorders$NW_Frontier06 +
  NWBorders$NW_Frontier07 + NWBorders$NW_Frontier08 + NWBorders$NW_Frontier09 +
  NWBorders$NW_Frontier10 + NWBorders$NW_Frontier11 + NWBorders$NW_Frontier12 +
  NWBorders$NW_Frontier13 + NWBorders$NW_Frontier14 + NWBorders$NW_Frontier15 +
  NWBorders$NW_Frontier16 + NWBorders$NW_Frontier17  + NWBorders$NW_Frontier18 +
  NWBorders$NW_Frontier19 + NWBorders$NW_Frontier20 + NWBorders$NW_Frontier21

 AmsterdamBorders <- NWBorders
 AmsterdamBorders$ContDuration <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier99[i] == 1)
  {
    AmsterdamBorders$ContDuration[i] <- 1
    if(AmsterdamBorders$NW_Frontier00[i] == 1)
    {
      AmsterdamBorders$ContDuration[i] <- 2
      if(AmsterdamBorders$NW_Frontier01[i] == 1)
      {
        AmsterdamBorders$ContDuration[i] <- 3
        if(AmsterdamBorders$NW_Frontier02[i] == 1)
        {
          AmsterdamBorders$ContDuration[i] <- 4
          if(AmsterdamBorders$NW_Frontier03[i] == 1)
          {
            AmsterdamBorders$ContDuration[i] <- 5
            if(AmsterdamBorders$NW_Frontier04[i] == 1)
            {
              AmsterdamBorders$ContDuration[i] <- 6
              if(AmsterdamBorders$NW_Frontier05[i] == 1)
              {
                AmsterdamBorders$ContDuration[i] <- 7
                if(AmsterdamBorders$NW_Frontier06[i] == 1)
                {
                  AmsterdamBorders$ContDuration[i] <- 8
                  if(AmsterdamBorders$NW_Frontier07[i] == 1)
                  {
                    AmsterdamBorders$ContDuration[i] <- 9
                    if(AmsterdamBorders$NW_Frontier08[i] == 1)
                    {
                      AmsterdamBorders$ContDuration[i] <- 10
                      if(AmsterdamBorders$NW_Frontier09[i] == 1)
                      {
                        AmsterdamBorders$ContDuration[i] <- 11
                        if(AmsterdamBorders$NW_Frontier10[i] == 1)
                        {
                          AmsterdamBorders$ContDuration[i] <- 12
                          if(AmsterdamBorders$NW_Frontier11[i] == 1)
                          {
                            AmsterdamBorders$ContDuration[i] <- 13
                            if(AmsterdamBorders$NW_Frontier12[i] == 1)
                            {
                              AmsterdamBorders$ContDuration[i] <- 14
                              if(AmsterdamBorders$NW_Frontier13[i] == 1)
                              {
                                AmsterdamBorders$ContDuration[i] <- 15
                                if(AmsterdamBorders$NW_Frontier14[i] == 1)
                                {
                                  AmsterdamBorders$ContDuration[i] <- 16
                                  if(AmsterdamBorders$NW_Frontier15[i] == 1)
                                  {
                                    AmsterdamBorders$ContDuration[i] <- 17
                                    if(AmsterdamBorders$NW_Frontier16[i] == 1)
                                    {
                                      AmsterdamBorders$ContDuration[i] <- 18
                                      if(AmsterdamBorders$NW_Frontier17[i] == 1)
                                      {
                                        AmsterdamBorders$ContDuration[i] <- 19
                                        if(AmsterdamBorders$NW_Frontier18[i] == 1)
                                        {
                                          AmsterdamBorders$ContDuration[i] <- 20
                                          if(AmsterdamBorders$NW_Frontier19[i] == 1)
                                          {
                                            AmsterdamBorders$ContDuration[i] <- 21
                                            if(AmsterdamBorders$NW_Frontier20[i] == 1)
                                            {
                                              AmsterdamBorders$ContDuration[i] <- 22
                                              if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                              {
                                                AmsterdamBorders$ContDuration[i] <- 23
                                                
                                              }
                                              else 
                                              {
                                                AmsterdamBorders$ContDuration[i] <- 22
                                              }
                                            }
                                            else 
                                            {
                                              AmsterdamBorders$ContDuration[i] <- 21
                                            }
                                          }
                                          else 
                                          {
                                            AmsterdamBorders$ContDuration[i] <- 20
                                          }
                                        }
                                        else 
                                        {
                                          AmsterdamBorders$ContDuration[i] <- 19
                                        }
                                      }
                                      else 
                                      {
                                        AmsterdamBorders$ContDuration[i] <- 18
                                      }
                                    }
                                    else 
                                    {
                                      AmsterdamBorders$ContDuration[i] <- 17
                                    }
                                  }
                                  else 
                                  {
                                    AmsterdamBorders$ContDuration[i] <- 16
                                  }
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuration[i] <-  15
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration[i] <- 7
                }
              }
              else
              {
                AmsterdamBorders$ContDuration[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration[i] <- 5
            }
          }
          else
          {
            AmsterdamBorders$ContDuration[i] <- 4
          }
        }
        else
        {
          AmsterdamBorders$ContDuration[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration[i] <- 2
      }
    }
    else
    {
      AmsterdamBorders$ContDuration[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration[i] <- 0
  }
  
 }

 AmsterdamBorders$ContDuration2000 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {if(AmsterdamBorders$NW_Frontier00[i] == 1)
 {
  AmsterdamBorders$ContDuration2000[i] <- 1
  if(AmsterdamBorders$NW_Frontier01[i] == 1)
  {
    AmsterdamBorders$ContDuration2000[i] <- 2
    if(AmsterdamBorders$NW_Frontier02[i] == 1)
    {
      AmsterdamBorders$ContDuration2000[i] <- 3
      if(AmsterdamBorders$NW_Frontier03[i] == 1)
      {
        AmsterdamBorders$ContDuration2000[i] <- 4
        if(AmsterdamBorders$NW_Frontier04[i] == 1)
        {
          AmsterdamBorders$ContDuration2000[i] <- 5
          if(AmsterdamBorders$NW_Frontier05[i] == 1)
          {
            AmsterdamBorders$ContDuration2000[i] <- 6
            if(AmsterdamBorders$NW_Frontier06[i] == 1)
            {
              AmsterdamBorders$ContDuration2000[i] <- 7
              if(AmsterdamBorders$NW_Frontier07[i] == 1)
              {
                AmsterdamBorders$ContDuration2000[i] <- 8
                if(AmsterdamBorders$NW_Frontier08[i] == 1)
                {
                  AmsterdamBorders$ContDuration2000[i] <- 9
                  if(AmsterdamBorders$NW_Frontier09[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2000[i] <- 10
                    if(AmsterdamBorders$NW_Frontier10[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2000[i] <- 11
                      if(AmsterdamBorders$NW_Frontier11[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2000[i] <- 12
                        if(AmsterdamBorders$NW_Frontier12[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2000[i] <- 13
                          if(AmsterdamBorders$NW_Frontier13[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2000[i] <- 14
                            if(AmsterdamBorders$NW_Frontier14[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2000[i] <- 15
                              if(AmsterdamBorders$NW_Frontier15[i] == 1)
                              {
                                AmsterdamBorders$ContDuration2000[i] <- 16
                                if(AmsterdamBorders$NW_Frontier16[i] == 1)
                                {
                                  AmsterdamBorders$ContDuration2000[i] <- 17
                                  if(AmsterdamBorders$NW_Frontier17[i] == 1)
                                  {
                                    AmsterdamBorders$ContDuration2000[i] <- 18
                                    if(AmsterdamBorders$NW_Frontier18[i] == 1)
                                    {
                                      AmsterdamBorders$ContDuration2000[i] <- 19
                                      if(AmsterdamBorders$NW_Frontier19[i] == 1)
                                      {
                                        AmsterdamBorders$ContDuration2000[i] <- 20
                                        if(AmsterdamBorders$NW_Frontier20[i] == 1)
                                        {
                                          AmsterdamBorders$ContDuration2000[i] <- 21
                                          if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                          {
                                            AmsterdamBorders$ContDuration2000[i] <- 22
                                            
                                          }
                                          else 
                                          {
                                            AmsterdamBorders$ContDuration2000[i] <- 21
                                          }
                                        }
                                        else 
                                        {
                                          AmsterdamBorders$ContDuration2000[i] <- 20
                                        }
                                      }
                                      else 
                                      {
                                        AmsterdamBorders$ContDuration2000[i] <- 19
                                      }
                                    }
                                    else 
                                    {
                                      AmsterdamBorders$ContDuration2000[i] <- 18
                                    }
                                  }
                                  else 
                                  {
                                    AmsterdamBorders$ContDuration2000[i] <- 17
                                  }
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuration2000[i] <- 16
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration2000[i] <- 15
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2000[i] <- 14
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2000[i] <- 13
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2000[i] <- 12
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2000[i] <- 11
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2000[i] <- 10
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2000[i] <- 9
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2000[i] <- 8
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2000[i] <- 7
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2000[i] <- 6
            }
          }
          else
          {
            AmsterdamBorders$ContDuration2000[i] <- 5
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2000[i] <- 4
        }
      }
      else
      {
        AmsterdamBorders$ContDuration2000[i] <- 3
      }
    }
    else
    {
      AmsterdamBorders$ContDuration2000[i] <- 2
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2000[i] <- 1
  }
 }
  else 
  {
    AmsterdamBorders$ContDuration2000[i] <- 0
  }
  
 }

 AmsterdamBorders$ContDuration2001 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier01[i] == 1)
  {
    AmsterdamBorders$ContDuration2001[i] <- 1
    if(AmsterdamBorders$NW_Frontier02[i] == 1)
    {
      AmsterdamBorders$ContDuration2001[i] <- 2
      if(AmsterdamBorders$NW_Frontier03[i] == 1)
      {
        AmsterdamBorders$ContDuration2001[i] <- 3
        if(AmsterdamBorders$NW_Frontier04[i] == 1)
        {
          AmsterdamBorders$ContDuration2001[i] <- 4
          if(AmsterdamBorders$NW_Frontier05[i] == 1)
          {
            AmsterdamBorders$ContDuration2001[i] <- 5
            if(AmsterdamBorders$NW_Frontier06[i] == 1)
            {
              AmsterdamBorders$ContDuration2001[i] <- 6
              if(AmsterdamBorders$NW_Frontier07[i] == 1)
              {
                AmsterdamBorders$ContDuration2001[i] <- 7
                if(AmsterdamBorders$NW_Frontier08[i] == 1)
                {
                  AmsterdamBorders$ContDuration2001[i] <- 8
                  if(AmsterdamBorders$NW_Frontier09[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2001[i] <- 9
                    if(AmsterdamBorders$NW_Frontier10[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2001[i] <- 10
                      if(AmsterdamBorders$NW_Frontier11[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2001[i] <- 11
                        if(AmsterdamBorders$NW_Frontier12[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2001[i] <- 12
                          if(AmsterdamBorders$NW_Frontier13[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2001[i] <- 13
                            if(AmsterdamBorders$NW_Frontier14[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2001[i] <- 14
                              if(AmsterdamBorders$NW_Frontier15[i] == 1)
                              {
                                AmsterdamBorders$ContDuration2001[i] <- 15
                                if(AmsterdamBorders$NW_Frontier16[i] == 1)
                                {
                                  AmsterdamBorders$ContDuration2001[i] <- 16
                                  if(AmsterdamBorders$NW_Frontier17[i] == 1)
                                  {
                                    AmsterdamBorders$ContDuration2001[i] <- 17
                                    if(AmsterdamBorders$NW_Frontier18[i] == 1)
                                    {
                                      AmsterdamBorders$ContDuration2001[i] <- 18
                                      if(AmsterdamBorders$NW_Frontier19[i] == 1)
                                      {
                                        AmsterdamBorders$ContDuration2001[i] <- 19
                                        if(AmsterdamBorders$NW_Frontier20[i] == 1)
                                        {
                                          AmsterdamBorders$ContDuration2001[i] <- 20
                                          if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                          {
                                            AmsterdamBorders$ContDuration2001[i] <- 21
                                            
                                          }
                                          else 
                                          {
                                            AmsterdamBorders$ContDuration2001[i] <- 20
                                          }
                                        }
                                        else 
                                        {
                                          AmsterdamBorders$ContDuration2001[i] <- 19
                                        }
                                      }
                                      else 
                                      {
                                        AmsterdamBorders$ContDuration2001[i] <- 18
                                      }
                                    }
                                    else 
                                    {
                                      AmsterdamBorders$ContDuration2001[i] <- 17
                                    }
                                  }
                                  else 
                                  {
                                    AmsterdamBorders$ContDuration2001[i] <- 16
                                  }
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuration2001[i] <- 15
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration2001[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2001[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2001[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2001[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2001[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2001[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2001[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2001[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2001[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2001[i] <- 5
            }
          }
          else
          {
            AmsterdamBorders$ContDuration2001[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2001[i] <- 3
        }
      }
      else
      {
        AmsterdamBorders$ContDuration2001[i] <- 2
      }
    }
    else
    {
      AmsterdamBorders$ContDuration2001[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2001[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2002 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier02[i] == 1)
  {
    AmsterdamBorders$ContDuration2002[i] <- 1 
    if(AmsterdamBorders$NW_Frontier03[i] == 1)
    {
      AmsterdamBorders$ContDuration2002[i] <- 2
      if(AmsterdamBorders$NW_Frontier04[i] == 1)
      {
        AmsterdamBorders$ContDuration2002[i] <- 3
        if(AmsterdamBorders$NW_Frontier05[i] == 1)
        {
          AmsterdamBorders$ContDuration2002[i] <- 4
          if(AmsterdamBorders$NW_Frontier06[i] == 1)
          {
            AmsterdamBorders$ContDuration2002[i] <- 5
            if(AmsterdamBorders$NW_Frontier07[i] == 1)
            {
              AmsterdamBorders$ContDuration2002[i] <- 6
              if(AmsterdamBorders$NW_Frontier08[i] == 1)
              {
                AmsterdamBorders$ContDuration2002[i] <- 7
                if(AmsterdamBorders$NW_Frontier09[i] == 1)
                {
                  AmsterdamBorders$ContDuration2002[i] <- 8
                  if(AmsterdamBorders$NW_Frontier10[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2002[i] <- 9
                    if(AmsterdamBorders$NW_Frontier11[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2002[i] <- 10
                      if(AmsterdamBorders$NW_Frontier12[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2002[i] <- 11
                        if(AmsterdamBorders$NW_Frontier13[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2002[i] <- 12
                          if(AmsterdamBorders$NW_Frontier14[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2002[i] <- 13
                            if(AmsterdamBorders$NW_Frontier15[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2002[i] <- 14
                              if(AmsterdamBorders$NW_Frontier16[i] == 1)
                              {
                                AmsterdamBorders$ContDuration2002[i] <- 15
                                if(AmsterdamBorders$NW_Frontier17[i] == 1)
                                {
                                  AmsterdamBorders$ContDuration2002[i] <- 16
                                  if(AmsterdamBorders$NW_Frontier18[i] == 1)
                                  {
                                    AmsterdamBorders$ContDuration2002[i] <- 17
                                    if(AmsterdamBorders$NW_Frontier19[i] == 1)
                                    {
                                      AmsterdamBorders$ContDuration2002[i] <- 18
                                      if(AmsterdamBorders$NW_Frontier20[i] == 1)
                                      {
                                        AmsterdamBorders$ContDuration2002[i] <- 19
                                        if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                        {
                                          AmsterdamBorders$ContDuration2002[i] <- 20
                                          
                                        }
                                        else 
                                        {
                                          AmsterdamBorders$ContDuration2002[i] <- 19
                                        }
                                      }
                                      else 
                                      {
                                        AmsterdamBorders$ContDuration2002[i] <- 18
                                      }
                                    }
                                    else 
                                    {
                                      AmsterdamBorders$ContDuration2002[i] <- 17
                                    }
                                  }
                                  else 
                                  {
                                    AmsterdamBorders$ContDuration2002[i] <- 16
                                  }
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuration2002[i] <- 15
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration2002[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2002[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2002[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2002[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2002[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2002[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2002[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2002[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2002[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2002[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2002[i] <- 4
          }
        }
        else
        {
          AmsterdamBorders$ContDuration2002[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2002[i] <- 2
      }
    }
    else
    {
      AmsterdamBorders$ContDuration2002[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2002[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2003 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier03[i] == 1)
  {
    AmsterdamBorders$ContDuration2003[i] <- 1
    if(AmsterdamBorders$NW_Frontier04[i] == 1)
    {
      AmsterdamBorders$ContDuration2003[i] <- 2
      if(AmsterdamBorders$NW_Frontier05[i] == 1)
      {
        AmsterdamBorders$ContDuration2003[i] <- 3
        if(AmsterdamBorders$NW_Frontier06[i] == 1)
        {
          AmsterdamBorders$ContDuration2003[i] <- 4
          if(AmsterdamBorders$NW_Frontier07[i] == 1)
          {
            AmsterdamBorders$ContDuration2003[i] <- 5
            if(AmsterdamBorders$NW_Frontier08[i] == 1)
            {
              AmsterdamBorders$ContDuration2003[i] <- 6
              if(AmsterdamBorders$NW_Frontier09[i] == 1)
              {
                AmsterdamBorders$ContDuration2003[i] <- 7
                if(AmsterdamBorders$NW_Frontier10[i] == 1)
                {
                  AmsterdamBorders$ContDuration2003[i] <- 8
                  if(AmsterdamBorders$NW_Frontier11[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2003[i] <- 9
                    if(AmsterdamBorders$NW_Frontier12[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2003[i] <- 10
                      if(AmsterdamBorders$NW_Frontier13[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2003[i] <- 11
                        if(AmsterdamBorders$NW_Frontier14[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2003[i] <- 12
                          if(AmsterdamBorders$NW_Frontier15[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2003[i] <- 13
                            if(AmsterdamBorders$NW_Frontier16[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2003[i] <- 14
                              if(AmsterdamBorders$NW_Frontier17[i] == 1)
                              {
                                AmsterdamBorders$ContDuration2003[i] <- 15
                                if(AmsterdamBorders$NW_Frontier18[i] == 1)
                                {
                                  AmsterdamBorders$ContDuration2003[i] <- 16
                                  if(AmsterdamBorders$NW_Frontier19[i] == 1)
                                  {
                                    AmsterdamBorders$ContDuration2003[i] <- 17
                                    if(AmsterdamBorders$NW_Frontier20[i] == 1)
                                    {
                                      AmsterdamBorders$ContDuration2003[i] <- 18
                                      if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                      {
                                        AmsterdamBorders$ContDuration2003[i] <- 19
                                        
                                      }
                                      else 
                                      {
                                        AmsterdamBorders$ContDuration2003[i] <- 18
                                      }
                                    }
                                    else 
                                    {
                                      AmsterdamBorders$ContDuration2003[i] <- 17
                                    }
                                  }
                                  else 
                                  {
                                    AmsterdamBorders$ContDuration2003[i] <- 16
                                  }
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuration2003[i] <- 15
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration2003[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2003[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2003[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2003[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2003[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2003[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2003[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2003[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2003[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2003[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2003[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2003[i] <- 3
        }
      }
      else
      {
        AmsterdamBorders$ContDuration2003[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2003[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2003[i] <- 0
  }
 }

 AmsterdamBorders$ContDuratio2004 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier04[i] == 1)
  {
    AmsterdamBorders$ContDuratio2004[i] <- 1
    if(AmsterdamBorders$NW_Frontier05[i] == 1)
    {
      AmsterdamBorders$ContDuratio2004[i] <- 2
      if(AmsterdamBorders$NW_Frontier06[i] == 1)
      {
        AmsterdamBorders$ContDuratio2004[i] <- 3
        if(AmsterdamBorders$NW_Frontier07[i] == 1)
        {
          AmsterdamBorders$ContDuratio2004[i] <- 4
          if(AmsterdamBorders$NW_Frontier08[i] == 1)
          {
            AmsterdamBorders$ContDuratio2004[i] <- 5
            if(AmsterdamBorders$NW_Frontier09[i] == 1)
            {
              AmsterdamBorders$ContDuratio2004[i] <- 6
              if(AmsterdamBorders$NW_Frontier10[i] == 1)
              {
                AmsterdamBorders$ContDuratio2004[i] <- 7
                if(AmsterdamBorders$NW_Frontier11[i] == 1)
                {
                  AmsterdamBorders$ContDuratio2004[i] <- 8
                  if(AmsterdamBorders$NW_Frontier12[i] == 1)
                  {
                    AmsterdamBorders$ContDuratio2004[i] <- 9
                    if(AmsterdamBorders$NW_Frontier13[i] == 1)
                    {
                      AmsterdamBorders$ContDuratio2004[i] <- 10
                      if(AmsterdamBorders$NW_Frontier14[i] == 1)
                      {
                        AmsterdamBorders$ContDuratio2004[i] <- 11
                        if(AmsterdamBorders$NW_Frontier15[i] == 1)
                        {
                          AmsterdamBorders$ContDuratio2004[i] <- 12
                          if(AmsterdamBorders$NW_Frontier16[i] == 1)
                          {
                            AmsterdamBorders$ContDuratio2004[i] <- 13
                            if(AmsterdamBorders$NW_Frontier17[i] == 1)
                            {
                              AmsterdamBorders$ContDuratio2004[i] <- 14
                              if(AmsterdamBorders$NW_Frontier18[i] == 1)
                              {
                                AmsterdamBorders$ContDuratio2004[i] <- 15
                                if(AmsterdamBorders$NW_Frontier19[i] == 1)
                                {
                                  AmsterdamBorders$ContDuratio2004[i] <- 16
                                  if(AmsterdamBorders$NW_Frontier20[i] == 1)
                                  {
                                    AmsterdamBorders$ContDuratio2004[i] <- 17
                                    if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                    {
                                      AmsterdamBorders$ContDuratio2004[i] <- 18
                                      
                                    }
                                    else 
                                    {
                                      AmsterdamBorders$ContDuratio2004[i] <- 17
                                    }
                                  }
                                  else 
                                  {
                                    AmsterdamBorders$ContDuratio2004[i] <- 16
                                  }
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuratio2004[i] <- 15
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuratio2004[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuratio2004[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuratio2004[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuratio2004[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuratio2004[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuratio2004[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuratio2004[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuratio2004[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuratio2004[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuratio2004[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuratio2004[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuratio2004[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuratio2004[i] <- 2
      }
    }
    else
    {
      AmsterdamBorders$ContDuratio2004[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuratio2004[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2005<- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier05[i] == 1)
  {
    AmsterdamBorders$ContDuration2005[i] <- 1
    if(AmsterdamBorders$NW_Frontier06[i] == 1)
    {
      AmsterdamBorders$ContDuration2005[i] <- 2
      if(AmsterdamBorders$NW_Frontier07[i] == 1)
      {
        AmsterdamBorders$ContDuration2005[i] <- 3
        if(AmsterdamBorders$NW_Frontier08[i] == 1)
        {
          AmsterdamBorders$ContDuration2005[i] <- 4
          if(AmsterdamBorders$NW_Frontier09[i] == 1)
          {
            AmsterdamBorders$ContDuration2005[i] <- 5
            if(AmsterdamBorders$NW_Frontier10[i] == 1)
            {
              AmsterdamBorders$ContDuration2005[i] <- 6
              if(AmsterdamBorders$NW_Frontier11[i] == 1)
              {
                AmsterdamBorders$ContDuration2005[i] <- 7
                if(AmsterdamBorders$NW_Frontier12[i] == 1)
                {
                  AmsterdamBorders$ContDuration2005[i] <- 8
                  if(AmsterdamBorders$NW_Frontier13[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2005[i] <- 9
                    if(AmsterdamBorders$NW_Frontier14[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2005[i] <- 10
                      if(AmsterdamBorders$NW_Frontier15[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2005[i] <- 11
                        if(AmsterdamBorders$NW_Frontier16[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2005[i] <- 12
                          if(AmsterdamBorders$NW_Frontier17[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2005[i] <- 13
                            if(AmsterdamBorders$NW_Frontier18[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2005[i] <- 14
                              if(AmsterdamBorders$NW_Frontier19[i] == 1)
                              {
                                AmsterdamBorders$ContDuration2005[i] <- 15
                                if(AmsterdamBorders$NW_Frontier20[i] == 1)
                                {
                                  AmsterdamBorders$ContDuration2005[i] <- 16
                                  if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                  {
                                    AmsterdamBorders$ContDuration2005[i] <- 17
                                    
                                  }
                                  else 
                                  {
                                    AmsterdamBorders$ContDuration2005[i] <- 16
                                  }
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuration2005[i] <- 15
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration2005[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2005[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2005[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2005[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2005[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2005[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2005[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2005[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2005[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2005[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2005[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2005[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2005[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2005[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2005[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2006 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier06[i] == 1)
  {
    AmsterdamBorders$ContDuration2006[i] <- 1
    if(AmsterdamBorders$NW_Frontier07[i] == 1)
    {
      AmsterdamBorders$ContDuration2006[i] <- 2
      if(AmsterdamBorders$NW_Frontier08[i] == 1)
      {
        AmsterdamBorders$ContDuration2006[i] <- 3
        if(AmsterdamBorders$NW_Frontier09[i] == 1)
        {
          AmsterdamBorders$ContDuration2006[i] <- 4
          if(AmsterdamBorders$NW_Frontier10[i] == 1)
          {
            AmsterdamBorders$ContDuration2006[i] <- 5
            if(AmsterdamBorders$NW_Frontier11[i] == 1)
            {
              AmsterdamBorders$ContDuration2006[i] <- 6
              if(AmsterdamBorders$NW_Frontier12[i] == 1)
              {
                AmsterdamBorders$ContDuration2006[i] <- 7
                if(AmsterdamBorders$NW_Frontier13[i] == 1)
                {
                  AmsterdamBorders$ContDuration2006[i] <- 8
                  if(AmsterdamBorders$NW_Frontier14[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2006[i] <- 9
                    if(AmsterdamBorders$NW_Frontier15[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2006[i] <- 10
                      if(AmsterdamBorders$NW_Frontier16[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2006[i] <- 11
                        if(AmsterdamBorders$NW_Frontier17[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2006[i] <- 12
                          if(AmsterdamBorders$NW_Frontier18[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2006[i] <- 13
                            if(AmsterdamBorders$NW_Frontier19[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2006[i] <- 14
                              if(AmsterdamBorders$NW_Frontier20[i] == 1)
                              {
                                AmsterdamBorders$ContDuration2006[i] <- 15
                                if(AmsterdamBorders$NW_Frontier21[i] == 1)
                                {
                                  AmsterdamBorders$ContDuration2006[i] <- 16
                                  
                                }
                                else 
                                {
                                  AmsterdamBorders$ContDuration2006[i] <- 15
                                }
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration2006[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2006[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2006[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2006[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2006[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2006[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2006[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2006[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2006[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2006[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2006[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2006[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2006[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2006[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2006[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2007 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier07[i] == 1)
  {
    AmsterdamBorders$ContDuration2007[i] <- 1
    if(AmsterdamBorders$NW_Frontier08[i] == 1)
    {
      AmsterdamBorders$ContDuration2007[i] <- 2
      if(AmsterdamBorders$NW_Frontier09[i] == 1)
      {
        AmsterdamBorders$ContDuration2007[i] <- 3
        if(AmsterdamBorders$NW_Frontier10[i] == 1)
        {
          AmsterdamBorders$ContDuration2007[i] <- 4
          if(AmsterdamBorders$NW_Frontier11[i] == 1)
          {
            AmsterdamBorders$ContDuration2007[i] <- 5
            if(AmsterdamBorders$NW_Frontier12[i] == 1)
            {
              AmsterdamBorders$ContDuration2007[i] <- 6
              if(AmsterdamBorders$NW_Frontier13[i] == 1)
              {
                AmsterdamBorders$ContDuration2007[i] <- 7
                if(AmsterdamBorders$NW_Frontier14[i] == 1)
                {
                  AmsterdamBorders$ContDuration2007[i] <- 8
                  if(AmsterdamBorders$NW_Frontier15[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2007[i] <- 9
                    if(AmsterdamBorders$NW_Frontier16[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2007[i] <- 10
                      if(AmsterdamBorders$NW_Frontier17[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2007[i] <- 11
                        if(AmsterdamBorders$NW_Frontier18[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2007[i] <- 12
                          if(AmsterdamBorders$NW_Frontier19[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2007[i] <- 13
                            if(AmsterdamBorders$NW_Frontier20[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2007[i] <- 14
                              if(AmsterdamBorders$NW_Frontier21[i] == 1)
                              {
                                AmsterdamBorders$ContDuration2007[i] <- 15
                                
                              }
                              else 
                              {
                                AmsterdamBorders$ContDuration2007[i] <- 14
                              }
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2007[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2007[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2007[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2007[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2007[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2007[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2007[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2007[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2007[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2007[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2007[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2007[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2007[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2007[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2008 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier08[i] == 1)
  {
    AmsterdamBorders$ContDuration2008[i] <- 1
    if(AmsterdamBorders$NW_Frontier09[i] == 1)
    {
      AmsterdamBorders$ContDuration2008[i] <- 2
      if(AmsterdamBorders$NW_Frontier10[i] == 1)
      {
        AmsterdamBorders$ContDuration2008[i] <- 3
        if(AmsterdamBorders$NW_Frontier11[i] == 1)
        {
          AmsterdamBorders$ContDuration2008[i] <- 4
          if(AmsterdamBorders$NW_Frontier12[i] == 1)
          {
            AmsterdamBorders$ContDuration2008[i] <- 5
            if(AmsterdamBorders$NW_Frontier13[i] == 1)
            {
              AmsterdamBorders$ContDuration2008[i] <- 6
              if(AmsterdamBorders$NW_Frontier14[i] == 1)
              {
                AmsterdamBorders$ContDuration2008[i] <- 7
                if(AmsterdamBorders$NW_Frontier15[i] == 1)
                {
                  AmsterdamBorders$ContDuration2008[i] <- 8
                  if(AmsterdamBorders$NW_Frontier16[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2008[i] <- 9
                    if(AmsterdamBorders$NW_Frontier17[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2008[i] <- 10
                      if(AmsterdamBorders$NW_Frontier18[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2008[i] <- 11
                        if(AmsterdamBorders$NW_Frontier19[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2008[i] <- 12
                          if(AmsterdamBorders$NW_Frontier20[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2008[i] <- 13
                            if(AmsterdamBorders$NW_Frontier21[i] == 1)
                            {
                              AmsterdamBorders$ContDuration2008[i] <- 14
                              
                            }
                            else 
                            {
                              AmsterdamBorders$ContDuration2008[i] <- 13
                            }
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2008[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2008[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2008[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2008[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2008[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2008[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2008[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2008[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2008[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2008[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2008[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2008[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2008[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2009 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier09[i] == 1)
  {
    AmsterdamBorders$ContDuration2009[i] <- 1
    if(AmsterdamBorders$NW_Frontier10[i] == 1)
    {
      AmsterdamBorders$ContDuration2009[i] <- 2
      if(AmsterdamBorders$NW_Frontier11[i] == 1)
      {
        AmsterdamBorders$ContDuration2009[i] <- 3
        if(AmsterdamBorders$NW_Frontier12[i] == 1)
        {
          AmsterdamBorders$ContDuration2009[i] <- 4
          if(AmsterdamBorders$NW_Frontier13[i] == 1)
          {
            AmsterdamBorders$ContDuration2009[i] <- 5
            if(AmsterdamBorders$NW_Frontier14[i] == 1)
            {
              AmsterdamBorders$ContDuration2009[i] <- 6
              if(AmsterdamBorders$NW_Frontier15[i] == 1)
              {
                AmsterdamBorders$ContDuration2009[i] <- 7
                if(AmsterdamBorders$NW_Frontier16[i] == 1)
                {
                  AmsterdamBorders$ContDuration2009[i] <- 8
                  if(AmsterdamBorders$NW_Frontier17[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2009[i] <- 9
                    if(AmsterdamBorders$NW_Frontier18[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2009[i] <- 10
                      if(AmsterdamBorders$NW_Frontier19[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2009[i] <- 11
                        if(AmsterdamBorders$NW_Frontier20[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2009[i] <- 12
                          if(AmsterdamBorders$NW_Frontier21[i] == 1)
                          {
                            AmsterdamBorders$ContDuration2009[i] <- 13
                            
                          }
                          else 
                          {
                            AmsterdamBorders$ContDuration2009[i] <- 12
                          }
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2009[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2009[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2009[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2009[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2009[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2009[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2009[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2009[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2009[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2009[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2009[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2009[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2010 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier10[i] == 1)
  {
    AmsterdamBorders$ContDuration2010[i] <- 1
    if(AmsterdamBorders$NW_Frontier11[i] == 1)
    {
      AmsterdamBorders$ContDuration2010[i] <- 2
      if(AmsterdamBorders$NW_Frontier12[i] == 1)
      {
        AmsterdamBorders$ContDuration2010[i] <- 3
        if(AmsterdamBorders$NW_Frontier13[i] == 1)
        {
          AmsterdamBorders$ContDuration2010[i] <- 4
          if(AmsterdamBorders$NW_Frontier14[i] == 1)
          {
            AmsterdamBorders$ContDuration2010[i] <- 5
            if(AmsterdamBorders$NW_Frontier15[i] == 1)
            {
              AmsterdamBorders$ContDuration2010[i] <- 6
              if(AmsterdamBorders$NW_Frontier16[i] == 1)
              {
                AmsterdamBorders$ContDuration2010[i] <- 7
                if(AmsterdamBorders$NW_Frontier17[i] == 1)
                {
                  AmsterdamBorders$ContDuration2010[i] <- 8
                  if(AmsterdamBorders$NW_Frontier18[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2010[i] <- 9
                    if(AmsterdamBorders$NW_Frontier19[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2010[i] <- 10
                      if(AmsterdamBorders$NW_Frontier20[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2010[i] <- 11
                        if(AmsterdamBorders$NW_Frontier21[i] == 1)
                        {
                          AmsterdamBorders$ContDuration2010[i] <- 12
                          
                        }
                        else 
                        {
                          AmsterdamBorders$ContDuration2010[i] <- 11
                        }
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2010[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2010[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2010[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2010[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2010[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2010[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2010[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2010[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2010[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2010[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2010[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2011 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier11[i] == 1)
  {
    AmsterdamBorders$ContDuration2011[i] <- 1
    if(AmsterdamBorders$NW_Frontier12[i] == 1)
    {
      AmsterdamBorders$ContDuration2011[i] <- 2
      if(AmsterdamBorders$NW_Frontier13[i] == 1)
      {
        AmsterdamBorders$ContDuration2011[i] <- 3
        if(AmsterdamBorders$NW_Frontier14[i] == 1)
        {
          AmsterdamBorders$ContDuration2011[i] <- 4
          if(AmsterdamBorders$NW_Frontier15[i] == 1)
          {
            AmsterdamBorders$ContDuration2011[i] <- 5
            if(AmsterdamBorders$NW_Frontier16[i] == 1)
            {
              AmsterdamBorders$ContDuration2011[i] <- 6
              if(AmsterdamBorders$NW_Frontier17[i] == 1)
              {
                AmsterdamBorders$ContDuration2011[i] <- 7
                if(AmsterdamBorders$NW_Frontier18[i] == 1)
                {
                  AmsterdamBorders$ContDuration2011[i] <- 8
                  if(AmsterdamBorders$NW_Frontier19[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2011[i] <- 9
                    if(AmsterdamBorders$NW_Frontier20[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2011[i] <- 10
                      if(AmsterdamBorders$NW_Frontier21[i] == 1)
                      {
                        AmsterdamBorders$ContDuration2011[i] <- 11
                        
                      }
                      else 
                      {
                        AmsterdamBorders$ContDuration2011[i] <- 10
                      }
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2011[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2011[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2011[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2011[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2011[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2011[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2011[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2011[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2011[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2011[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2012 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier12[i] == 1)
  {
    AmsterdamBorders$ContDuration2012[i] <- 1
    if(AmsterdamBorders$NW_Frontier13[i] == 1)
    {
      AmsterdamBorders$ContDuration2012[i] <- 2
      if(AmsterdamBorders$NW_Frontier14[i] == 1)
      {
        AmsterdamBorders$ContDuration2012[i] <- 3
        if(AmsterdamBorders$NW_Frontier15[i] == 1)
        {
          AmsterdamBorders$ContDuration2012[i] <- 4
          if(AmsterdamBorders$NW_Frontier16[i] == 1)
          {
            AmsterdamBorders$ContDuration2012[i] <- 5
            if(AmsterdamBorders$NW_Frontier17[i] == 1)
            {
              AmsterdamBorders$ContDuration2012[i] <- 6
              if(AmsterdamBorders$NW_Frontier18[i] == 1)
              {
                AmsterdamBorders$ContDuration2012[i] <- 7
                if(AmsterdamBorders$NW_Frontier19[i] == 1)
                {
                  AmsterdamBorders$ContDuration2012[i] <- 8
                  if(AmsterdamBorders$NW_Frontier20[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2012[i] <- 9
                    if(AmsterdamBorders$NW_Frontier21[i] == 1)
                    {
                      AmsterdamBorders$ContDuration2012[i] <- 10
                      
                    }
                    else 
                    {
                      AmsterdamBorders$ContDuration2012[i] <- 9
                    }
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2012[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2012[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2012[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2012[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2012[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2012[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2012[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2012[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2012[i] <- 0
  }
  
 }

 AmsterdamBorders$ContDuration2013 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier13[i] == 1)
  {
    AmsterdamBorders$ContDuration2013[i] <- 1
    if(AmsterdamBorders$NW_Frontier14[i] == 1)
    {
      AmsterdamBorders$ContDuration2013[i] <- 2
      if(AmsterdamBorders$NW_Frontier15[i] == 1)
      {
        AmsterdamBorders$ContDuration2013[i] <- 3
        if(AmsterdamBorders$NW_Frontier16[i] == 1)
        {
          AmsterdamBorders$ContDuration2013[i] <- 4
          if(AmsterdamBorders$NW_Frontier17[i] == 1)
          {
            AmsterdamBorders$ContDuration2013[i] <- 5
            if(AmsterdamBorders$NW_Frontier18[i] == 1)
            {
              AmsterdamBorders$ContDuration2013[i] <- 6
              if(AmsterdamBorders$NW_Frontier19[i] == 1)
              {
                AmsterdamBorders$ContDuration2013[i] <- 7
                if(AmsterdamBorders$NW_Frontier20[i] == 1)
                {
                  AmsterdamBorders$ContDuration2013[i] <- 8
                  if(AmsterdamBorders$NW_Frontier21[i] == 1)
                  {
                    AmsterdamBorders$ContDuration2013[i] <- 9
                    
                  }
                  else 
                  {
                    AmsterdamBorders$ContDuration2013[i] <- 8
                  }
                }
                else 
                {
                  AmsterdamBorders$ContDuration2013[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2013[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2013[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2013[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2013[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2013[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2013[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2013[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2014 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier14[i] == 1)
  {
    AmsterdamBorders$ContDuration2014[i] <- 1
    if(AmsterdamBorders$NW_Frontier15[i] == 1)
    {
      AmsterdamBorders$ContDuration2014[i] <- 2
      if(AmsterdamBorders$NW_Frontier16[i] == 1)
      {
        AmsterdamBorders$ContDuration2014[i] <- 3
        if(AmsterdamBorders$NW_Frontier17[i] == 1)
        {
          AmsterdamBorders$ContDuration2014[i] <- 4
          if(AmsterdamBorders$NW_Frontier18[i] == 1)
          {
            AmsterdamBorders$ContDuration2014[i] <- 5
            if(AmsterdamBorders$NW_Frontier19[i] == 1)
            {
              AmsterdamBorders$ContDuration2014[i] <- 6
              if(AmsterdamBorders$NW_Frontier20[i] == 1)
              {
                AmsterdamBorders$ContDuration2014[i] <- 7
                if(AmsterdamBorders$NW_Frontier21[i] == 1)
                {
                  AmsterdamBorders$ContDuration2014[i] <- 8
                  
                }
                else 
                {
                  AmsterdamBorders$ContDuration2014[i] <- 7
                }
              }
              else 
              {
                AmsterdamBorders$ContDuration2014[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2014[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2014[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2014[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2014[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2014[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2014[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2015 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier15[i] == 1)
  {
    AmsterdamBorders$ContDuration2015[i] <- 1
    if(AmsterdamBorders$NW_Frontier16[i] == 1)
    {
      AmsterdamBorders$ContDuration2015[i] <- 2
      if(AmsterdamBorders$NW_Frontier17[i] == 1)
      {
        AmsterdamBorders$ContDuration2015[i] <- 3
        if(AmsterdamBorders$NW_Frontier18[i] == 1)
        {
          AmsterdamBorders$ContDuration2015[i] <- 4
          if(AmsterdamBorders$NW_Frontier19[i] == 1)
          {
            AmsterdamBorders$ContDuration2015[i] <- 5
            if(AmsterdamBorders$NW_Frontier20[i] == 1)
            {
              AmsterdamBorders$ContDuration2015[i] <- 6
              if(AmsterdamBorders$NW_Frontier21[i] == 1)
              {
                AmsterdamBorders$ContDuration2015[i] <- 7
                
              }
              else 
              {
                AmsterdamBorders$ContDuration2015[i] <- 6
              }
            }
            else 
            {
              AmsterdamBorders$ContDuration2015[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2015[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2015[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2015[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2015[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2015[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2016 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier16[i] == 1)
  {
    AmsterdamBorders$ContDuration2016[i] <- 1
    if(AmsterdamBorders$NW_Frontier17[i] == 1)
    {
      AmsterdamBorders$ContDuration2016[i] <- 2
      if(AmsterdamBorders$NW_Frontier18[i] == 1)
      {
        AmsterdamBorders$ContDuration2016[i] <- 3
        if(AmsterdamBorders$NW_Frontier19[i] == 1)
        {
          AmsterdamBorders$ContDuration2016[i] <- 4
          if(AmsterdamBorders$NW_Frontier20[i] == 1)
          {
            AmsterdamBorders$ContDuration2016[i] <- 5
            if(AmsterdamBorders$NW_Frontier21[i] == 1)
            {
              AmsterdamBorders$ContDuration2016[i] <- 6
              
            }
            else 
            {
              AmsterdamBorders$ContDuration2016[i] <- 5
            }
          }
          else 
          {
            AmsterdamBorders$ContDuration2016[i] <-4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2016[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2016[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2016[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2016[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2017 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier17[i] == 1)
  {
    AmsterdamBorders$ContDuration2017[i] <- 1
    if(AmsterdamBorders$NW_Frontier18[i] == 1)
    {
      AmsterdamBorders$ContDuration2017[i] <- 2
      if(AmsterdamBorders$NW_Frontier19[i] == 1)
      {
        AmsterdamBorders$ContDuration2017[i] <- 3
        if(AmsterdamBorders$NW_Frontier20[i] == 1)
        {
          AmsterdamBorders$ContDuration2017[i] <- 4
          if(AmsterdamBorders$NW_Frontier21[i] == 1)
          {
            AmsterdamBorders$ContDuration2017[i] <- 5
            
          }
          else 
          {
            AmsterdamBorders$ContDuration2017[i] <- 4
          }
        }
        else 
        {
          AmsterdamBorders$ContDuration2017[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2017[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2017[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2017[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2018 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier18[i] == 1)
  {
    AmsterdamBorders$ContDuration2018[i] <- 1
    if(AmsterdamBorders$NW_Frontier19[i] == 1)
    {
      AmsterdamBorders$ContDuration2018[i] <- 2
      if(AmsterdamBorders$NW_Frontier20[i] == 1)
      {
        AmsterdamBorders$ContDuration2018[i] <- 3
        if(AmsterdamBorders$NW_Frontier21[i] == 1)
        {
          AmsterdamBorders$ContDuration2018[i] <- 4
          
        }
        else 
        {
          AmsterdamBorders$ContDuration2018[i] <- 3
        }
      }
      else 
      {
        AmsterdamBorders$ContDuration2018[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2018[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2018[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2019 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier19[i] == 1)
  {
    AmsterdamBorders$ContDuration2019[i] <- 1
    if(AmsterdamBorders$NW_Frontier20[i] == 1)
    {
      AmsterdamBorders$ContDuration2019[i] <- 2
      if(AmsterdamBorders$NW_Frontier21[i] == 1)
      {
        AmsterdamBorders$ContDuration2019[i] <- 3
        
      }
      else 
      {
        AmsterdamBorders$ContDuration2019[i] <- 2
      }
    }
    else 
    {
      AmsterdamBorders$ContDuration2019[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2019[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2020 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier20[i] == 1)
  {
    AmsterdamBorders$ContDuration2020[i] <- 1
    if(AmsterdamBorders$NW_Frontier21[i] == 1)
    {
      AmsterdamBorders$ContDuration2020[i] <- 2
      
    }
    else 
    {
      AmsterdamBorders$ContDuration2020[i] <- 1
    }
  }
  else 
  {
    AmsterdamBorders$ContDuration2020[i] <- 0
  }
 }

 AmsterdamBorders$ContDuration2021 <- 0
 for (i in 1:nrow(AmsterdamBorders))
 {
  if(AmsterdamBorders$NW_Frontier21[i] == 1)
  {
    AmsterdamBorders$ContDuration2021[i] <- 1
    
  }
  else 
  {
    AmsterdamBorders$ContDuration2021[i] <- 0
  }
 }
 ## Longest continuous duration

 Max <- pmax(AmsterdamBorders$ContDuration, AmsterdamBorders$ContDuration2000)

 AmsterdamBorders$MaxContDuration <- pmax(AmsterdamBorders$ContDuration, AmsterdamBorders$ContDuration2000,
                                     AmsterdamBorders$ContDuration2001, AmsterdamBorders$ContDuration2002,
                                     AmsterdamBorders$ContDuration2003, AmsterdamBorders$ContDuratio2004,
                                     AmsterdamBorders$ContDuration2005, AmsterdamBorders$ContDuration2006,
                                     AmsterdamBorders$ContDuration2007, AmsterdamBorders$ContDuration2008,
                                     AmsterdamBorders$ContDuration2009, AmsterdamBorders$ContDuration2010,
                                     AmsterdamBorders$ContDuration2011, AmsterdamBorders$ContDuration2012,
                                     AmsterdamBorders$ContDuration2013, AmsterdamBorders$ContDuration2014,
                                     AmsterdamBorders$ContDuration2015, AmsterdamBorders$ContDuration2016,
                                     AmsterdamBorders$ContDuration2017, AmsterdamBorders$ContDuration2018,
                                     AmsterdamBorders$ContDuration2019, AmsterdamBorders$ContDuration2020,
                                     AmsterdamBorders$ContDuration2021)


 AmsterdamBorders$PercentageDuration <- AmsterdamBorders$Duration/AmsterdamBorders$TotalBorderDuration
 AmsterdamBorders$PercentageContinuousDuration <- AmsterdamBorders$MaxContDuration/AmsterdamBorders$TotalBorderDuration

 write.xlsx(AmsterdamBorders, "Amsterdam L + M NW Duration.xlsx")



 