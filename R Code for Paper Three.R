 ##### R Code  for Mini Paper ####
 setwd("H:/Eleanor/Social Frontiers")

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
 
#### Loading Datasets #### 
 Hague_Edges <- read_sf("Hague_Edges.shp")
 Hague_1999 <- read_sf("Hague_1999.shp")

 Hague_1999 <- Hague_1999 %>% select(c("C28992R", "Popultn", "Nn_Wstr", "Work_Ag", "Lw_Incm", "Lw_I_NW", "geometry"))
 Hague_1999$Lw_I_NW[is.na(Hague_1999$Lw_I_NW)] <- 0
 Hague_1999 <- Hague_1999 %>% filter(Work_Ag > 0)
 Hague_1999$NWProp <- Hague_1999$Nn_Wstr/Hague_1999$Popultn
 Hague_1999$LIProp <- Hague_1999$Lw_Incm/Hague_1999$Work_Ag
 Hague_1999$LINWProp <- Hague_1999$Lw_I_NW/Hague_1999$Work_Ag
 st_write(Hague_1999, "Hague_1999.shp", delete_layer =  TRUE)

#### Adding components ####
 # Removing Empty Cells #
 w.nb <- poly2nb(Hague_1999,row.names = Hague_1999$C28992R, queen = F)
 w <- nb2mat(w.nb, style = "B", zero.policy = T) # B = binary
 colnames(w) <- Hague_1999$C28992R
 #Check is symmetric, should be
 is.symmetric.matrix(w) #Yes

 #use igraph to extract the separate components
 adjm <- graph_from_adjacency_matrix(w, mode = 'undirected')
 Hague_1999$compnnt <- clusters(adjm)$membership

 # Removing cells with less than 5 neighbours #
 n.neighbours <- apply(w, 1, sum)
 Hague_1999 <- Hague_1999[which(n.neighbours > 0),] # 621 cells
 w.final <- w[which(n.neighbours > 0), which(n.neighbours > 0)]
 w.remove <- upper.tri.remove(w.final)
 g <- graph.adjacency(w.remove)

#### Lee and Mitchell Identification - Repeat for each dimension, region and year ####
 start_time <- Sys.time()
 varesults = list()

 unique(Hague_1999$compnnt)
 for(i in 'Lw_I_NW'){
  #for(i in varz){
  
  # debugonce(getfrontiers)
  
  #List with variable name and the list of results for all components
  varesults[[length(varesults)+1]] <- list(
    'variable' = i,
    'resultset' = getfrontiers(
      Hague_1999, 
      countcolumn = i, 
      trialscolumn = 'Work_Ag', 
      zoneidcolumn = "C28992R",
      iterationcolumn = 'compnnt'))
  
 }
 borders.combined <- do.call(rbind,lapply(varesults[[1]]$resultset, function(x) x$borders))

 borders.gfx <-
  st_collection_extract(borders.combined, type = 'LINE') # lots more objects now but still has the frontier feature in the right place

 borders.gfx$SF <- FALSE
 Threshold <- mean(na.omit(borders.gfx$abs_phi_scaled)) + 1*sd(na.omit(borders.gfx$abs_phi_scaled))
 borders.gfx$SF[borders.gfx$frontier == T & borders.gfx$abs_phi_scaled > Threshold] <- TRUE

 st_write(borders.gfx, "LI_NW_Social_Frontiers_1999.shp", delete_layer =  TRUE)

#### Overlapping Frontiers - to be repeated for each region, dimension and year ####
 LI_Hague <- read_rds("Hague_region_1999_frontierresultslist_low_income.rds")
 LI_Hague <- do.call(rbind,lapply(LI_Hague[[1]]$resultset, function(x) x$borders))
 LI_Hague$SF <- FALSE
 Threshold <- mean(na.omit(LI_Hague$abs_phi_scaled)) + 1*sd(na.omit(LI_Hague$abs_phi_scaled))
 LI_Hague$SF[LI_Hague$frontier == T & LI_Hague$abs_phi_scaled > Threshold] <- TRUE

 NW_Hague <- read_rds("Hague_region_1999_frontierresultslist_nonwestern.rds")
 NW_Hague <- do.call(rbind,lapply(NW_Hague[[1]]$resultset, function(x) x$borders))
 NW_Hague$SF <- FALSE
 Threshold <- mean(na.omit(NW_Hague$abs_phi_scaled)) + 1*sd(na.omit(NW_Hague$abs_phi_scaled))
 NW_Hague$SF[NW_Hague$frontier == T & NW_Hague$abs_phi_scaled > Threshold] <- TRUE

 NW_Hague$LIBorder <- NA
 for (i in 1:nrow(NW_Hague))
 {
  for (j in 1:nrow(LI_Hague))
  {
    if(NW_Hague$zoneid[i] == LI_Hague$zoneid[j] & NW_Hague$zoneid.1[i] == LI_Hague$zoneid.1[j])
    {
      NW_Hague$LIBorder[i] <- LI_Hague$SF[j]
    }
    if(NW_Hague$zoneid.1[i] == LI_Hague$zoneid[j] & NW_Hague$zoneid[i] == LI_Hague$zoneid.1[j])
    {
      NW_Hague$LIBorder[i] <- LI_Hague$SF[j]
    }
  }
 }

 NW_Hague$LI_NW <- ifelse(NW_Hague$SF == TRUE & NW_Hague$LIBorder == TRUE, TRUE, FALSE)
 NW_Hague <- NW_Hague %>% filter(!is.na(SF) & !is.na(LIBorder))
 st_write(NW_Hague, "LI_NW_Social_Frontiers_1999_Overlap.shp", delete_layer =  TRUE)

#### Overlapping Prevalence Rates - Hague LI NW - Need to repeat #### 
 Hague_1999 <- read_sf("Hague_1999.shp")
 Hague_2000 <- read_sf("Hague_2000.shp")
 Hague_2001 <- read_sf("Hague_2001.shp")
 Hague_2002 <- read_sf("Hague_2002.shp")
 Hague_2003 <- read_sf("Hague_2003.shp")
 Hague_2004 <- read_sf("Hague_2004.shp")
 Hague_2005 <- read_sf("Hague_2005.shp")
 Hague_2006 <- read_sf("Hague_2006.shp")
 Hague_2007 <- read_sf("Hague_2007.shp")
 Hague_2008 <- read_sf("Hague_2008.shp")
 Hague_2009 <- read_sf("Hague_2009.shp")
 Hague_2010 <- read_sf("Hague_2010.shp")
 Hague_2011 <- read_sf("Hague_2011.shp")
 Hague_2012 <- read_sf("Hague_2012.shp")
 Hague_2013 <- read_sf("Hague_2013.shp")
 Hague_2014 <- read_sf("Hague_2014.shp")
 Hague_2015 <- read_sf("Hague_2015.shp")
 Hague_2016 <- read_sf("Hague_2016.shp")
 Hague_2017 <- read_sf("Hague_2017.shp")
 Hague_2018 <- read_sf("Hague_2018.shp")
 Hague_2019 <- read_sf("Hague_2019.shp")
 Hague_2020 <- read_sf("Hague_2020.shp")
 Hague_2021 <- read_sf("Hague_2021.shp")

 # Overlap Borders #
 OverlapHagueLINW1999 <- read_sf("LI_NW_Social_Frontiers_1999_Overlap.shp")
 OverlapHagueLINW2000 <- read_sf("LI_NW_Social_Frontiers_2000_Overlap.shp")
 OverlapHagueLINW2001 <- read_sf("LI_NW_Social_Frontiers_2001_Overlap.shp")
 OverlapHagueLINW2002 <- read_sf("LI_NW_Social_Frontiers_2002_Overlap.shp")
 OverlapHagueLINW2003 <- read_sf("LI_NW_Social_Frontiers_2003_Overlap.shp")
 OverlapHagueLINW2004 <- read_sf("LI_NW_Social_Frontiers_2004_Overlap.shp")
 OverlapHagueLINW2005 <- read_sf("LI_NW_Social_Frontiers_2005_Overlap.shp")
 OverlapHagueLINW2006 <- read_sf("LI_NW_Social_Frontiers_2006_Overlap.shp")
 OverlapHagueLINW2007 <- read_sf("LI_NW_Social_Frontiers_2007_Overlap.shp")
 OverlapHagueLINW2008 <- read_sf("LI_NW_Social_Frontiers_2008_Overlap.shp")
 OverlapHagueLINW2009 <- read_sf("LI_NW_Social_Frontiers_2009_Overlap.shp")
 OverlapHagueLINW2010 <- read_sf("LI_NW_Social_Frontiers_2010_Overlap.shp")
 OverlapHagueLINW2011 <- read_sf("LI_NW_Social_Frontiers_2011_Overlap.shp")
 OverlapHagueLINW2012 <- read_sf("LI_NW_Social_Frontiers_2012_Overlap.shp")
 OverlapHagueLINW2013 <- read_sf("LI_NW_Social_Frontiers_2013_Overlap.shp")
 OverlapHagueLINW2014 <- read_sf("LI_NW_Social_Frontiers_2014_Overlap.shp")
 OverlapHagueLINW2015 <- read_sf("LI_NW_Social_Frontiers_2015_Overlap.shp")
 OverlapHagueLINW2016 <- read_sf("LI_NW_Social_Frontiers_2016_Overlap.shp")
 OverlapHagueLINW2017 <- read_sf("LI_NW_Social_Frontiers_2017_Overlap.shp")
 OverlapHagueLINW2018 <- read_sf("LI_NW_Social_Frontiers_2018_Overlap.shp")
 OverlapHagueLINW2019 <- read_sf("LI_NW_Social_Frontiers_2019_Overlap.shp")
 OverlapHagueLINW2020 <- read_sf("LI_NW_Social_Frontiers_2020_Overlap.shp")
 OverlapHagueLINW2021 <- read_sf("LI_NW_Social_Frontiers_2021_Overlap.shp")

 OverlapHagueLINW1999 <- OverlapHagueLINW1999[!is.na(OverlapHagueLINW1999$SF) & !is.na(OverlapHagueLINW1999$LIBordr),]
 OverlapHagueLINW2000 <- OverlapHagueLINW2000[!is.na(OverlapHagueLINW2000$SF) & !is.na(OverlapHagueLINW2000$LIBorder),]
 OverlapHagueLINW2001 <- OverlapHagueLINW2001[!is.na(OverlapHagueLINW2001$SF) & !is.na(OverlapHagueLINW2001$LIBordr),]
 OverlapHagueLINW2002 <- OverlapHagueLINW2002[!is.na(OverlapHagueLINW2002$SF) & !is.na(OverlapHagueLINW2002$LIBordr),]
 OverlapHagueLINW2003 <- OverlapHagueLINW2003[!is.na(OverlapHagueLINW2003$SF) & !is.na(OverlapHagueLINW2003$LIBordr),]
 OverlapHagueLINW2004 <- OverlapHagueLINW2004[!is.na(OverlapHagueLINW2004$SF) & !is.na(OverlapHagueLINW2004$LIBordr),]
 OverlapHagueLINW2005 <- OverlapHagueLINW2005[!is.na(OverlapHagueLINW2005$SF) & !is.na(OverlapHagueLINW2005$LIBordr),]
 OverlapHagueLINW2006 <- OverlapHagueLINW2006[!is.na(OverlapHagueLINW2006$SF) & !is.na(OverlapHagueLINW2006$LIBordr),]
 OverlapHagueLINW2007 <- OverlapHagueLINW2007[!is.na(OverlapHagueLINW2007$SF) & !is.na(OverlapHagueLINW2007$LIBordr),]
 OverlapHagueLINW2008 <- OverlapHagueLINW2008[!is.na(OverlapHagueLINW2008$SF) & !is.na(OverlapHagueLINW2008$LIBordr),]
 OverlapHagueLINW2009 <- OverlapHagueLINW2009[!is.na(OverlapHagueLINW2009$SF) & !is.na(OverlapHagueLINW2009$LIBordr),]
 OverlapHagueLINW2010 <- OverlapHagueLINW2010[!is.na(OverlapHagueLINW2010$SF) & !is.na(OverlapHagueLINW2010$LIBordr),]
 OverlapHagueLINW2011 <- OverlapHagueLINW2011[!is.na(OverlapHagueLINW2011$SF) & !is.na(OverlapHagueLINW2011$LIBordr),]
 OverlapHagueLINW2012 <- OverlapHagueLINW2012[!is.na(OverlapHagueLINW2012$SF) & !is.na(OverlapHagueLINW2012$LIBordr),]
 OverlapHagueLINW2013 <- OverlapHagueLINW2013[!is.na(OverlapHagueLINW2013$SF) & !is.na(OverlapHagueLINW2013$LIBordr),]
 OverlapHagueLINW2014 <- OverlapHagueLINW2014[!is.na(OverlapHagueLINW2014$SF) & !is.na(OverlapHagueLINW2014$LIBordr),]
 OverlapHagueLINW2015 <- OverlapHagueLINW2015[!is.na(OverlapHagueLINW2015$SF) & !is.na(OverlapHagueLINW2015$LIBordr),]
 OverlapHagueLINW2016 <- OverlapHagueLINW2016[!is.na(OverlapHagueLINW2016$SF) & !is.na(OverlapHagueLINW2016$LIBordr),]
 OverlapHagueLINW2017 <- OverlapHagueLINW2017[!is.na(OverlapHagueLINW2017$SF) & !is.na(OverlapHagueLINW2017$LIBordr),]
 OverlapHagueLINW2018 <- OverlapHagueLINW2018[!is.na(OverlapHagueLINW2018$SF) & !is.na(OverlapHagueLINW2018$LIBordr),]
 OverlapHagueLINW2019 <- OverlapHagueLINW2019[!is.na(OverlapHagueLINW2019$SF) & !is.na(OverlapHagueLINW2019$LIBordr),]
 OverlapHagueLINW2020 <- OverlapHagueLINW2020[!is.na(OverlapHagueLINW2020$SF) & !is.na(OverlapHagueLINW2020$LIBordr),]
 OverlapHagueLINW2021 <- OverlapHagueLINW2021[!is.na(OverlapHagueLINW2021$SF) & !is.na(OverlapHagueLINW2021$LIBordr),]

 # Intersecting #
 HagueLINW1999 <- read_sf("LI_NW_Social_Frontiers_1999.shp")
 HagueLINW2000 <- read_sf("LI_NW_Social_Frontiers_2000.shp")
 HagueLINW2001 <- read_sf("LI_NW_Social_Frontiers_2001.shp")
 HagueLINW2002 <- read_sf("LI_NW_Social_Frontiers_2002.shp")
 HagueLINW2003 <- read_sf("LI_NW_Social_Frontiers_2003.shp")
 HagueLINW2004 <- read_sf("LI_NW_Social_Frontiers_2004.shp")
 HagueLINW2005 <- read_sf("LI_NW_Social_Frontiers_2005.shp")
 HagueLINW2006 <- read_sf("LI_NW_Social_Frontiers_2006.shp")
 HagueLINW2007 <- read_sf("LI_NW_Social_Frontiers_2007.shp")
 HagueLINW2008 <- read_sf("LI_NW_Social_Frontiers_2008.shp")
 HagueLINW2009 <- read_sf("LI_NW_Social_Frontiers_2009.shp")
 HagueLINW2010 <- read_sf("LI_NW_Social_Frontiers_2010.shp")
 HagueLINW2011 <- read_sf("LI_NW_Social_Frontiers_2011.shp")
 HagueLINW2012 <- read_sf("LI_NW_Social_Frontiers_2012.shp")
 HagueLINW2013 <- read_sf("LI_NW_Social_Frontiers_2013.shp")
 HagueLINW2014 <- read_sf("LI_NW_Social_Frontiers_2014.shp")
 HagueLINW2015 <- read_sf("LI_NW_Social_Frontiers_2015.shp")
 HagueLINW2016 <- read_sf("LI_NW_Social_Frontiers_2016.shp")
 HagueLINW2017 <- read_sf("LI_NW_Social_Frontiers_2017.shp")
 HagueLINW2018 <- read_sf("LI_NW_Social_Frontiers_2018.shp")
 HagueLINW2019 <- read_sf("LI_NW_Social_Frontiers_2019.shp")
 HagueLINW2020 <- read_sf("LI_NW_Social_Frontiers_2020.shp")
 HagueLINW2021 <- read_sf("LI_NW_Social_Frontiers_2021.shp")

 Frontier_Prev <- array(NA, c(23, 9))
 colnames(Frontier_Prev) <- c("Year", "Num_Borders", "Num_SF", 
                             "Per_SF", "Median Length", "Mean Length",
                             "Abs PLI Scaled Median", "Dif NW Median",
                             "Dif LI Median")

 Frontier_Prev[1,1] <- "1999"
 Frontier_Prev[2,1] <- "2000"
 Frontier_Prev[3,1] <- "2001"
 Frontier_Prev[4,1] <- "2002"
 Frontier_Prev[5,1] <- "2003"
 Frontier_Prev[6,1] <- "2004"
 Frontier_Prev[7,1] <- "2005"
 Frontier_Prev[8,1] <- "2006"
 Frontier_Prev[9,1] <- "2007"
 Frontier_Prev[10,1] <- "2008"
 Frontier_Prev[11,1] <- "2009"
 Frontier_Prev[12,1] <- "2010"
 Frontier_Prev[13,1] <- "2011"
 Frontier_Prev[14,1] <- "2012"
 Frontier_Prev[15,1] <- "2013"
 Frontier_Prev[16,1] <- "2014"
 Frontier_Prev[17,1] <- "2015"
 Frontier_Prev[18,1] <- "2016"
 Frontier_Prev[19,1] <- "2017"
 Frontier_Prev[20,1] <- "2018"
 Frontier_Prev[21,1] <- "2019"
 Frontier_Prev[22,1] <- "2020"
 Frontier_Prev[23,1] <- "2021"

 Frontier_Prev[1,2] <- sum(!is.na(OverlapHagueLINW1999$LI_NW))
 Frontier_Prev[2,2] <- sum(!is.na(OverlapHagueLINW2000$LI_NW))
 Frontier_Prev[3,2] <- sum(!is.na(OverlapHagueLINW2001$LI_NW))
 Frontier_Prev[4,2] <- sum(!is.na(OverlapHagueLINW2002$LI_NW))
 Frontier_Prev[5,2] <- sum(!is.na(OverlapHagueLINW2003$LI_NW))
 Frontier_Prev[6,2] <- sum(!is.na(OverlapHagueLINW2004$LI_NW))
 Frontier_Prev[7,2] <- sum(!is.na(OverlapHagueLINW2005$LI_NW))
 Frontier_Prev[8,2] <- sum(!is.na(OverlapHagueLINW2006$LI_NW))
 Frontier_Prev[9,2] <- sum(!is.na(OverlapHagueLINW2007$LI_NW))
 Frontier_Prev[10,2] <- sum(!is.na(OverlapHagueLINW2008$LI_NW))
 Frontier_Prev[11,2] <- sum(!is.na(OverlapHagueLINW2009$LI_NW))
 Frontier_Prev[12,2] <- sum(!is.na(OverlapHagueLINW2010$LI_NW))
 Frontier_Prev[13,2] <- sum(!is.na(OverlapHagueLINW2011$LI_NW))
 Frontier_Prev[14,2] <- sum(!is.na(OverlapHagueLINW2012$LI_NW))
 Frontier_Prev[15,2] <- sum(!is.na(OverlapHagueLINW2013$LI_NW))
 Frontier_Prev[16,2] <- sum(!is.na(OverlapHagueLINW2014$LI_NW))
 Frontier_Prev[17,2] <- sum(!is.na(OverlapHagueLINW2015$LI_NW))
 Frontier_Prev[18,2] <- sum(!is.na(OverlapHagueLINW2016$LI_NW))
 Frontier_Prev[19,2] <- sum(!is.na(OverlapHagueLINW2017$LI_NW))
 Frontier_Prev[20,2] <- sum(!is.na(OverlapHagueLINW2018$LI_NW))
 Frontier_Prev[21,2] <- sum(!is.na(OverlapHagueLINW2019$LI_NW))
 Frontier_Prev[22,2] <- sum(!is.na(OverlapHagueLINW2020$LI_NW))
 Frontier_Prev[23,2] <- sum(!is.na(OverlapHagueLINW2021$LI_NW))

 Frontier_Prev[1,3] <- sum(na.omit(OverlapHagueLINW1999$LI_NW))
 Frontier_Prev[2,3] <- sum(na.omit(OverlapHagueLINW2000$LI_NW))
 Frontier_Prev[3,3] <- sum(na.omit(OverlapHagueLINW2001$LI_NW))
 Frontier_Prev[4,3] <- sum(na.omit(OverlapHagueLINW2002$LI_NW))
 Frontier_Prev[5,3] <- sum(na.omit(OverlapHagueLINW2003$LI_NW))
 Frontier_Prev[6,3] <- sum(na.omit(OverlapHagueLINW2004$LI_NW))
 Frontier_Prev[7,3] <- sum(na.omit(OverlapHagueLINW2005$LI_NW))
 Frontier_Prev[8,3] <- sum(na.omit(OverlapHagueLINW2006$LI_NW))
 Frontier_Prev[9,3] <- sum(na.omit(OverlapHagueLINW2007$LI_NW))
 Frontier_Prev[10,3] <- sum(na.omit(OverlapHagueLINW2008$LI_NW))
 Frontier_Prev[11,3] <- sum(na.omit(OverlapHagueLINW2009$LI_NW))
 Frontier_Prev[12,3] <- sum(na.omit(OverlapHagueLINW2010$LI_NW))
 Frontier_Prev[13,3] <- sum(na.omit(OverlapHagueLINW2011$LI_NW))
 Frontier_Prev[14,3] <- sum(na.omit(OverlapHagueLINW2012$LI_NW))
 Frontier_Prev[15,3] <- sum(na.omit(OverlapHagueLINW2013$LI_NW))
 Frontier_Prev[16,3] <- sum(na.omit(OverlapHagueLINW2014$LI_NW))
 Frontier_Prev[17,3] <- sum(na.omit(OverlapHagueLINW2015$LI_NW))
 Frontier_Prev[18,3] <- sum(na.omit(OverlapHagueLINW2016$LI_NW))
 Frontier_Prev[19,3] <- sum(na.omit(OverlapHagueLINW2017$LI_NW))
 Frontier_Prev[20,3] <- sum(na.omit(OverlapHagueLINW2018$LI_NW))
 Frontier_Prev[21,3] <- sum(na.omit(OverlapHagueLINW2019$LI_NW))
 Frontier_Prev[22,3] <- sum(na.omit(OverlapHagueLINW2020$LI_NW))
 Frontier_Prev[23,3] <- sum(na.omit(OverlapHagueLINW2021$LI_NW))

 Frontier_Prev  <- as.data.frame(Frontier_Prev)
 Frontier_Prev $Num_Borders <- as.numeric(Frontier_Prev$Num_Borders)
 Frontier_Prev $Num_SF <- as.numeric(Frontier_Prev$Num_SF)

 for (i in 1:nrow(Frontier_Prev))
 {
    Frontier_Prev[i,4] <-  Frontier_Prev[i,3]/ Frontier_Prev[i,2]
 }

 # 1999 (Repeat for each year) #
 OverlapHagueLINW1999$Length <- st_length(OverlapHagueLINW1999)
 SF_1999 <- OverlapHagueLINW1999[!is.na(OverlapHagueLINW1999$LI_NW),]
 SF_1999 <- SF_1999[SF_1999$LI_NW == 1,]
  touching_list <- st_intersects(SF_1999, sparse = FALSE)
  g <- graph_from_adjacency_matrix(touching_list)

 SF_1999$identity <- clusters(g)$membership

 Length_1999 <- SF_1999 %>% 
  group_by(identity) %>% 
  summarise(total_length = sum(Length))

 Frontier_Prev[1,5] <- median(na.omit(Length_1999$total_length))
 Frontier_Prev[1,6] <- mean(Length_1999$total_length)
 SF_1999 <- merge(SF_1999, st_drop_geometry(Hague_1999[,c(1, 8:9)]), by.x = "zoneid", by.y = "C28992R", all.x = T)
 SF_1999 <- merge(SF_1999, st_drop_geometry(Hague_1999[,c(1, 8:9)]), by.x = "zoned_1", by.y = "C28992R", all.x = T)
 SF_1999$NWDif99 <- abs(SF_1999$NWProp.x - SF_1999$NWProp.y)
 SF_1999$LIDif99 <- abs(SF_1999$LIProp.x - SF_1999$LIProp.y)
 Frontier_Prev[1,8] <- median(na.omit(SF_1999$NWDif99))
 Frontier_Prev[1,9] <- median(na.omit(SF_1999$LIDif99))

 write.xlsx(Frontier_Prev, "LINWOverlapHague.xlsx")

# Intersectional SF Prevalence Rate #
 OverlapHagueLINW1999 <- read_sf("LI_NW_Social_Frontiers_1999_Overlap.shp")
 OverlapHagueLINW2000 <- read_sf("LI_NW_Social_Frontiers_2000_Overlap.shp")
 OverlapHagueLINW2001 <- read_sf("LI_NW_Social_Frontiers_2001_Overlap.shp")
 OverlapHagueLINW2002 <- read_sf("LI_NW_Social_Frontiers_2002_Overlap.shp")
 OverlapHagueLINW2003 <- read_sf("LI_NW_Social_Frontiers_2003_Overlap.shp")
 OverlapHagueLINW2004 <- read_sf("LI_NW_Social_Frontiers_2004_Overlap.shp")
 OverlapHagueLINW2005 <- read_sf("LI_NW_Social_Frontiers_2005_Overlap.shp")
 OverlapHagueLINW2006 <- read_sf("LI_NW_Social_Frontiers_2006_Overlap.shp")
 OverlapHagueLINW2007 <- read_sf("LI_NW_Social_Frontiers_2007_Overlap.shp")
 OverlapHagueLINW2008 <- read_sf("LI_NW_Social_Frontiers_2008_Overlap.shp")
 OverlapHagueLINW2009 <- read_sf("LI_NW_Social_Frontiers_2009_Overlap.shp")
 OverlapHagueLINW2010 <- read_sf("LI_NW_Social_Frontiers_2010_Overlap.shp")
 OverlapHagueLINW2011 <- read_sf("LI_NW_Social_Frontiers_2011_Overlap.shp")
 OverlapHagueLINW2012 <- read_sf("LI_NW_Social_Frontiers_2012_Overlap.shp")
 OverlapHagueLINW2013 <- read_sf("LI_NW_Social_Frontiers_2013_Overlap.shp")
 OverlapHagueLINW2014 <- read_sf("LI_NW_Social_Frontiers_2014_Overlap.shp")
 OverlapHagueLINW2015 <- read_sf("LI_NW_Social_Frontiers_2015_Overlap.shp")
 OverlapHagueLINW2016 <- read_sf("LI_NW_Social_Frontiers_2016_Overlap.shp")
 OverlapHagueLINW2017 <- read_sf("LI_NW_Social_Frontiers_2017_Overlap.shp")
 OverlapHagueLINW2018 <- read_sf("LI_NW_Social_Frontiers_2018_Overlap.shp")
 OverlapHagueLINW2019 <- read_sf("LI_NW_Social_Frontiers_2019_Overlap.shp")
 OverlapHagueLINW2020 <- read_sf("LI_NW_Social_Frontiers_2020_Overlap.shp")
 OverlapHagueLINW2021 <- read_sf("LI_NW_Social_Frontiers_2021_Overlap.shp")

 OverlapHagueLINW1999 <- OverlapHagueLINW1999[!is.na(OverlapHagueLINW1999$SF) & !is.na(OverlapHagueLINW1999$LIBordr),]
 OverlapHagueLINW2000 <- OverlapHagueLINW2000[!is.na(OverlapHagueLINW2000$SF) & !is.na(OverlapHagueLINW2000$LIBorder),]
 OverlapHagueLINW2001 <- OverlapHagueLINW2001[!is.na(OverlapHagueLINW2001$SF) & !is.na(OverlapHagueLINW2001$LIBordr),]
 OverlapHagueLINW2002 <- OverlapHagueLINW2002[!is.na(OverlapHagueLINW2002$SF) & !is.na(OverlapHagueLINW2002$LIBordr),]
 OverlapHagueLINW2003 <- OverlapHagueLINW2003[!is.na(OverlapHagueLINW2003$SF) & !is.na(OverlapHagueLINW2003$LIBordr),]
 OverlapHagueLINW2004 <- OverlapHagueLINW2004[!is.na(OverlapHagueLINW2004$SF) & !is.na(OverlapHagueLINW2004$LIBordr),]
 OverlapHagueLINW2005 <- OverlapHagueLINW2005[!is.na(OverlapHagueLINW2005$SF) & !is.na(OverlapHagueLINW2005$LIBordr),]
 OverlapHagueLINW2006 <- OverlapHagueLINW2006[!is.na(OverlapHagueLINW2006$SF) & !is.na(OverlapHagueLINW2006$LIBordr),]
 OverlapHagueLINW2007 <- OverlapHagueLINW2007[!is.na(OverlapHagueLINW2007$SF) & !is.na(OverlapHagueLINW2007$LIBordr),]
 OverlapHagueLINW2008 <- OverlapHagueLINW2008[!is.na(OverlapHagueLINW2008$SF) & !is.na(OverlapHagueLINW2008$LIBordr),]
 OverlapHagueLINW2009 <- OverlapHagueLINW2009[!is.na(OverlapHagueLINW2009$SF) & !is.na(OverlapHagueLINW2009$LIBordr),]
 OverlapHagueLINW2010 <- OverlapHagueLINW2010[!is.na(OverlapHagueLINW2010$SF) & !is.na(OverlapHagueLINW2010$LIBordr),]
 OverlapHagueLINW2011 <- OverlapHagueLINW2011[!is.na(OverlapHagueLINW2011$SF) & !is.na(OverlapHagueLINW2011$LIBordr),]
 OverlapHagueLINW2012 <- OverlapHagueLINW2012[!is.na(OverlapHagueLINW2012$SF) & !is.na(OverlapHagueLINW2012$LIBordr),]
 OverlapHagueLINW2013 <- OverlapHagueLINW2013[!is.na(OverlapHagueLINW2013$SF) & !is.na(OverlapHagueLINW2013$LIBordr),]
 OverlapHagueLINW2014 <- OverlapHagueLINW2014[!is.na(OverlapHagueLINW2014$SF) & !is.na(OverlapHagueLINW2014$LIBordr),]
 OverlapHagueLINW2015 <- OverlapHagueLINW2015[!is.na(OverlapHagueLINW2015$SF) & !is.na(OverlapHagueLINW2015$LIBordr),]
 OverlapHagueLINW2016 <- OverlapHagueLINW2016[!is.na(OverlapHagueLINW2016$SF) & !is.na(OverlapHagueLINW2016$LIBordr),]
 OverlapHagueLINW2017 <- OverlapHagueLINW2017[!is.na(OverlapHagueLINW2017$SF) & !is.na(OverlapHagueLINW2017$LIBordr),]
 OverlapHagueLINW2018 <- OverlapHagueLINW2018[!is.na(OverlapHagueLINW2018$SF) & !is.na(OverlapHagueLINW2018$LIBordr),]
 OverlapHagueLINW2019 <- OverlapHagueLINW2019[!is.na(OverlapHagueLINW2019$SF) & !is.na(OverlapHagueLINW2019$LIBordr),]
 OverlapHagueLINW2020 <- OverlapHagueLINW2020[!is.na(OverlapHagueLINW2020$SF) & !is.na(OverlapHagueLINW2020$LIBordr),]
 OverlapHagueLINW2021 <- OverlapHagueLINW2021[!is.na(OverlapHagueLINW2021$SF) & !is.na(OverlapHagueLINW2021$LIBordr),]

 #Intersecting Prevalence #
 HagueLINW1999 <- read_sf("LI_NW_Social_Frontiers_1999.shp")
 HagueLINW2000 <- read_sf("LI_NW_Social_Frontiers_2000.shp")
 HagueLINW2001 <- read_sf("LI_NW_Social_Frontiers_2001.shp")
 HagueLINW2002 <- read_sf("LI_NW_Social_Frontiers_2002.shp")
 HagueLINW2003 <- read_sf("LI_NW_Social_Frontiers_2003.shp")
 HagueLINW2004 <- read_sf("LI_NW_Social_Frontiers_2004.shp")
 HagueLINW2005 <- read_sf("LI_NW_Social_Frontiers_2005.shp")
 HagueLINW2006 <- read_sf("LI_NW_Social_Frontiers_2006.shp")
 HagueLINW2007 <- read_sf("LI_NW_Social_Frontiers_2007.shp")
 HagueLINW2008 <- read_sf("LI_NW_Social_Frontiers_2008.shp")
 HagueLINW2009 <- read_sf("LI_NW_Social_Frontiers_2009.shp")
 HagueLINW2010 <- read_sf("LI_NW_Social_Frontiers_2010.shp")
 HagueLINW2011 <- read_sf("LI_NW_Social_Frontiers_2011.shp")
 HagueLINW2012 <- read_sf("LI_NW_Social_Frontiers_2012.shp")
 HagueLINW2013 <- read_sf("LI_NW_Social_Frontiers_2013.shp")
 HagueLINW2014 <- read_sf("LI_NW_Social_Frontiers_2014.shp")
 HagueLINW2015 <- read_sf("LI_NW_Social_Frontiers_2015.shp")
 HagueLINW2016 <- read_sf("LI_NW_Social_Frontiers_2016.shp")
 HagueLINW2017 <- read_sf("LI_NW_Social_Frontiers_2017.shp")
 HagueLINW2018 <- read_sf("LI_NW_Social_Frontiers_2018.shp")
 HagueLINW2019 <- read_sf("LI_NW_Social_Frontiers_2019.shp")
 HagueLINW2020 <- read_sf("LI_NW_Social_Frontiers_2020.shp")
 HagueLINW2021 <- read_sf("LI_NW_Social_Frontiers_2021.shp")

 Frontier_Prev <- array(NA, c(23, 9))
 colnames(Frontier_Prev) <- c("Year", "Num_Borders", "Num_SF", 
                             "Per_SF", "Median Length", "Mean Length",
                             "Abs PLI Scaled Median", "Dif NW Median",
                             "Dif LI Median")

 Frontier_Prev[1,1] <- "1999"
 Frontier_Prev[2,1] <- "2000"
 Frontier_Prev[3,1] <- "2001"
 Frontier_Prev[4,1] <- "2002"
 Frontier_Prev[5,1] <- "2003"
 Frontier_Prev[6,1] <- "2004"
 Frontier_Prev[7,1] <- "2005"
 Frontier_Prev[8,1] <- "2006"
 Frontier_Prev[9,1] <- "2007"
 Frontier_Prev[10,1] <- "2008"
 Frontier_Prev[11,1] <- "2009"
 Frontier_Prev[12,1] <- "2010"
 Frontier_Prev[13,1] <- "2011"
 Frontier_Prev[14,1] <- "2012"
 Frontier_Prev[15,1] <- "2013"
 Frontier_Prev[16,1] <- "2014"
 Frontier_Prev[17,1] <- "2015"
 Frontier_Prev[18,1] <- "2016"
 Frontier_Prev[19,1] <- "2017"
 Frontier_Prev[20,1] <- "2018"
 Frontier_Prev[21,1] <- "2019"
 Frontier_Prev[22,1] <- "2020"
 Frontier_Prev[23,1] <- "2021"

 Frontier_Prev[1,2] <- sum(!is.na(OverlapHagueLINW1999$LI_NW))
 Frontier_Prev[2,2] <- sum(!is.na(OverlapHagueLINW2000$LI_NW))
 Frontier_Prev[3,2] <- sum(!is.na(OverlapHagueLINW2001$LI_NW))
 Frontier_Prev[4,2] <- sum(!is.na(OverlapHagueLINW2002$LI_NW))
 Frontier_Prev[5,2] <- sum(!is.na(OverlapHagueLINW2003$LI_NW))
 Frontier_Prev[6,2] <- sum(!is.na(OverlapHagueLINW2004$LI_NW))
 Frontier_Prev[7,2] <- sum(!is.na(OverlapHagueLINW2005$LI_NW))
 Frontier_Prev[8,2] <- sum(!is.na(OverlapHagueLINW2006$LI_NW))
 Frontier_Prev[9,2] <- sum(!is.na(OverlapHagueLINW2007$LI_NW))
 Frontier_Prev[10,2] <- sum(!is.na(OverlapHagueLINW2008$LI_NW))
 Frontier_Prev[11,2] <- sum(!is.na(OverlapHagueLINW2009$LI_NW))
 Frontier_Prev[12,2] <- sum(!is.na(OverlapHagueLINW2010$LI_NW))
 Frontier_Prev[13,2] <- sum(!is.na(OverlapHagueLINW2011$LI_NW))
 Frontier_Prev[14,2] <- sum(!is.na(OverlapHagueLINW2012$LI_NW))
 Frontier_Prev[15,2] <- sum(!is.na(OverlapHagueLINW2013$LI_NW))
 Frontier_Prev[16,2] <- sum(!is.na(OverlapHagueLINW2014$LI_NW))
 Frontier_Prev[17,2] <- sum(!is.na(OverlapHagueLINW2015$LI_NW))
 Frontier_Prev[18,2] <- sum(!is.na(OverlapHagueLINW2016$LI_NW))
 Frontier_Prev[19,2] <- sum(!is.na(OverlapHagueLINW2017$LI_NW))
 Frontier_Prev[20,2] <- sum(!is.na(OverlapHagueLINW2018$LI_NW))
 Frontier_Prev[21,2] <- sum(!is.na(OverlapHagueLINW2019$LI_NW))
 Frontier_Prev[22,2] <- sum(!is.na(OverlapHagueLINW2020$LI_NW))
 Frontier_Prev[23,2] <- sum(!is.na(OverlapHagueLINW2021$LI_NW))

 Frontier_Prev[1,3] <- sum(na.omit(HagueLINW1999$SF))
 Frontier_Prev[2,3] <- sum(na.omit(HagueLINW2000$SF))
 Frontier_Prev[3,3] <- sum(na.omit(HagueLINW2001$SF))
 Frontier_Prev[4,3] <- sum(na.omit(HagueLINW2002$SF))
 Frontier_Prev[5,3] <- sum(na.omit(HagueLINW2003$SF))
 Frontier_Prev[6,3] <- sum(na.omit(HagueLINW2004$SF))
 Frontier_Prev[7,3] <- sum(na.omit(HagueLINW2005$SF))
 Frontier_Prev[8,3] <- sum(na.omit(HagueLINW2006$SF))
 Frontier_Prev[9,3] <- sum(na.omit(HagueLINW2007$SF))
 Frontier_Prev[10,3] <- sum(na.omit(HagueLINW2008$SF))
 Frontier_Prev[11,3] <- sum(na.omit(HagueLINW2009$SF))
 Frontier_Prev[12,3] <- sum(na.omit(HagueLINW2010$SF))
 Frontier_Prev[13,3] <- sum(na.omit(HagueLINW2011$SF))
 Frontier_Prev[14,3] <- sum(na.omit(HagueLINW2012$SF))
 Frontier_Prev[15,3] <- sum(na.omit(HagueLINW2013$SF))
 Frontier_Prev[16,3] <- sum(na.omit(HagueLINW2014$SF))
 Frontier_Prev[17,3] <- sum(na.omit(HagueLINW2015$SF))
 Frontier_Prev[18,3] <- sum(na.omit(HagueLINW2016$SF))
 Frontier_Prev[19,3] <- sum(na.omit(HagueLINW2017$SF))
 Frontier_Prev[20,3] <- sum(na.omit(HagueLINW2018$SF))
 Frontier_Prev[21,3] <- sum(na.omit(HagueLINW2019$SF))
 Frontier_Prev[22,3] <- sum(na.omit(HagueLINW2020$SF))
 Frontier_Prev[23,3] <- sum(na.omit(HagueLINW2021$SF))

 Frontier_Prev <- as.data.frame(Frontier_Prev)
 Frontier_Prev$Num_Borders <- as.numeric(Frontier_Prev$Num_Borders)
 Frontier_Prev$Num_SF <- as.numeric(Frontier_Prev$Num_SF)

 for (i in 1:nrow(Frontier_Prev))
 {
    Frontier_Prev[i,4] <-  Frontier_Prev[i,3]/ Frontier_Prev[i,2]
 }

 # #Adjacent length (selecting all True frontiers)

 #1999 (Repeat for each year) #
 HagueLINW1999$Length <- st_length(HagueLINW1999)
 SF_1999 <- HagueLINW1999[!is.na(HagueLINW1999$SF),]
 SF_1999 <- SF_1999[SF_1999$SF == 1,]
 touching_list <- st_intersects(SF_1999, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 SF_1999$identity <- clusters(g)$membership

 Length_1999 <- SF_1999 %>% 
  group_by(identity) %>% 
  summarise(total_length = sum(Length))

 Frontier_Prev[1,5] <- median(na.omit(Length_1999$total_length))
 Frontier_Prev[1,6] <- mean(Length_1999$total_length)
 SF_1999 <- merge(SF_1999, st_drop_geometry(Hague_1999), by.x = "zoneid", by.y = "C28992R", all.x = T)
 SF_1999 <- merge(SF_1999, st_drop_geometry(Hague_1999), by.x = "zoned_1", by.y = "C28992R", all.x = T)
 SF_1999$NWDif99 <- abs(SF_1999$LINWProp.x - SF_1999$LINWProp.y)
 Frontier_Prev[1,8] <- median(na.omit(SF_1999$NWDif99))

 write.xlsx(Frontier_Prev, "LINW Hague.xlsx")


# Creating Large SF Dataset #
 OverlapHagueLINW1999 <- OverlapHagueLINW1999 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2000 <- OverlapHagueLINW2000 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2001 <- OverlapHagueLINW2001 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2002 <- OverlapHagueLINW2002 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2003 <- OverlapHagueLINW2003 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2004 <- OverlapHagueLINW2004 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2005 <- OverlapHagueLINW2005 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2006 <- OverlapHagueLINW2006 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2007 <- OverlapHagueLINW2007 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2008 <- OverlapHagueLINW2008 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2009 <- OverlapHagueLINW2009 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2010 <- OverlapHagueLINW2010 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2011 <- OverlapHagueLINW2011 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2012 <- OverlapHagueLINW2012 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2013 <- OverlapHagueLINW2013 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2014 <- OverlapHagueLINW2014 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2015 <- OverlapHagueLINW2015 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2016 <- OverlapHagueLINW2016 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2017 <- OverlapHagueLINW2017 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2018 <- OverlapHagueLINW2018 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2019 <- OverlapHagueLINW2019 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2020 <- OverlapHagueLINW2020 %>% select("zoneid", "zoned_1", "LI_NW")
 OverlapHagueLINW2021 <- OverlapHagueLINW2021 %>% select("zoneid", "zoned_1", "LI_NW")

 colnames(OverlapHagueLINW1999)[3] <- "LI_NW_1999"
 colnames(OverlapHagueLINW2000)[3] <- "LI_NW_2000"
 colnames(OverlapHagueLINW2001)[3] <- "LI_NW_2001"
 colnames(OverlapHagueLINW2002)[3] <- "LI_NW_2002"
 colnames(OverlapHagueLINW2003)[3] <- "LI_NW_2003"
 colnames(OverlapHagueLINW2004)[3] <- "LI_NW_2004"
 colnames(OverlapHagueLINW2005)[3] <- "LI_NW_2005"
 colnames(OverlapHagueLINW2006)[3] <- "LI_NW_2006"
 colnames(OverlapHagueLINW2007)[3] <- "LI_NW_2007"
 colnames(OverlapHagueLINW2008)[3] <- "LI_NW_2008"
 colnames(OverlapHagueLINW2009)[3] <- "LI_NW_2009"
 colnames(OverlapHagueLINW2010)[3] <- "LI_NW_2010"
 colnames(OverlapHagueLINW2011)[3] <- "LI_NW_2011"
 colnames(OverlapHagueLINW2012)[3] <- "LI_NW_2012"
 colnames(OverlapHagueLINW2013)[3] <- "LI_NW_2013"
 colnames(OverlapHagueLINW2014)[3] <- "LI_NW_2014"
 colnames(OverlapHagueLINW2015)[3] <- "LI_NW_2015"
 colnames(OverlapHagueLINW2016)[3] <- "LI_NW_2016"
 colnames(OverlapHagueLINW2017)[3] <- "LI_NW_2017"
 colnames(OverlapHagueLINW2018)[3] <- "LI_NW_2018"
 colnames(OverlapHagueLINW2019)[3] <- "LI_NW_2019"
 colnames(OverlapHagueLINW2020)[3] <- "LI_NW_2020"
 colnames(OverlapHagueLINW2021)[3] <- "LI_NW_2021"

 Borders <- merge(OverlapHagueLINW1999, st_drop_geometry(OverlapHagueLINW2000), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2001), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2002), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2003), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2004), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2005), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2006), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2007), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2008), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2009), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2010), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2011), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2012), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2013), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2014), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2015), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2016), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2017), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2018), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2019), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2020), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(OverlapHagueLINW2021), by = c("zoneid", "zoned_1"), all = T)
 Borders <- st_drop_geometry(Borders)

 write_dta(Borders, "OverlappingHagueLINWHague.dta")

 HagueLINW1999 <- HagueLINW1999 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2000 <- HagueLINW2000 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2001 <- HagueLINW2001 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2002 <- HagueLINW2002 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2003 <- HagueLINW2003 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2004 <- HagueLINW2004 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2005 <- HagueLINW2005 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2006 <- HagueLINW2006 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2007 <- HagueLINW2007 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2008 <- HagueLINW2008 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2009 <- HagueLINW2009 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2010 <- HagueLINW2010 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2011 <- HagueLINW2011 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2012 <- HagueLINW2012 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2013 <- HagueLINW2013 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2014 <- HagueLINW2014 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2015 <- HagueLINW2015 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2016 <- HagueLINW2016 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2017 <- HagueLINW2017 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2018 <- HagueLINW2018 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2019 <- HagueLINW2019 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2020 <- HagueLINW2020 %>% select("zoneid", "zoned_1", "SF")
 HagueLINW2021 <- HagueLINW2021 %>% select("zoneid", "zoned_1", "SF")

 colnames(HagueLINW1999)[3] <- "SF_1999"
 colnames(HagueLINW2000)[3] <- "SF_2000"
 colnames(HagueLINW2001)[3] <- "SF_2001"
 colnames(HagueLINW2002)[3] <- "SF_2002"
 colnames(HagueLINW2003)[3] <- "SF_2003"
 colnames(HagueLINW2004)[3] <- "SF_2004"
 colnames(HagueLINW2005)[3] <- "SF_2005"
 colnames(HagueLINW2006)[3] <- "SF_2006"
 colnames(HagueLINW2007)[3] <- "SF_2007"
 colnames(HagueLINW2008)[3] <- "SF_2008"
 colnames(HagueLINW2009)[3] <- "SF_2009"
 colnames(HagueLINW2010)[3] <- "SF_2010"
 colnames(HagueLINW2011)[3] <- "SF_2011"
 colnames(HagueLINW2012)[3] <- "SF_2012"
 colnames(HagueLINW2013)[3] <- "SF_2013"
 colnames(HagueLINW2014)[3] <- "SF_2014"
 colnames(HagueLINW2015)[3] <- "SF_2015"
 colnames(HagueLINW2016)[3] <- "SF_2016"
 colnames(HagueLINW2017)[3] <- "SF_2017"
 colnames(HagueLINW2018)[3] <- "SF_2018"
 colnames(HagueLINW2019)[3] <- "SF_2019"
 colnames(HagueLINW2020)[3] <- "SF_2020"
 colnames(HagueLINW2021)[3] <- "SF_2021"

 Borders <- merge(HagueLINW1999, st_drop_geometry(HagueLINW2000), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2001), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2002), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2003), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2004), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2005), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2006), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2007), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2008), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2009), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2010), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2011), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2012), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2013), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2014), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2015), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2016), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2017), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2018), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2019), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2020), by = c("zoneid", "zoned_1"), all = T)
 Borders <- merge(Borders, st_drop_geometry(HagueLINW2021), by = c("zoneid", "zoned_1"), all = T)
 Borders <- st_drop_geometry(Borders)

 write_dta(Borders, "HagueLINWHague.dta")
