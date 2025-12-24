#### R Code for Paper One ####

# Loading Packages #
set.seed(12)
library(sp)
library(sf)
library(tidyverse)
library(data.table)
library(tmap)
library(dplyr)
library(ggplot2)
library(cluster)
library(sna)
library(igraph)
library(sampling)
library(spdep)
library(matrixcalc)
library(cluster)pkgs <- c('sf', 'tidyverse', 'tmap',
          'spdep',
          # 'foreach',
          # 'doParallel',
          'INLA')
          library(sp)

lapply(pkgs, library, character.only = T)

# Loading Functions #
source('Source/FUNCTION_dataprocessing.R')
source('Source/FUNCTION_otherbits.R')
source('Source/FUNCTION_frontiers_creation.R')
source('Source/FUNCTION_frontiers_graphics_region.R')

# Adding components label #
 # Creating W Matrix #
 w.nb <- poly2nb(Data,row.names = Data$C28992R, queen = F)
 w <- nb2mat(w.nb, style = "B", zero.policy = T)
 colnames(w) <- Data$C28992R
 # Check the matrix is symmetric
 is.symmetric.matrix(w) #Yes
 # Use igraph to extract the separate components
 adjm <- graph_from_adjacency_matrix(w, mode = 'undirected')
 # Adding components #
 Data$compnnt <- clusters(adjm)$membership

# Creating List of Edges #
 w.nb <- poly2nb(Data,row.names = Data$C28992R, queen = F)
 w <- nb2mat(w.nb, style = "B", zero.policy = T)
 colnames(w) <- Data$C28992R

 # Removing cells with no neighbours #
 n.neighbours <- apply(w, 1, sum)
 Data <- Data[which(n.neighbours > 0),]
 w.final <- w[which(n.neighbours > 0), which(n.neighbours > 0)]
 w.remove <- upper.tri.remove(w.final)
 g <- graph.adjacency(w.remove)
 Edges <- as.data.frame(as.matrix(get.edgelist(g)))

# Identifying Social Frontiers with the four methods #
 # Lee and Mitchell #
 varesults = list()
 unique(Data$compnnt)
 for(i in 'Non_Wst'){
  #for(i in varz){
  
  # debugonce(getfrontiers)
  
  #List with variable name and the list of results for all components
  varesults[[length(varesults)+1]] <- list(
    'variable' = i,
    'resultset' = getfrontiers(
      Data, 
      countcolumn = i, 
      trialscolumn = 'Popultn', 
      zoneidcolumn = "C28992R",
      iterationcolumn = 'compnnt'))
  
 }

 # Converting to spatial borders #
 borders.combined <- do.call(rbind,lapply(varesults[[1]]$resultset, function(x) x$borders))
 borders.gfx <-
  st_collection_extract(borders.combined, type = 'LINE') 
 # Adding social frontier label #
 borders.gfx$SF <- FALSE
 Threshold <- mean(borders.gfx$abs_phi_scaled) + 1*sd(borders.gfx$abs_phi_scaled)
 borders.gfx$SF[borders.gfx$frontier == T & borders.gfx$abs_phi_scaled > Threshold] <- TRUE

 ## Clustering Methods ##
 k2 <- kmeans(Data$NWProp, 2, nstart = 25)
 p2 <- pam(Data$NWProp, 2)

 ## Adding label to dataset
 Data$ClusterK <- k2$cluster
 Data$ClusterP <- p2$cluster

 # Loading Edge files #
 Borders_Clus <- merge(Edges, Data[,c("C28992R", "ClusterK", "ClusterP")], by.x = "V1", by.y = "C28992R")
 Borders_Clus <- merge(Borders_Clus, Data[,c("C28992R", "ClusterK", "ClusterP")], by.x = "V2", by.y = "C28992R")

 # Adding Cluster SF label #
 Borders_Clus$ClusFrontierK <- ifelse(Borders_Clus$ClusterK.x == Borders_Clus$ClusterK.y,
                                     FALSE, TRUE)

 Borders_Clus$ClusFrontierP <- ifelse(Borders_Clus$ClusterP.x == Borders_Clus$ClusterP.y,
                                     FALSE, TRUE)

 # Adding to borders list #
 borders.gfx$Clus_BorderK <- NA
 for (i in 1:nrow(borders.gfx))
 {
   for (j in 1:nrow(Borders_Clus))
   {
     if(borders.gfx$zoneid[i] == Borders_Clus$V1[j] & borders.gfx$zoneid.1[i] == Borders_Clus$V2[j])
     {
       borders.gfx$Clus_BorderK[i] <- Borders_Clus$ClusFrontierK[j]
     }
     if(borders.gfx$zoneid.1[i] == Borders_Clus$V1[j] & borders.gfx$zoneid[i] == Borders_Clus$V2[j])
     {
       borders.gfx$Clus_BorderK[i] <- Borders_Clus$ClusFrontierK[j]
     }
   }
 }

 borders.gfx$Clus_BorderP <- NA
 for (i in 1:nrow(borders.gfx))
 {
   for (j in 1:nrow(Borders_Clus))
   {
     if(borders.gfx$zoneid[i] == Borders_Clus$V1[j] & borders.gfx$zoneid.1[i] == Borders_Clus$V2[j])
     {
       borders.gfx$Clus_BorderP[i] <- Borders_Clus$ClusFrontierP[j]
     }
     if(borders.gfx$zoneid.1[i] == Borders_Clus$V1[j] & borders.gfx$zoneid[i] == Borders_Clus$V2[j])
     {
       borders.gfx$Clus_BorderP[i] <- Borders_Clus$ClusFrontierP[j]
     }
   }
 }

 end_time <- Sys.time()
 Clus_Time <- start_time - end_time

 # Absolute Difference Method #
 start_time <- Sys.time()
 Borders_Prop <- merge(Edges, Data[,c("C28992R", "NWProp")], by.x = "V1", by.y = "C28992R")
 Borders_Prop <- merge(Borders_Prop, Data[,c("C28992R", "NWProp")], by.x = "V2", by.y = "C28992R")
 Borders_Prop$AbsDiff <- abs(Borders_Prop$NWProp.x - Borders_Prop$NWProp.y)

 # Using 75th Quantile to define SF #
 Quantile <- quantile(Borders_Prop$AbsDiff, c(.75))
 Borders_Prop$PropFrontier <- FALSE
 Borders_Prop$PropFrontier[Borders_Prop$AbsDiff >= Quantile] <- TRUE

 borders.gfx$PropFrontier <- NA
 for (i in 1:nrow(borders.gfx))
 {
   for (j in 1:nrow(Borders_Prop))
   {
     if(borders.gfx$zoneid[i] == Borders_Prop$V1[j] & borders.gfx$zoneid.1[i] == Borders_Prop$V2[j])
     {
       borders.gfx$PropFrontier[i] <- Borders_Prop$PropFrontier[j]
     }
     if(borders.gfx$zoneid.1[i] == Borders_Prop$V1[j] & borders.gfx$zoneid[i] == Borders_Prop$V2[j])
     {
       borders.gfx$PropFrontier[i] <- Borders_Prop$PropFrontier[j]
     }
   }
 }


# Social Frontier prevalence #

 sum(borders.gfx$SF == 1)/nrow(borders.gfx)
 sum(borders.gfx$Cls_BrK == 1)/nrow(borders.gfx)
 sum(borders.gfx$Cls_BrP == 1)/nrow(borders.gfx)
 sum(borders.gfx$PrpFrnt == 1)/nrow(borders.gfx)

 # Median Length #
 borders.gfx$Length <- st_length(borders.gfx)
 borders.gfx_Bay <- borders.gfx[borders.gfx$SF == 1,]
 touching_list <- st_intersects(borders.gfx_Bay, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_Bay$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_Bay %>% 
   group_by(identity) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)

 borders.gfx_K <- borders.gfx[borders.gfx$Cls_BrK == 1,]
 touching_list <- st_intersects(borders.gfx_K, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_K$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_K %>% 
   group_by(identity) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)

 borders.gfx_P <- borders.gfx[borders.gfx$Cls_BrP == 1,]
 touching_list <- st_intersects(borders.gfx_P, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_P$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_P %>% 
   group_by(identity) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)

 borders.gfx_Abs <- borders.gfx[borders.gfx$PrpFrnt == 1,]
 touching_list <- st_intersects(borders.gfx_Abs, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_Abs$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_Abs %>% 
   group_by(identity) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)

 # Average length without singles #
 borders.gfx$Length <- st_length(borders.gfx)
 borders.gfx_Bay <- borders.gfx[borders.gfx$SF == 1,]
 touching_list <- st_intersects(borders.gfx_Bay, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_Bay$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_Bay %>% 
   group_by(identity) %>% 
   filter(n() > 1) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)

 borders.gfx_K <- borders.gfx[borders.gfx$Cls_BrK == 1,]
 touching_list <- st_intersects(borders.gfx_K, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_K$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_K %>% 
   group_by(identity) %>% 
   filter(n() > 1) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)
 
 borders.gfx_P <- borders.gfx[borders.gfx$Cls_BrP == 1,]
 touching_list <- st_intersects(borders.gfx_P, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_P$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_P %>% 
   group_by(identity) %>% 
   filter(n() > 1) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)

 borders.gfx_Abs <- borders.gfx[borders.gfx$PrpFrnt == 1,]
 touching_list <- st_intersects(borders.gfx_Abs, sparse = FALSE)
 g <- graph_from_adjacency_matrix(touching_list)

 borders.gfx_Abs$identity <- clusters(g)$membership
 Length_2019 <- borders.gfx_Abs %>% 
   group_by(identity) %>% 
   filter(n() > 1) %>% 
   summarise(total_length = sum(Length))
 median(Length_2019$total_length)

 # Average Difference #
 # Adding NW percentage #
 borders.gfx <- merge(borders.gfx, st_drop_geometry(Data), by.x = "zoneid",
                  by.y = "c289925", all.x = TRUE)

 borders.gfx <- merge(borders.gfx, st_drop_geometry(Data), by.x = "zoned_1",
                  by.y = "c289925", all.x = TRUE)

 borders.gfx$AbsDif <- abs(borders.gfx$NWProp.x - borders.gfx$NWProp.y)*100

 borders.gfx_Bay <- borders.gfx[borders.gfx$SF == 1,]
 median(borders.gfx_Bay$AbsDif)

 borders.gfx_K <- borders.gfx[borders.gfx$Cls_BrK == 1,]
 median(borders.gfx_K$AbsDif)

 borders.gfx_P <- borders.gfx[borders.gfx$Cls_BrP == 1,]
 median(borders.gfx_P$AbsDif)
 
 borders.gfx_Abs <- borders.gfx[borders.gfx$PrpFrnt == 1,]
 median(borders.gfx_Abs$AbsDif)

# Creating true frontiers for simulation #
 # Proportion of NW #
 Data$NWProp <- Data$Non_Wst/Data$Popultn

 # True proportion surface (using clustering) #
 k2 <- kmeans(Data$NWProp, centers = 2, nstart = 25)
 Data$TrueCluster <- k2$cluster
 Data$ClusterInterpretation <- ifelse(Data$TrueCluster == 2, "High", "Low")

 # Adding SF label #
 Edges$TrueBoundary <- rep(NA, nrow(Edges))
 for(i in 1:nrow(Edges))
 {
   Temp1 <- Data$TrClstr[Data$c289925 == Edges$V1[i]]
   Temp2 <- Data$TrClstr[Data$c289925 == Edges$V2[i]]
   Edges$TrueBoundary[i] <- Temp1 != Temp2
 }

# Simulation study - to be repeated on multiple circumstances #
 # Flat proportion surface #
 K <- nrow(Data)
 trueprop.flat <- rep(0.3, K)
 trueprop.flat[Data$TrClstr == 2] <- 0.7

 N <- Data$Popultn
 total.pop.sim <- N

 n.sim <- 100
 results.truepos <- array(NA, c(n.sim, 4))
 colnames(results.truepos) <- c("Bayesian", "K-Means", "PAM", "AbsDiff")
 results.trueneg <- array(NA, c(n.sim, 4))
 colnames(results.trueneg) <- c("Bayesian", "K-Means", "PAM", "AbsDiff")

 set.seed(123)
 for (k in 1:100)
 {
  
   Y <- rbinom(K, total.pop.sim, trueprop.flat)
   Test <- Y/total.pop.sim
   plot(Test, trueprop.flat)
  
   Data$Est <- Y # NW Pop
   Data$EstProp <- Test # NW Prop 
   Data$Popultn <- total.pop.sim # Pop
  
   # Creating 2019 frontiers
   varesults = list()
   unique(Data$compnnt)
  
   for(i in 'Est'){
    
     #List with variable name and the list of results for all components
     varesults[[length(varesults)+1]] <- list(
       'variable' = i,
       'resultset' = getfrontiers(
         Data,
         countcolumn = i,
         trialscolumn = 'Popultn',
         zoneidcolumn = "C28992R",
         iterationcolumn = 'compnnt'))
    
   }
  
  Borders_Bay <- do.call(rbind,lapply(varesults[[1]]$resultset, function(x) x$borders))
  Threshold <- mean(na.omit(Borders_Bay$abs_phi_scaled)) + 1*sd(na.omit(Borders_Bay$abs_phi_scaled))
  Borders_Bay$BayFrontier <- FALSE
  Borders_Bay$BayFrontier[Borders_Bay$frontier == T & Borders_Bay$abs_phi_scaled >= Threshold] <- TRUE
  
  ### Abs Difference Method
  Borders_Prop <- merge(Edges, Data[,c("C28992R","EstProp")], by.x = "V1", by.y = "C28992R")
  Borders_Prop <- merge(Borders_Prop, Data[,c("C28992R","EstProp")], by.x = "V2", by.y = "C28992R")
  Borders_Prop$AbsDiff <- abs(Borders_Prop$EstProp.x - Borders_Prop$EstProp.y)
  
  # Quantile
  Quantile <- quantile(Borders_Prop$AbsDiff, c(.75))
  Borders_Prop$PropFrontier <- FALSE
  Borders_Prop$PropFrontier[Borders_Prop$AbsDiff > Quantile] <- TRUE
  
  ### Clustering Method
  k2 <- kmeans(Data$EstProp, 2, nstart = 25)
  p2 <- pam(Data$EstProp, 2)
  
  ## Adding label to Dataset
  Data$EstClusterK <- k2$cluster
  Data$EstClusterP <- p2$cluster
  
  # Merging edges and clusters
  Borders_Clus <- merge(Edges, Data[,c("C28992R","EstClusterK", "EstClusterP")], by.x = "V1", by.y = "C28992R")
  Borders_Clus <- merge(Borders_Clus, Data[,c("C28992R","EstClusterK", "EstClusterP")], by.x = "V2", by.y = "C28992R")
  
  # Adding cluster label if different
  Borders_Clus$ClusFrontierK <- ifelse(Borders_Clus$EstClusterK.x == Borders_Clus$EstClusterK.y,
                                       FALSE, TRUE)
  
  Borders_Clus$ClusFrontierP <- ifelse(Borders_Clus$EstClusterP.x == Borders_Clus$EstClusterP.y,
                                       FALSE, TRUE)
  
  # Merging to one file
  Edges$Bay_Border <- NA
  for (i in 1:nrow(Edges))
  {
    for (j in 1:nrow(Borders_Bay))
    {
      if(Edges$V1[i] == Borders_Bay$zoneid[j] & Edges$V2[i] == Borders_Bay$zoneid.1[j])
      {
        Edges$Bay_Border[i] <- Borders_Bay$BayFrontier[j]
      }
      if(Edges$V2[i] == Borders_Bay$zoneid[j] & Edges$V1[i] == Borders_Bay$zoneid.1[j])
      {
        Edges$Bay_Border[i] <- Borders_Bay$BayFrontier[j]
      }
    }
  }
  
  Edges$Clus_BorderK <- NA
  for (i in 1:nrow(Edges))
  {
    for (j in 1:nrow(Borders_Clus))
    {
      if(Edges$V1[i] == Borders_Clus$V1[j] & Edges$V2[i] == Borders_Clus$V2[j])
      {
        Edges$Clus_BorderK[i] <- Borders_Clus$ClusFrontierK[j]
      }
      if(Edges$V2[i] == Borders_Clus$V1[j] & Edges$V1[i] == Borders_Clus$V2[j])
      {
        Edges$Clus_BorderK[i] <- Borders_Clus$ClusFrontierK[j]
      }
    }
  }
  
  Edges$Clus_BorderP <- NA
  for (i in 1:nrow(Edges))
  {
    for (j in 1:nrow(Borders_Clus))
    {
      if(Edges$V1[i] == Borders_Clus$V1[j] & Edges$V2[i] == Borders_Clus$V2[j])
      {
        Edges$Clus_BorderP[i] <- Borders_Clus$ClusFrontierP[j]
      }
      if(Edges$V2[i] == Borders_Clus$V1[j] & Edges$V1[i] == Borders_Clus$V2[j])
      {
        Edges$Clus_BorderP[i] <- Borders_Clus$ClusFrontierP[j]
      }
    }
  }
  
  Edges$Prop_Border <- NA
  for (i in 1:nrow(Edges))
  {
    for (j in 1:nrow(Borders_Prop))
    {
      if(Edges$V1[i] == Borders_Prop$V1[j] & Edges$V2[i] == Borders_Prop$V2[j])
      {
        Edges$Prop_Border[i] <- Borders_Prop$PropFrontier[j]
      }
      if(Edges$V2[i] == Borders_Prop$V1[j] & Edges$V1[i] == Borders_Prop$V2[j])
      {
        Edges$Prop_Border[i] <- Borders_Prop$PropFrontier[j]
      }
    }
  }
  
  #### Accuracy Rates for simulation study ####
  # Positive
  Pos <- Edges[Edges$TrueBoundary == TRUE,]
  
  TP_Bay <- sum(Pos$TrueBoundary == Pos$Bay_Border)
  FN_Bay <- sum(Pos$TrueBoundary != Pos$Bay_Border)
  
  TP_ClusK <- sum(Pos$TrueBoundary == Pos$Clus_BorderK)
  FN_ClusK <- sum(Pos$TrueBoundary != Pos$Clus_BorderK)
  
  TP_ClusP <- sum(Pos$TrueBoundary == Pos$Clus_BorderP)
  FN_ClusP <- sum(Pos$TrueBoundary != Pos$Clus_BorderP)
  
  TP_Abs <- sum(Pos$TrueBoundary == Pos$Prop_Border)
  FN_Abs <- sum(Pos$TrueBoundary != Pos$Prop_Border)
  
  results.truepos[k, 1] <- (TP_Bay)/(TP_Bay + FN_Bay)
  results.truepos[k, 2] <- (TP_ClusK)/(TP_ClusK + FN_ClusK)
  results.truepos[k, 3] <- (TP_ClusP)/(TP_ClusP + FN_ClusP)
  results.truepos[k, 4] <- (TP_Abs)/(TP_Abs + FN_Abs)
  
  # Negative
  Neg <- Edges[Edges$TrueBoundary == FALSE,]
  
  TN_Bay <- sum(Neg$TrueBoundary == Neg$Bay_Border)
  FP_Bay <- sum(Neg$TrueBoundary != Neg$Bay_Border)
  
  TN_ClusK <- sum(Neg$TrueBoundary == Neg$Clus_BorderK)
  FP_ClusK <- sum(Neg$TrueBoundary != Neg$Clus_BorderK)
  
  TN_ClusP <- sum(Neg$TrueBoundary == Neg$Clus_BorderP)
  FP_ClusP <- sum(Neg$TrueBoundary != Neg$Clus_BorderP)
  
  TN_Abs <- sum(Neg$TrueBoundary == Neg$Prop_Border)
  FP_Abs <- sum(Neg$TrueBoundary != Neg$Prop_Border)
  
  results.trueneg[k, 1] <- (TN_Bay)/(TN_Bay + FP_Bay)
  results.trueneg[k, 2] <- (TN_ClusK)/(TN_ClusK + FP_ClusK)
  results.trueneg[k, 3] <- (TN_ClusP)/(TN_ClusP + FP_ClusP)
  results.trueneg[k, 4] <- (TN_Abs)/(TN_Abs + FP_Abs)  
 }


# Shuffling Simulation #
 Data <- Data
 Data$pop2019 <- as.numeric(Data$Popultn)
 Data$NW2019 <- as.numeric(Data$Non_Wst)
 Data$Prop2019 <- Data$Non_Wst/Data$Popultn

 shuffles <- 1000
 Frontier_count_2019_Bay <- array(NA, c(shuffles, 4))
 colnames(Frontier_count_2019_Bay) <- c("Frontier_Per", "Frontier_Per_Tot", "Median Length", "Median length without single")
 Frontier_count_2019_K <- array(NA, c(shuffles, 4))
 colnames(Frontier_count_2019_K) <- c("Frontier_Per", "Frontier_Per_Tot", "Median Length", "Median length without single")
 Frontier_count_2019_P <- array(NA, c(shuffles, 4))
 colnames(Frontier_count_2019_P) <- c("Frontier_Per", "Frontier_Per_Tot", "Median Length", "Median length without single")
 Frontier_count_2019_Abs <- array(NA, c(shuffles, 4))
 colnames(Frontier_count_2019_Abs) <- c("Frontier_Per", "Frontier_Per_Tot", "Median Length", "Median length without single")
 set.seed(1234)

 for (k in 1:1000){
  Temp_vector = subset(Data, select = c("c289925", "Popultn", "Non_Wst"))
  # Dropping geometry
  Test <- st_drop_geometry(Temp_vector)
  Test <- Test[sample(1:nrow(Test)),]
  
  # Add back into dataset to include geometry
  Temp_vector[c("c289925", "Popultn", "Non_Wst")] = Test
  #Temp_vector$compnnt <- Data$compnnt
  
  # #Use spdep to get contiguity matrix (1 if neighbours, 0 otherwise)
  w.nb <- poly2nb(as_Spatial(Temp_vector),row.names = Temp_vector$c289925)
  
  w <- nb2mat(w.nb, style = "B", zero.policy = T) # B = binary
  
  colnames(w) <- Temp_vector$c289925
  #use igraph to extract the separate components
  adjm <- graph_from_adjacency_matrix(w,mode = 'undirected')
  Temp_vector$compnnt <- clusters(adjm)$membership
  plot(Temp_vector['compnnt'])
  
  # Remove zeros and no neighbours
  # ##  Creating the contiguity matrix
  W.nb <- poly2nb(Temp_vector %>% as('Spatial'),
                  queen = F,
                  row.names = Temp_vector$c289925) 
  
  # #So fine to go ahead with getting matrix
  W <- nb2mat(W.nb, style = "B",zero.policy = T)
  colnames(W) <- Temp_vector$c289925
  #W[1:5, 1:5]
  #
  # # Removing cells with non-bordering
  #
  n.neighbours <- apply(W, 1, sum)
  Data_2019 <- Temp_vector[which(n.neighbours > 0),]
  W.final <- W[which(n.neighbours > 0),which(n.neighbours > 0)]
  plot(Data_2019['compnnt'])
  #
  # #Removing component with less than 3 cells
  Data_2019 <- Data_2019 %>%
    group_by(compnnt) %>%
    mutate(componentcount = n()) %>%
    filter(componentcount > 5) %>%
    select(-componentcount) %>%
    ungroup()
  
  # #Check reduced map
  plot(Data_2019['compnnt'])
  Data_2019$compnnt <- as.factor(Data_2019$compnnt)
  
  # Creating 2019 frontiers
  varesults = list()
  unique(Data_2019$compnnt)
  for(i in 'Non_Wst'){
    
    #List with variable name and the list of results for all components
    varesults[[length(varesults)+1]] <- list(
      'variable' = i,
      'resultset' = getfrontiers(
        Data_2019,
        countcolumn = i,
        trialscolumn = 'Popultn',
        zoneidcolumn = "c289925",
        iterationcolumn = 'compnnt'))
    
  }
  
  Borders_Bay <- do.call(rbind,lapply(varesults[[1]]$resultset, function(x) x$borders))
  Threshold <- mean(Borders_Bay$abs_phi_scaled) + 1*sd(Borders_Bay$abs_phi_scaled)
  Borders_Bay$BayFrontier <- FALSE
  Borders_Bay$BayFrontier[Borders_Bay$frontier == T & Borders_Bay$abs_phi_scaled >= Threshold] <- TRUE

  # Frontier model
  # Identifying borders/boundaries in matrix
  W.nb <- poly2nb(Data_2019 %>% as('Spatial'),
                  queen = F,
                  row.names = Data_2019$c289925) 
  
  W <- nb2mat(W.nb, style = "B",zero.policy = T) # B = binary
  colnames(W) <- Data_2019$c289925
  # Remove upper Tri
  W.remove <- upper.tri.remove(W)
  
  # List of edges
  g <- graph.adjacency(W.remove)
  edgelist <- as.data.frame(as.matrix(get.edgelist(g)))
  
  ### Clustering
  Data_2019$Prop <- Data_2019$Non_Wst/Data_2019$Popultn
  ### Clustering Method
  k2 <- kmeans(Data_2019$Prop, 2)
  p2 <- pam(Data_2019$Prop, 2)
  
  ## Adding label to dataset
  Data_2019$ClusterK <- k2$cluster
  Data_2019$ClusterP <- p2$cluster
  
  # Merging edges and clusters
  
  edgelist <- merge(edgelist, Data_2019[,c("c289925","ClusterK", "ClusterP")], by.x = "V1", by.y = "c289925")
  edgelist <- merge(edgelist, Data_2019[,c("c289925","ClusterK", "ClusterP")], by.x = "V2", by.y = "c289925")
  
  # Adding cluster label if different
  edgelist$ClusFrontierK <- ifelse(edgelist$ClusterK.x == edgelist$ClusterK.y,
                                   FALSE, TRUE)
  
  edgelist$ClusFrontierP <- ifelse(edgelist$ClusterP.x == edgelist$ClusterP.y,
                                   FALSE, TRUE)
  
  Borders_Bay$Clus_BorderK <- NA
  for (i in 1:nrow(Borders_Bay))
  {
    for (j in 1:nrow(edgelist))
    {
      if(Borders_Bay$zoneid[i] == edgelist$V1[j] & Borders_Bay$zoneid.1[i] == edgelist$V2[j])
      {
        Borders_Bay$Clus_BorderK[i] <- edgelist$ClusFrontierK[j]
      }
      if(Borders_Bay$zoneid.1[i] == edgelist$V1[j] & Borders_Bay$zoneid[i] == edgelist$V2[j])
      {
        Borders_Bay$Clus_BorderK[i] <- edgelist$ClusFrontierK[j]
      }
    }
  }
  
  Borders_Bay$Clus_BorderP <- NA
  for (i in 1:nrow(Borders_Bay))
  {
    for (j in 1:nrow(edgelist))
    {
      if(Borders_Bay$zoneid[i] == edgelist$V1[j] & Borders_Bay$zoneid.1[i] == edgelist$V2[j])
      {
        Borders_Bay$Clus_BorderP[i] <- edgelist$ClusFrontierP[j]
      }
      if(Borders_Bay$zoneid.1[i] == edgelist$V1[j] & Borders_Bay$zoneid[i] == edgelist$V2[j])
      {
        Borders_Bay$Clus_BorderP[i] <- edgelist$ClusFrontierP[j]
      }
    }
  }
  
  ### Abs Difference Method
  Data_2019$Prop <- Data_2019$Non_Wst/Data_2019$Popultn
  
  edgelist <- merge(edgelist, Data_2019[,c("c289925","Prop")], by.x = "V1", by.y = "c289925")
  edgelist <- merge(edgelist, Data_2019[,c("c289925","Prop")], by.x = "V2", by.y = "c289925")
  
  edgelist$abs_contig_diff = abs(edgelist$Prop.x - edgelist$Prop.y)
  
  # Quantile
  Quantile <- quantile(edgelist$abs_contig_diff, c(.75))
  
  # 75th Quantile
  edgelist$PropFrontier <- FALSE
  edgelist$PropFrontier[edgelist$abs_contig_diff > Quantile] <- TRUE
  
  Borders_Bay$PropFrontier <- NA
  for (i in 1:nrow(Borders_Bay))
  {
    for (j in 1:nrow(edgelist))
    {
      if(Borders_Bay$zoneid[i] == edgelist$V1[j] & Borders_Bay$zoneid.1[i] == edgelist$V2[j])
      {
        Borders_Bay$PropFrontier[i] <- edgelist$PropFrontier[j]
      }
      if(Borders_Bay$zoneid.1[i] == edgelist$V1[j] & Borders_Bay$zoneid[i] == edgelist$V2[j])
      {
        Borders_Bay$PropFrontier[i] <- edgelist$PropFrontier[j]
      }
    }
  }
  
  Count_Bay <- sum(Borders_Bay$BayFrontier == T)
  Count_K <- sum(Borders_Bay$Clus_BorderK == T)
  Count_P <- sum(Borders_Bay$Clus_BorderP == T)
  Count_Abs <- sum(Borders_Bay$PropFrontier == T)
  
  Frontier_count_2019_Bay[k,1] <- (Count_Bay/nrow(Borders_Bay))
  Frontier_count_2019_K[k,1] <- (Count_K/nrow(Borders_Bay))
  Frontier_count_2019_P[k,1] <- (Count_P/nrow(Borders_Bay))
  Frontier_count_2019_Abs[k,1] <- (Count_Abs/nrow(Borders_Bay))
  
  Frontier_count_2019_Bay[k,2] <- (Count_Bay/nrow(edgelist))
  Frontier_count_2019_K[k,2] <- (Count_K/nrow(edgelist))
  Frontier_count_2019_P[k,2] <- (Count_P/nrow(edgelist))
  Frontier_count_2019_Abs[k,2] <- (Count_Abs/nrow(edgelist))
  
  ####
  # Frontier Length
  ####
  # Selecting adjacent social frontiers
  True <- 
    Borders_Bay %>% subset(BayFrontier == TRUE)
  
  touching_list <- st_intersects(True, sparse = FALSE)
  g <- graph_from_adjacency_matrix(touching_list)
  
  # Adding label on the cluster of borders
  True$id <- clusters(g)$membership
  True$Length <- 500
  
  # Average length of total frontiers
  Length_Bay_2019 <- True %>% 
    group_by(id) %>% 
    summarise(Length = sum(Length))
  
  Frontier_count_2019_Bay[k,3] <- median(Length_Bay_2019$Length)
  
  Length_Bay_2019_No <- Length_Bay_2019 %>% filter(Length > 500)
  Frontier_count_2019_Bay[k,4] <- median(Length_Bay_2019_No$Length)
  
  ####
  # Frontier Length
  ####
  # Selecting adjacent social frontiers
  True <- 
    Borders_Bay %>% subset(Clus_BorderK == TRUE)
  
  touching_list <- st_intersects(True, sparse = FALSE)
  g <- graph_from_adjacency_matrix(touching_list)
  
  # Adding label on the cluster of borders
  True$id <- clusters(g)$membership
  True$Length <- 500
  
  # Average length of total frontiers
  Length_K_2019 <- True %>% 
    group_by(id) %>% 
    summarise(Length = sum(Length))
  
  Frontier_count_2019_K[k,3] <- median(Length_K_2019$Length)
  
  Length_K_2019_No <- Length_K_2019 %>% filter(Length > 500)
  Frontier_count_2019_K[k,4] <- median(Length_K_2019_No$Length)
  
  ####
  # Frontier Length
  ####
  # Selecting adjacent social frontiers
  True <- 
    Borders_Bay %>% subset(Clus_BorderP == TRUE)
  
  touching_list <- st_intersects(True, sparse = FALSE)
  g <- graph_from_adjacency_matrix(touching_list)
  
  # Adding label on the cluster of borders
  True$id <- clusters(g)$membership
  True$Length <- 500
  
  # Average length of total frontiers
  Length_P_2019 <- True %>% 
    group_by(id) %>% 
    summarise(Length = sum(Length))
  
  Frontier_count_2019_P[k,3] <- median(Length_P_2019$Length)
  
  Length_P_2019_No <- Length_P_2019 %>% filter(Length > 500)
  Frontier_count_2019_P[k,4] <- median(Length_P_2019_No$Length)
  
  ####
  # Frontier Length
  ####
  # Selecting adjacent social frontiers
  True <- 
    Borders_Bay %>% subset(PropFrontier == TRUE)
  
  touching_list <- st_intersects(True, sparse = FALSE)
  g <- graph_from_adjacency_matrix(touching_list)
  
  # Adding label on the cluster of borders
  True$id <- clusters(g)$membership
  True$Length <- 500
  
  Length_Abs_2019 <- True %>% 
    group_by(id) %>%
    summarise(Length = sum(Length))
  
  Frontier_count_2019_Abs[k,3] <- median(Length_Abs_2019$Length)
  
  Length_Abs_2019_No <- Length_Abs_2019 %>% filter(Length > 500)
  Frontier_count_2019_Abs[k,4] <- median(Length_Abs_2019_No$Length)
  
  Frontier_count_2019_Abs <- as.data.frame(Frontier_count_2019_Abs)
  Frontier_count_2019_Bay <- as.data.frame(Frontier_count_2019_Bay)
  Frontier_count_2019_K <- as.data.frame(Frontier_count_2019_K)
  Frontier_count_2019_P <- as.data.frame(Frontier_count_2019_P)
 }


