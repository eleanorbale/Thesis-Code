#### R Code for Paper Three ####
 #### Loading Packages ####
 library(haven)
 library(tidyverse)
 library(data.table)
 library(MatchIt)
 library(Hmisc)
 library(xlsx)
 library(readxl)
 library(DescTools)

 #### 5 frontiers vs 0 ####
 # Removing those without outcome #
 Data <- Data %>% filter(!is.na(Income_20) & !is.na(Income_21) & !is.na(Income_22) &
                          !is.na(Income_23) & !is.na(Income_24) & !is.na(Income_25))
 Data <- Data %>% filter(Income_20 > 0 & Income_21 > 0 & Income_22 > 0 & Income_23 > 0 & Income_24 > 0 & Income_25 > 0)
 Data <- Data %>% filter(!is.na(Education_Years_20) & !is.na(Education_Years_21) & !is.na(Education_Years_22) &
                          !is.na(Education_Years_23) & !is.na(Education_Years_24) & !is.na(Education_Years_25))

 
# Adding Missing Variable Indicator #
 Data$MissingMotherAgeAtBirth <- ifelse(is.na(Data$MotherAgeAtBirth), 1, 0)
 Data$MissingFatherAgeAtBirth <- ifelse(is.na(Data$FatherAgeAtBirth), 1, 0)
 Data$MissingMotherEd <- ifelse(is.na(Data$Mum_Ed_10), 1, 0)
 Data$MissingDadEd <- ifelse(is.na(Data$Dad_Ed_10), 1, 0)
 Data$MissingPopulation <- ifelse(is.na(Data$Population), 1, 0)
 Data$MissingNW <- ifelse(is.na(Data$NW), 1, 0)
 Data$MissingWork <- ifelse(is.na(Data$Work), 1, 0)
 Data$MissingEm <- ifelse(is.na(Data$Em), 1, 0)
 Data$MissingGridCellIncome <- ifelse(is.na(Data$GridCellIncome), 1, 0)
 Data$MissingHouseholdIncome <- ifelse(is.na(Data$HouseholdIncome), 1, 0)
 Data$MissingParentsStatus <- ifelse(is.na(Data$ParentsStatus), 1, 0)
 Data$MissingSECM_Mum <- ifelse(is.na(Data$SECM_Mum), 1, 0)
 Data$MissingSECM_Dad <- ifelse(is.na(Data$SECM_Dad), 1, 0)
 Data$MissingHouseType10 <- ifelse(is.na(Data$HouseType10), 1, 0)
 Data$MissingMedHouseValue_3_10 <- ifelse(is.na(Data$MedHouseValue_3_10), 1, 0)
 Data$MissingMedGridCellHouseValue_3_10 <- ifelse(is.na(Data$MedGridCellHouseValue_3_10), 1, 0)
 Data$MissingSFPer <- ifelse(is.na(Data$SFPer), 1, 0)
 Data$MissingAverageHouseholdIncome <- ifelse(is.na(Data$AverageHouseholdIncome), 1, 0)
 Data$MissingGridCellIncomeAverage <- ifelse(is.na(Data$GridCellIncomeAverage), 1, 0)

# Missing Data Imputation #
 Data$MotherAgeAtBirth[is.na(Data$MotherAgeAtBirth)] <- median(Data$MotherAgeAtBirth, na.rm = T)
 Data$FatherAgeAtBirth[is.na(Data$FatherAgeAtBirth)] <- median(Data$FatherAgeAtBirth, na.rm = T)
 Data$Mum_Ed_10[is.na(Data$Mum_Ed_10)] <- Mode(na.omit(Data$Mum_Ed_10))
 Data$Dad_Ed_10[is.na(Data$Dad_Ed_10)] <- Mode(na.omit(Data$Dad_Ed_10))
 Data$Population[is.na(Data$Population)] <- median(Data$Population, na.rm = T)
 Data$NW[is.na(Data$NW)] <- median(Data$NW, na.rm = T)
 Data$Work[is.na(Data$Work)] <- median(Data$Work, na.rm = T)
 Data$Em[is.na(Data$Em)] <- median(Data$Em, na.rm = T)
 Data$HouseholdIncome[is.na(Data$HouseholdIncome)] <- median(Data$HouseholdIncome, na.rm = T)
 Data$ParentsStatus[is.na(Data$ParentsStatus)] <- Mode(na.omit(Data$ParentsStatus))
 Data$GridCellIncome[is.na(Data$GridCellIncome)] <- median(Data$GridCellIncome, na.rm = T)
 Data$SECM_Mum[is.na(Data$SECM_Mum)] <- Mode(na.omit(Data$SECM_Mum))
 Data$SECM_Dad[is.na(Data$SECM_Dad)] <- Mode(na.omit(Data$SECM_Dad))
 Data$HouseType10[is.na(Data$HouseType10)] <- Mode(na.omit(Data$HouseType10))
 Data$MedHouseValue_3_10[is.na(Data$MedHouseValue_3_10)] <- median(Data$MedHouseValue_3_10, na.rm = T)
 Data$MedGridCellHouseValue_3_10[is.na(Data$MedGridCellHouseValue_3_10)] <- median(Data$MedGridCellHouseValue_3_10, na.rm = T)
 Data$SFPer[is.na(Data$SFPer)] <- median(Data$SFPer, na.rm = T)
 Data$AverageHouseholdIncome[is.na(Data$AverageHouseholdIncome)] <- median(Data$AverageHouseholdIncome, na.rm = T)
 Data$GridCellIncomeAverage[is.na(Data$GridCellIncomeAverage)] <- median(Data$GridCellIncomeAverage, na.rm = T)

# Defining Frontier Level #
 Data$Frontier11_15 <- ifelse(Data$SF_11 == 1 & Data$SF_12 == 1 & Data$SF_13 == 1 &
                               Data$SF_14 == 1 & Data$SF_15 == 1, 1, 0)
 Data$Frontier11_15 <- as.factor(Data$Frontier11_15)

# Initial Matching #
 Match_Initial <- matchit(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                           NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed +
                           ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth +
                           MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                           MissingSECM_Dad + MissingHouseType10 + Population + NW + Work + Em + HouseValue10 + GridHouseAvg + HouseholdIncome +
                           GridCellIncome + MissingPopulation + MissingNW + MissingWork + MissingEm +
                           MissingGridCellIncome + MissingHouseholdIncome,
                         data = Data,
                         method = NULL,
                         distance = "glm")

 Match_Average <- matchit(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                           NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed +
                           ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth +
                            MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                           MissingSECM_Dad + MissingHouseType10 + MedHouseValue_3_10 + AvgPop_3_10 + AvgNW_3_10 + AvgUnemploy_3_10 +
                           AvgWorkAge_3_10 + MedGridCellHouseValue_3_10 + SFPer + AverageHouseholdIncome + GridCellIncomeAverage +
                           MissingMedHouseValue + MissingMedGridCellHouseValue + MissingSFPer + MissingAvgHouseIncome +
                           MissingGridCellIncomeAvg,
                         data = Data,
                         method = NULL,
                         distance = "glm")

# Overlapping Support #
  m_mps <- glm(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                 NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed + 
                 ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth + 
                 MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                 MissingSECM_Dad + MissingHouseType10 + Population + NW + Work + Em + HouseValue10 + GridHouseAvg + HouseholdIncome +
                 GridCellIncome + MissingPopulation + MissingNW + MissingWork + MissingEm +  
                 MissingGridCellIncome + MissingHouseholdIncome,
               family = binomial(),
               data = Data)
  summary(m_mps)

  prs_df <- data.frame(pr_score = predict(m_mps, type = "response"),
                       SF = m_mps$model$Frontier11_15)
  
  ggplot(prs_df) + 
    geom_density(aes(x = pr_score, fill = SF), alpha = 0.5) +
    scale_fill_manual(values = c("#D55E00", "#009E73"), labels = c("Non Social Frontier", "Social Frontier")) +
    xlab("Propensity Score") + 
    ylab("") +
    labs(title = "Region of Common Support - Matching at 10",
         caption = "Data Source: Statistics Netherlands (CBS)\n
         Matching those who lived near a frontier for all 5 years between 11 and 15 and those who did not.\n
         353,038 Observations") +
    theme(legend.title = element_blank(),
          legend.position = "bottom",
          plot.caption = element_text(size = 15),
          plot.title = element_text(size = 30, hjust = 0.5),
          axis.text = element_text(size = 20),
          axis.title = element_text(size = 25),
          legend.text = element_text(size = 20))
  
# Propensity Score #
  m_mps <- glm(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                 NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed + 
                 ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth + 
                 MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                 MissingSECM_Dad + MissingHouseType10 + MedHouseValue_3_10 + AvgPop_3_10 + AvgNW_3_10 + AvgUnemploy_3_10 +
                 AvgWorkAge_3_10 + MedGridCellHouseValue_3_10 + SFPer + AverageHouseholdIncome + GridCellIncomeAverage +
                 MissingMedHouseValue + MissingMedGridCellHouseValue + MissingSFPer + MissingAvgHouseIncome + 
                 MissingGridCellIncomeAvg,
               family = binomial(),
               data = Data)
  summary(m_mps)
  prs_df <- data.frame(pr_score = predict(m_mps, type = "response"),
                       SF = m_mps$model$Frontier11_15)

 
# Matching #
 # CEM matching #
 m.out6 <- matchit(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                     NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed + 
                     ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth + 
                     MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                     MissingSECM_Dad + MissingHouseType10 + Population + NW + Work + Em + HouseValue10 + GridHouseAvg + HouseholdIncome +
                     GridCellIncome + MissingPopulation + MissingNW + MissingWork + MissingEm +  
                     MissingGridCellIncome + MissingHouseholdIncome,
                   data = Data,
                   method = "cem",
                   distance = "glm")
 # quick matching ##
 m.out7 <- matchit(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                     NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed + 
                     ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth + 
                     MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                     MissingSECM_Dad + MissingHouseType10 + Population + NW + Work + Em + HouseValue10 + GridHouseAvg + HouseholdIncome +
                     GridCellIncome + MissingPopulation + MissingNW + MissingWork + MissingEm +  
                     MissingGridCellIncome + MissingHouseholdIncome,
                   data = Data,
                   method = "quick",
                   distance = "glm")

 # nearest matching ##
 m.out1 <- matchit(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                     NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed + 
                     ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth + 
                     MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                     MissingSECM_Dad + MissingHouseType10 + Population + NW + Work + Em + HouseValue10 + GridHouseAvg + HouseholdIncome +
                     GridCellIncome + MissingPopulation + MissingNW + MissingWork + MissingEm +  
                     MissingGridCellIncome + MissingHouseholdIncome,
                   data = Data,
                   method = "nearest",
                   distance = "glm")

 # nearestreplacement matching #
 m.out2 <- matchit(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                    NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed + 
                    ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth + 
                    MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                    MissingSECM_Dad + MissingHouseType10 + Population + NW + Work + Em + HouseValue10 + GridHouseAvg + HouseholdIncome +
                    GridCellIncome + MissingPopulation + MissingNW + MissingWork + MissingEm +  
                    MissingGridCellIncome + MissingHouseholdIncome,
                  data = Data,
                  method = "nearest",
                  replace = TRUE,
                  distance = "glm")

 # subclass matching ##
 m.out3 <- matchit(Frontier11_15 ~ Gender +  MotherAgeAtBirth + FatherAgeAtBirth + NonWesternCoBInd + NonWesternCoBMother +
                    NonWesternCoBFather + Mum_Ed_10 + Dad_Ed_10 + NUTS_Code + Mum_Employed + Dad_Employed + 
                    ParentsStatus + SECM_Mum + SECM_Dad + HouseUsage + HouseType10 + GridHouseType + MissingMotherAgeAtBirth + 
                    MissingFatherAgeAtBirth + MissingMotherEd + MissingDadEd + MissingParentsStatus + MissingSECM_Mum +
                    MissingSECM_Dad + MissingHouseType10 + Population + NW + Work + Em + HouseValue10 + GridHouseAvg + HouseholdIncome +
                    GridCellIncome + MissingPopulation + MissingNW + MissingWork + MissingEm +  
                    MissingGridCellIncome + MissingHouseholdIncome,
                  data = Data,
                  method = "subclass",
                  distance = "glm")

# Causal Effects - Nearest Neighbour with Replacement #
 Matched_Data_Rep <- get_matches(m.out2, data = Data, distance = "prop.score")
 newdata <- subset(Matched_Data_Rep, Frontier11_15 == 1)

# Income at 20 #
 reg <- lm(Income_20 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
            NonWesternCoBInd + NonWesternCoBMother +
            NonWesternCoBFather + highest_education + 
            NUTS_Code + Mum_Employed + Dad_Employed +
            ParentsStatus + SECM_Mum + SECM_Dad + 
            HouseType10 + GridHouseType + 
            MissingMotherAgeAtBirth +
            MissingFatherAgeAtBirth + MissinghighestEd + 
            MissingParentsStatus + MissingSECM_Mum +
            MissingSECM_Dad + MissingHouseType10 + 
            Population + NW + Work + Em + HouseValue10 + 
            GridHouseAvg + HouseholdIncome +
            GridCellIncome + MissingPopulation + MissingNW + 
            MissingWork + MissingEm +
            MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT #
 ATT_20 <- avg_comparisons(reg, 
                variables = "Frontier11_15",
                vcov = ~subclass + id,
                newdata = newdata,
                wts = newdata$weights)

 # ATE #
 ATE_20 <- avg_comparisons(reg, 
                variables = "Frontier11_15",
                vcov = ~subclass + id,
                wts = Data$weights)

 # Income at 21 #
 reg <- lm(Income_21 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT #
 ATT_21 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE #
 ATE_21 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Income at 22 #
 reg <- lm(Income_22 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT #
 ATT_22 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE #
 ATE_22 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Income at 23 #
 reg <- lm(Income_23 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT #
 ATT_23 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE #
 ATE_23 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Income at 24 #
 reg <- lm(Income_24 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT #
 ATT_24 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE #
 ATE_24 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Income at 25 #
 reg <- lm(Income_25 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT #
 ATT_25 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE #
 ATE_25 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Education_Years at 20 #
 reg <- lm(Education_Years_20 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT_Education #
 ATT_Education_20 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE_Education #
 ATE_Education_20 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Education_Years at 21 #
 reg <- lm(Education_Years_21 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT_Education #
 ATT_Education_21 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE_Education #
 ATE_Education_21 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Education_Years at 22 #
 reg <- lm(Education_Years_22 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT_Education #
 ATT_Education_22 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE_Education #
 ATE_Education_22 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Education_Years at 23 #
 reg <- lm(Education_Years_23 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT_Education #
 ATT_Education_23 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE_Education #
 ATE_Education_23 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Education_Years at 24 #
 reg <- lm(Education_Years_24 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT_Education #
 ATT_Education_24 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE_Education #
 ATE_Education_24 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)

 # Education_Years at 25 #
 reg <- lm(Education_Years_25 ~ Frontier11_15* (Gender +  MotherAgeAtBirth + FatherAgeAtBirth + 
                                        NonWesternCoBInd + NonWesternCoBMother +
                                        NonWesternCoBFather + highest_education + 
                                        NUTS_Code + Mum_Employed + Dad_Employed +
                                        ParentsStatus + SECM_Mum + SECM_Dad + 
                                        HouseType10 + GridHouseType + 
                                        MissingMotherAgeAtBirth +
                                        MissingFatherAgeAtBirth + MissinghighestEd + 
                                        MissingParentsStatus + MissingSECM_Mum +
                                        MissingSECM_Dad + MissingHouseType10 + 
                                        Population + NW + Work + Em + HouseValue10 + 
                                        GridHouseAvg + HouseholdIncome +
                                        GridCellIncome + MissingPopulation + MissingNW + 
                                        MissingWork + MissingEm +
                                        MissingGridCellIncome + MissingHouseholdIncome),
          data = Matched_Data_Rep,
          weights = weights)

 # ATT_Education #
 ATT_Education_25 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          newdata = newdata,
                          wts = newdata$weights)

 # ATE_Education #
 ATE_Education_25 <- avg_comparisons(reg, 
                          variables = "Frontier11_15",
                          vcov = ~subclass + id,
                          wts = Data$weights)
