

#Write files for FSR -------------------------

library(tidyverse)
library(ggplot2)
library(ggrepel)
library(openxlsx)

assessment.year <- 2026

direct <- "Y:/Inshore/Assessment/BoF/"

#CHECK ON PROB ABOVE USR/LRP:
#1A
load(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1A/Model_results_and_diagnostics_2026_1A.RData"))
prob.above.USR
prob.above.LRP
prob.in.cautious <- prob.above.LRP - prob.above.USR
prob.in.cautious
(1-prob.above.LRP) + prob.above.USR + prob.in.cautious == 1

#1B
load(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1B/Model_results_and_diagnostics_2026_1B.RData"))
prob.above.USR
prob.above.LRP
prob.in.cautious <- prob.above.LRP - prob.above.USR
prob.in.cautious
(1-prob.above.LRP) + prob.above.USR + prob.in.cautious == 1

#prob.in.cautious <- 1-(prob.above.USR - (1-prob.above.LRP))
#prob.in.cautious

#3
load(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA3/Model_results_and_diagnostics_2026_3.RData"))
prob.above.USR
prob.above.LRP
prob.in.cautious <- prob.above.LRP - prob.above.USR
prob.in.cautious
(1-prob.above.LRP) + prob.above.USR + prob.in.cautious == 1

#4
load(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA4/Model_results_and_diagnostics_2026_4.RData"))
prob.above.USR
prob.above.LRP
prob.in.cautious <- prob.above.LRP - prob.above.USR
prob.in.cautious
(1-prob.above.LRP) + prob.above.USR + prob.in.cautious == 1

#6
load(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA6/Model_results_and_diagnostics_2026_6.RData"))
prob.above.USR
prob.above.LRP
prob.in.cautious <-  prob.above.LRP - prob.above.USR
prob.in.cautious
(1-prob.above.LRP) + prob.above.USR + prob.in.cautious == 1

#PROPORTIONAL NATRUAL MORTALITY -------------------------

#SPA1A---------------------------

    modfile.1A <- read.xlsx(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1A/SPA1A_ModelData_R_2026-10-16.xlsx"),sheet = "AlignedForModel", cols=1:13) #CHECK FILE NAME
    mod.sum.1A <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1A/Spa1AModelOutput.csv"))
    
    colnames(mod.sum.1A) <- c("vars", "mean", "sd", "2.5%", "25%", "median", "75%", "97.5%", "Rhat", "n.eff")
    m.rows.1A <- grep("^m\\[", mod.sum.1A$vars)
    m.1A <- mod.sum.1A[m.rows.1A, ]
    # convert inst mort to prop mort
    m.prop.1A <- m.1A
    m.prop.1A[2:8] <- signif(1-exp(-m.prop.1A[2:8]),2)
    
    years.1A <- modfile.1A %>%
      select(YearSurvey)
    
    mort.1A <- cbind(years.1A, m.prop.1A$median)
    mort.1A <- mort.1A |>
      dplyr::rename("m.prop" = "m.prop.1A$median") %>% 
      mutate(Area = "SPA1A")
    
#SPA1B---------------------------   
  
    modfile.1B <- read.xlsx(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1B/SPA1B_ModelData_R_2026-10-16.xlsx"),sheet = "AlignedForModel", cols=1:13)#CHECK FILE NAME
    mod.sum.1B <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1B/Spa1BModelOutput.csv"))
  
    colnames(mod.sum.1B) <- c("vars", "mean", "sd", "2.5%", "25%", "median", "75%", "97.5%", "Rhat", "n.eff")
    m.rows.1B <- grep("^m\\[", mod.sum.1B$vars)
    m.1B <- mod.sum.1B[m.rows.1B, ]
    # convert inst mort to prop mort
    m.prop.1B <- m.1B
    m.prop.1B[2:8] <- signif(1-exp(-m.prop.1B[2:8]),2)
    
    years.1B <- modfile.1B %>%
      select(YearSurvey)
    
    mort.1B <- cbind(years.1B, m.prop.1B$median)
    mort.1B <- mort.1B |>
      dplyr::rename("m.prop" = "m.prop.1B$median") %>% 
      mutate(Area = "SPA1B")
    
  #SPA3---------------------------      
    
    modfile.3 <- read.xlsx(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA3/SPA3_ModelData_R_2026-10-16.xlsx"),sheet = "AlignedForModel", cols=1:13)#CHECK FILE NAME
    mod.sum.3 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA3/Spa3ModelOutput.csv"))
    
    colnames(mod.sum.3) <- c("vars", "mean", "sd", "2.5%", "25%", "median", "75%", "97.5%", "Rhat", "n.eff")
    m.rows.3 <- grep("^m\\[", mod.sum.3$vars)
    m.3 <- mod.sum.3[m.rows.3, ]
    # convert inst mort to prop mort
    m.prop.3 <- m.3
    m.prop.3[2:8] <- signif(1-exp(-m.prop.3[2:8]),2)
    
    years.3 <- modfile.3 %>%
      select(YearSurvey)
    
    mort.3 <- cbind(years.3, m.prop.3$median)
    mort.3 <- mort.3 |>
      dplyr::rename("m.prop" = "m.prop.3$median") %>% 
      mutate(Area = "SPA3")
    
  #SPA4--------------------------- 
    
    modfile.4 <- read.xlsx(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA4/SPA4_ModelData_R_2026-10-19.xlsx"),sheet = "AlignedForModel", cols=1:13)#CHECK FILE NAME
    mod.sum.4 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA4/Spa4ModelOutput.csv"))
    
    colnames(mod.sum.4) <- c("vars", "mean", "sd", "2.5%", "25%", "median", "75%", "97.5%", "Rhat", "n.eff")
    m.rows.4 <- grep("^m\\[", mod.sum.4$vars)
    m.4 <- mod.sum.4[m.rows.4, ]
    # convert inst mort to prop mort
    m.prop.4 <- m.4
    m.prop.4[2:8] <- signif(1-exp(-m.prop.4[2:8]),2)
    
    years.4 <- modfile.4 %>%
      select(YearSurvey)
    
    mort.4 <- cbind(years.4, m.prop.4$median)
    mort.4 <- mort.4 |>
      dplyr::rename("m.prop" = "m.prop.4$median") %>% 
      mutate(Area = "SPA4")
    
#SPA6---------------------------  

    modfile.6 <- read.xlsx(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA6/SPA6_ModelData_R_2026-10-19.xlsx"),sheet = "AlignedForModel", cols=1:13)#CHECK FILE NAME
    mod.sum.6 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA6/Spa6ModelOutput.csv"))
  
    colnames(mod.sum.6) <- c("vars", "mean", "sd", "2.5%", "25%", "median", "75%", "97.5%", "Rhat", "n.eff")
    m.rows.6 <- grep("^m\\[", mod.sum.6$vars)
    m.6 <- mod.sum.6[m.rows.6, ]
    # convert inst mort to prop mort
    m.prop.6 <- m.6
    m.prop.6[2:8] <- signif(1-exp(-m.prop.6[2:8]),2)
    
    years.6 <- modfile.6 %>%
      select(YearSurvey)
    
    mort.6 <- cbind(years.6, m.prop.6$median)
    mort.6 <- mort.6 |>
      dplyr::rename("m.prop" = "m.prop.6$median") %>% 
      mutate(Area = "SPA6")
  
#Combine--------------------------------------------
  
all.mort <- rbind(mort.1A, mort.1B, mort.3, mort.4, mort.6)
    
write.csv(all.mort, paste0(direct,assessment.year,"/Assessment/Data/Model/BoF_Proportional_Natural_Mortality_",assessment.year,".csv"), row.names = F)
    
###########################################################################################################################################################

#EXPLOITATION -------------------------

#SPA1A---------------------------

mu.1A <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1A/spa1aModelOutput.csv"), header=T)
mu.1A <- mu.1A %>%
  filter(str_detect(X, "mu")) %>%
  mutate(X = parse_number(X)) %>%
  arrange(X) %>% 
  mutate(Area = "SPA1A")
mu.1A$X <- c((1997):(1996+nrow(mu.1A)))

#range(mu.1A %>% filter(X %in% 2017:2026) %>% select(X50.) %>% pull())

#SPA1B---------------------------   

mu.1B <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA1B/spa1BModelOutput.csv"), header=T)
mu.1B <- mu.1B %>%
  filter(str_detect(X, "mu")) %>%
  mutate(X = parse_number(X)) %>%
  arrange(X)%>% 
  mutate(Area = "SPA1B")
mu.1B$X <- c((1997):(1996+nrow(mu.1B)))

#range(mu.1B %>% filter(X %in% 2017:2026) %>% select(X50.) %>% pull())

#SPA3---------------------------      

mu.3 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA3/spa3ModelOutput.csv"), header=T)
mu.3 <- mu.3 %>%
  filter(str_detect(X, "mu")) %>%
  mutate(X = parse_number(X)) %>%
  arrange(X)%>% 
  mutate(Area = "SPA3")
mu.3$X <- c((1996):(1995+nrow(mu.3)))

#range(mu.3 %>% filter(X %in% 2017:2026) %>% select(X50.) %>% pull())

#SPA4--------------------------- 

mu.4 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA4/spa4ModelOutput.csv"), header=T)
mu.4 <- mu.4 %>%
  filter(str_detect(X, "mu")) %>%
  mutate(X = parse_number(X)) %>%
  arrange(X)%>% 
  mutate(Area = "SPA4")
mu.4$X <- c((1983):(1982+nrow(mu.4)))

#range(mu.4 %>% filter(X %in% 2017:2026) %>% select(X50.) %>% pull())

#SPA6---------------------------  

mu.6 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/Model/SPA6/spa6ModelOutput.csv"), header=T)
mu.6 <- mu.6 %>%
  filter(str_detect(X, "mu")) %>%
  mutate(X = parse_number(X)) %>%
  arrange(X)%>% 
  mutate(Area = "SPA6")
mu.6$X <- c((2006):(2005+nrow(mu.6)))

#range(mu.6 %>% filter(X %in% 2017:2026) %>% select(X50.) %>% pull())

#Combine--------------------------------------------

all.mu <- rbind(mu.1A, mu.1B, mu.3, mu.4, mu.6)

write.csv(all.mu, paste0(direct,assessment.year,"/Assessment/Data/Model/BoF_Exploitation_timeseries_",assessment.year,".csv"), row.names = F)

###############################################################################################################################################################

##### Condition #####

condition.1A <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/SurveyIndices/SPA1A1B4and5/BoF_ConditionTimeSeries.csv"))

condition.1A <- condition.1A %>% filter(STRATA == "SPA1A") %>% mutate(AREA = "SPA1A")
condition.1A
#median(condition.1A %>% filter(YEAR != 2020) %>% select(CONDITION) %>% pull())

condition.1B <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/SurveyIndices/SPA1A1B4and5/BoF_ConditionTimeSeries.csv"))
condition.1B <- condition.1B %>% filter(STRATA == "SPA1B") %>% mutate(AREA = "SPA1B")
condition.1B
#median(condition.1B %>% filter(YEAR != 2020) %>% select(CONDITION) %>% pull())

condition.3 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/SurveyIndices/SPA3/SPA3_ConditionTimeSeries.csv"))
condition.3 <- condition.3 %>% filter(STRATA == "InVMS_SMB") %>% select(!X) %>% mutate(AREA = "SPA3")
condition.3
#median(condition.3 %>% filter(YEAR != 2020) %>% select(CONDITION) %>% pull())

condition.4 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/SurveyIndices/SPA1A1B4and5/BoF_ConditionTimeSeries.csv"))
condition.4 <- condition.4 %>% filter(STRATA == "SPA4") %>% mutate(AREA = "SPA4")
condition.4
#median(condition.4 %>% filter(YEAR != 2020) %>% select(CONDITION) %>% pull())

condition.6 <- read.csv(paste0(direct,assessment.year,"/Assessment/Data/SurveyIndices/SPA6/SPA6_ConditionTimeSeries.csv"))
condition.6 <- condition.6 %>% filter(STRATA == "INVMS" & YEAR >= 2006) %>% select(!X) %>% mutate(AREA = "SPA6")
condition.6
#median(condition.6 %>% filter(YEAR != 2020) %>% select(CONDITION) %>% pull())

condition.all <- rbind(condition.1A, condition.1B, condition.3, condition.4, condition.6)

write.csv(condition.all, paste0(direct,assessment.year,"/Assessment/Data/Model/BoF_condition_timeseries_",assessment.year,".csv"), row.names = F)

###############################################################################################################################################################

##### Average Meat weight for Presentation Appendix Meat Count notes #####

library(tidyverse)
library(ROracle)

# Define: 
uid <- keyring::key_list("Oracle")[1,2]
pwd <- keyring::key_get("Oracle", uid)

year <- 2026

#SPA1A
quer1 <- paste0("SELECT * FROM SCALLSUR.SCWGT_HGT_AGE WHERE strata_id IN (6,  7, 12, 13, 14, 15, 16, 17, 18, 19, 20, 39)") #Excludes strata 11, 56, and 48

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

# Select data from database; execute query with ROracle
#detailed sampling data
SPA1A.detail <- dbGetQuery(chan, quer1)
SPA1A.detail$YEAR <- as.numeric(substr(SPA1A.detail$CRUISE,3,6))
SPA1A.detail %>% filter(YEAR == year) %>% 
  summarize(avg.mean.wgt = mean(WET_MEAT_WGT))

#SPA1B
quer1 <-  paste0("SELECT * FROM SCALLSUR.SCWGT_HGT_AGE WHERE strata_id IN (35, 37, 38, 49, 51, 52, 53)") #excludes 50, 54, 55 

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

# Select data from database; execute query with ROracle
#detailed sampling data
SPA1B.detail <- dbGetQuery(chan, quer1)
SPA1B.detail$YEAR <- as.numeric(substr(SPA1B.detail$CRUISE,3,6))
SPA1B.detail %>% filter(YEAR == year) %>% 
  summarize(avg.mean.wgt = mean(WET_MEAT_WGT))


#SPA3
quer1 <-  paste0("SELECT * FROM SCALLSUR.SCWGT_HGT_AGE WHERE strata_id IN (22,23,24)")

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

# Select data from database; execute query with ROracle
#detailed sampling data
SPA3.detail <- dbGetQuery(chan, quer1)
SPA3.detail$YEAR <- as.numeric(substr(SPA3.detail$CRUISE,3,6))
SPA3.detail %>% filter(YEAR == year) %>% 
  summarize(avg.mean.wgt = mean(WET_MEAT_WGT))

#SPA4
quer1 <-  paste0("SELECT * FROM SCALLSUR.SCWGT_HGT_AGE WHERE strata_id IN (1,  2 , 3,  4,  5,  6,  7,  8,  9, 21)")

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

# Select data from database; execute query with ROracle
#detailed sampling data
SPA4.detail <- dbGetQuery(chan, quer1)
SPA4.detail$YEAR <- as.numeric(substr(SPA4.detail$CRUISE,3,6))
SPA4.detail %>% filter(YEAR == year) %>% 
  summarize(avg.mean.wgt = mean(WET_MEAT_WGT))

#SPA6
quer1 <-  paste0("SELECT * FROM SCALLSUR.SCWGT_HGT_AGE WHERE strata_id IN (30,31,32)")

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

# Select data from database; execute query with ROracle
#detailed sampling data
SPA6.detail <- dbGetQuery(chan, quer1)
SPA6.detail$YEAR <- as.numeric(substr(SPA6.detail$CRUISE,3,6))
SPA6.detail %>% filter(YEAR == year) %>% 
  summarize(avg.mean.wgt = mean(WET_MEAT_WGT))

###############################################################################################################################################################
#Percent Changes - calculations

#Commercial Biomass estimates

#current/most recent year 
YR <- 2026
assessment.year <- 2026
dir <- paste0("Y:/Inshore/Assessment/BoF/",assessment.year,"/Assessment/Data/Model/")
#setwd("Y:/Inshore/BoF/2024/Assessment/Data/Model/")



B.1A <- read.csv(paste0(dir,"SPA1A/summary stats_1A_",YR,".csv"))
B.1B <- read.csv(paste0(dir,"SPA1B/summary stats_1B_",YR,".csv"))
B.3 <- read.csv(paste0(dir,"SPA3/summary stats_3_",YR,".csv"))
B.4 <- read.csv(paste0(dir,"SPA4/summary stats_4_",YR,".csv"))
B.6 <- read.csv(paste0(dir,"SPA6/summary stats_6_",YR,".csv"))


## 1A
B.1A <- B.1A[B.1A$description  == "comm.biomass",]
yr.t <- B.1A[,6]
yr.t
yr.tminus1 <-  B.1A[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
# 40.8748

## 1B
B.1B <- B.1B[B.1B$description  == "comm.biomass",]
yr.t <- B.1B[,6]
yr.t
yr.tminus1 <-  B.1B[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#31.74835

## 3 
B.3 <- B.3[B.3$description  == "comm.biomass",]
yr.t <- B.3[,6]
yr.t
yr.tminus1 <-  B.3[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#10.49716

## 4 
B.4 <- B.4[B.4$description  == "comm.biomass",]
yr.t <- B.4[,6]
yr.t
yr.tminus1 <-  B.4[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#28.51534

## 6 
B.6 <- B.6[B.6$description  == "comm.biomass",]
yr.t <- B.6[,6]
yr.t
yr.tminus1 <-  B.6[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#30.60404


#Recruit Biomass estimates

#current/most recent year 
YR <- 2026
assessment.year <- 2026
dir <- paste0("Y:/Inshore/Assessment/BoF/",assessment.year,"/Assessment/Data/Model/")
#setwd("Y:/Inshore/BoF/2024/Assessment/Data/Model/")



R.1A <- read.csv(paste0(dir,"SPA1A/summary stats_1A_",YR,".csv"))
R.1B <- read.csv(paste0(dir,"SPA1B/summary stats_1B_",YR,".csv"))
R.3 <- read.csv(paste0(dir,"SPA3/summary stats_3_",YR,".csv"))
R.4 <- read.csv(paste0(dir,"SPA4/summary stats_4_",YR,".csv"))
R.6 <- read.csv(paste0(dir,"SPA6/summary stats_6_",YR,".csv"))


## 1A
R.1A <- R.1A[R.1A$description  == "recruit.biomass",]
yr.t <- R.1A[,6]
yr.t
yr.tminus1 <-  R.1A[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
# -9.316148

## 1B
R.1B <- R.1B[R.1B$description  == "recruit.biomass",]
yr.t <- R.1B[,6]
yr.t
yr.tminus1 <-  R.1B[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#-22.73691

## 3 
R.3 <- R.3[R.3$description  == "recruit.biomass",]
yr.t <- R.3[,6]
yr.t
yr.tminus1 <-  R.3[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#-75.07898

## 4 
R.4 <- R.4[R.4$description  == "recruit.biomass",]
yr.t <- R.4[,6]
yr.t
yr.tminus1 <-  R.4[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#99.816

## 6 
R.6 <- R.6[R.6$description  == "recruit.biomass",]
yr.t <- R.6[,6]
yr.t
yr.tminus1 <-  R.6[,3]
yr.tminus1
((yr.tminus1 - yr.t) / (yr.tminus1))*100
#50.37389

# Condition: 
YR <- 2026

## 1A
con.yr.t <- condition.1A[condition.1A$YEAR == YR,]
con.yr.tminus1 <- condition.1A[condition.1A$YEAR == YR-1,]
((con.yr.tminus1$CONDITION - con.yr.t$CONDITION) / (con.yr.tminus1$CONDITION))*100
# -5.6974


## 1B
con.yr.t <- condition.1B[condition.1B$YEAR == YR,]
con.yr.tminus1 <- condition.1B[condition.1B$YEAR == YR-1,]
((con.yr.tminus1$CONDITION - con.yr.t$CONDITION) / (con.yr.tminus1$CONDITION))*100
#  -12.9719

## 3 
con.yr.t <- condition.3[condition.3$YEAR == YR,]
con.yr.tminus1 <- condition.3[condition.3$YEAR == YR-1,]
((con.yr.tminus1$CONDITION - con.yr.t$CONDITION) / (con.yr.tminus1$CONDITION))*100
# -1.154918

## 4 
con.yr.t <- condition.4[condition.4$YEAR == YR,]
con.yr.tminus1 <- condition.4[condition.4$YEAR == YR-1,]
((con.yr.tminus1$CONDITION - con.yr.t$CONDITION) / (con.yr.tminus1$CONDITION))*100
# 3.983441

## 6 
con.yr.t <- condition.6[condition.6$YEAR == YR,]
con.yr.tminus1 <- condition.6[condition.6$YEAR == YR-1,]
((con.yr.tminus1$CONDITION - con.yr.t$CONDITION) / (con.yr.tminus1$CONDITION))*100
# 1.614169

#Natural Mortality

YR <- 2026

## 1A
mort.yr.t <- mort.1A[mort.1A$YearSurvey == YR,]
mort.yr.tminus1 <- mort.1A[mort.1A$YearSurvey == YR-1,]
((mort.yr.tminus1$m.prop - mort.yr.t$m.prop) / (mort.yr.tminus1$m.prop))*100
#59.09091 (increase)

## 1B
mort.yr.t <- mort.1B[mort.1B$YearSurvey == YR,]
mort.yr.tminus1 <- mort.1B[mort.1B$YearSurvey == YR-1,]
((mort.yr.tminus1$m.prop - mort.yr.t$m.prop) / (mort.yr.tminus1$m.prop))*100
#24.13793 (increase)

## 3 
mort.yr.t <- mort.3[mort.3$YearSurvey == YR,]
mort.yr.tminus1 <- mort.3[mort.3$YearSurvey == YR-1,]
((mort.yr.tminus1$m.prop - mort.yr.t$m.prop) / (mort.yr.tminus1$m.prop))*100
# 30.76923 (increase)

## 4 
mort.yr.t <- mort.4[mort.4$YearSurvey == YR,]
mort.yr.tminus1 <- mort.4[mort.4$YearSurvey == YR-1,]
((mort.yr.tminus1$m.prop - mort.yr.t$m.prop) / (mort.yr.tminus1$m.prop))*100
# 19.04762 (increase)

## 6 
mort.yr.t <- mort.6[mort.6$YearSurvey == YR,]
mort.yr.tminus1 <- mort.6[mort.6$YearSurvey == YR-1,]
((mort.yr.tminus1$m.prop - mort.yr.t$m.prop) / (mort.yr.tminus1$m.prop))*100
# -36.36364 (increase)

#Clapper indices:

YR <- 2026

spa1a.clappers <- read.xlsx(paste0("Y:/Inshore/Assessment/BoF/",YR,"/Assessment/Data/Model/SPA1A/SPA1A_ModelData_R_2026-10-16.xlsx"))
spa1b.clappers <- read.xlsx(paste0("Y:/Inshore/Assessment/BoF/",YR,"/Assessment/Data/Model/SPA1B/SPA1B_ModelData_R_2026-10-16.xlsx"))
spa3.clappers <- read.xlsx(paste0("Y:/Inshore/Assessment/BoF/",YR,"/Assessment/Data/Model/SPA3/SPA3_ModelData_R_2026-10-16.xlsx"))
spa4.clappers <-read.xlsx(paste0("Y:/Inshore/Assessment/BoF/",YR,"/Assessment/Data/Model/SPA4/SPA4_ModelData_R_2026-10-19.xlsx"))
spa6.clappers <- read.xlsx(paste0("Y:/Inshore/Assessment/BoF/",YR,"/Assessment/Data/Model/SPA6/SPA6_ModelData_R_2026-10-19.xlsx"))

## 1A
clapper.yr.t <- spa1a.clappers %>% filter(YearSurvey == YR) %>% select(clappers)
clapper.yr.t
clapper.yr.tminus1 <- spa1a.clappers %>% filter(YearSurvey == YR-1) %>% select(clappers)
clapper.yr.tminus1
((clapper.yr.tminus1 - clapper.yr.t) / clapper.yr.tminus1)*100
#15.64693 (increase)

## 1B
clapper.yr.t <- spa1b.clappers %>% filter(YearSurvey == YR) %>% select(clappers)
clapper.yr.t
clapper.yr.tminus1 <- spa1b.clappers %>% filter(YearSurvey == YR-1) %>% select(clappers)
clapper.yr.tminus1
((clapper.yr.tminus1 - clapper.yr.t) / clapper.yr.tminus1)*100
#5.599975 (decrease)

## 3 
clapper.yr.t <- spa3.clappers %>% filter(YearSurvey == YR) %>% select(clappers)
clapper.yr.t
clapper.yr.tminus1 <- spa3.clappers %>% filter(YearSurvey == YR-1) %>% select(clappers)
clapper.yr.tminus1
((clapper.yr.tminus1 - clapper.yr.t) / clapper.yr.tminus1)*100
#37% increase

## 4 
clapper.yr.t <- spa4.clappers %>% filter(YearSurvey == YR) %>% select(clappers)
clapper.yr.t
clapper.yr.tminus1 <- spa4.clappers %>% filter(YearSurvey == YR-1) %>% select(clappers)
clapper.yr.tminus1
((clapper.yr.tminus1 - clapper.yr.t) / clapper.yr.tminus1)*100
#3% decrease

## 6 
clapper.yr.t <- spa6.clappers %>% filter(YearSurvey == YR) %>% select(clappers)
clapper.yr.t
clapper.yr.tminus1 <- spa6.clappers %>% filter(YearSurvey == YR-1) %>% select(clappers)
clapper.yr.tminus1
((clapper.yr.tminus1 - clapper.yr.t) / clapper.yr.tminus1)*100
#8% increase



#Exploitation

YR <- 2026-1

## 1A
mu.yr.t <- mu.1A[mu.1A$X == YR,]
mu.yr.tminus1 <- mu.1A[mu.1A$X == YR-1,]
((mu.yr.tminus1$X50. - mu.yr.t$X50.) / (mu.yr.tminus1$X50.))*100
#-17.82946

## 1B
mu.yr.t <- mu.1B[mu.1B$X == YR,]
mu.yr.tminus1 <- mu.1B[mu.1B$X == YR-1,]
((mu.yr.tminus1$X50. - mu.yr.t$X50.) / (mu.yr.tminus1$X50.))*100
#-14.84375

## 3 
mu.yr.t <- mu.3[mu.3$X == YR,]
mu.yr.tminus1 <- mu.3[mu.3$X == YR-1,]
((mu.yr.tminus1$X50. - mu.yr.t$X50.) / (mu.yr.tminus1$X50.))*100
# 55.66038

## 4 
mu.yr.t <- mu.4[mu.4$X == YR,]
mu.yr.tminus1 <- mu.4[mu.4$X == YR-1,]
((mu.yr.tminus1$X50. - mu.yr.t$X50.) / (mu.yr.tminus1$X50.))*100
# 22.68908

## 6 
mu.yr.t <- mu.6[mu.6$X == YR,]
mu.yr.tminus1 <- mu.6[mu.6$X == YR-1,]
((mu.yr.tminus1$X50. - mu.yr.t$X50.) / (mu.yr.tminus1$X50.))*100
# 38.37838

