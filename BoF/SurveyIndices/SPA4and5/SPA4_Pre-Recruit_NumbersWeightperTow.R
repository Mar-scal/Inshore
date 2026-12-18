###........................................###
###
###    SPA 4
###    Numbers per tow, Weight per tow
###    Population numbers and biomass
###
###
###    Rehauled July 2020 J.Sameoto
###........................................###

options(stringsAsFactors = FALSE)

#required packages
library(ROracle)
library(PEDstrata) #v.1.0.3
library(Hmisc)
library(tidyverse)
library(ggplot2)
library(cowplot)


# source strata definitions
source("Y:/Inshore/Assessment/BoF/SurveyDesignTables/BoFstratadef.R")
#source("Y:/Inshore/BoF/SurveyDesignTables/BoFstratadef.R")


# Define: 
#uid <- un.sameotoj
#pwd <- pw.sameotoj
uid <- keyring::key_list("Oracle")[1,2]
pwd <- keyring::key_get("Oracle", uid)

surveyyear <- 2026  #This is the last survey year 
assessmentyear <- 2026 #year in which you are conducting the survey 
area <- "1A1B4and5"  #SPA assessing recall SPA 1A, 1B, and 4 are grouped; options: "1A1B4and5", "3", "6" 
path.directory <- "Y:/Inshore/Assessment/BoF/"
#path.directory <- "Y:/Inshore/BoF/"

  
# read in shell height and meat weight data from database
#strata.spa4<-c(1:5, 8:10)  #also strata_id 47 (inside 0-2 miles), but that is not included in the general SPA 4 analysis (see end of script)

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

# numbers by shell height bin;
query1 <- ("SELECT * FROM scallsur.scliveres WHERE strata_id IN (1,2,3,4,5,8,9,10) AND (cruise LIKE 'BA%' OR cruise LIKE 'BF%' OR cruise LIKE 'BI%' OR cruise LIKE 'GM%' OR cruise LIKE 'RF%')")

# Select data from database; execute query with ROracle; numbers by shell height bin
livefreq <- dbGetQuery(chan, query1)

# add YEAR column to data
livefreq$YEAR <- as.numeric(substr(livefreq$CRUISE,3,6))

# check how many regular vs exploratory/experimental tows (tow type 3)
table(livefreq$TOW_TYPE_ID[livefreq$YEAR==surveyyear] )
livefreq[livefreq$YEAR==surveyyear&livefreq$TOW_TYPE_ID==3,]
table(livefreq$YEAR)

# read in meat weight data; this is output from the meat weight/shell height modelling
#1983-1995 modelled using data from 1996-2001; 1996+ modelled using data in the current year only

# code for reading in multiple csvs at once and combining into one dataframe from D.Keith (2015)
Year <- c(seq(1983,2019),seq(2021,surveyyear))  
num.years <- length(Year)

BFliveweight <- NULL
for(i in 1:num.years)
{
  # Make a list with each years data in it, extract it as needed later
  temp <- read.csv(paste0(path.directory,assessmentyear,"/Assessment/Data/SurveyIndices/SPA1A1B4and5/BFliveweight",Year[i],".csv",sep="") ,header=T)
  BFliveweight <- rbind(BFliveweight,temp)
}

#check data structure
summary(BFliveweight)
str(BFliveweight)
table(BFliveweight$CRUISE)
table(BFliveweight$YEAR)


# ---- PRE-RECRUIT NUMBERS PER TOW AND POPULATION NUMBERS ----

#.. Pre-Recruit Numbers per Tow 
years <- 1981:surveyyear
X <- length(years)

SPA4.PreRec <- data.frame(Year=years, Mean.nums=rep(NA,X),var.y=rep(NA,X) ,method=rep("simple",X), NH=rep(157128, X), Area=rep("SPA4", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA4.PreRec$Year)){
  if (years[i] != 2020) { 
  temp.data <- livefreq[livefreq$YEAR==1980+i,]
  SPA4.PreRec[i,2] <-  mean(apply(temp.data[temp.data$STRATA_ID %in% c(1,2,3,4,5,8,9,10) & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
  SPA4.PreRec[i,3] <- var(apply(temp.data[temp.data$STRATA_ID%in% c(1,2,3,4,5,8,9,10)  & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
} }
SPA4.PreRec

# in 2000, pre-recruits were definded as <35 mm due to fast growth in recruits
BF2000 <- subset(livefreq, YEAR==2000)
    SPA4.PreRec[20,2] <-  mean(apply(BF2000[BF2000$STRATA_ID %in% c(1,2,3,4,5,8,9,10) & BF2000$TOW_TYPE_ID==1, 11:18],1,sum)) #195.0384
    SPA4.PreRec[20,3] <- var(apply(BF2000[BF2000$STRATA_ID%in% c(1,2,3,4,5,8,9,10)  & BF2000$TOW_TYPE_ID==1, 11:18],1,sum)) #60041.87
SPA4.PreRec 

#in 2020 had no survey to linear interpolation 
approx(SPA4.PreRec$Year, SPA4.PreRec$Mean.nums, xout=2020) #  8.781429 numbers 
SPA4.PreRec[SPA4.PreRec$Year==2020,"Mean.nums"] <- 8.781429
SPA4.PreRec[SPA4.PreRec$Year==2020,c("Mean.nums","var.y")] <- c(8.781429, 685.0021) #assume var from 2019


SPA4.PreRec$sd <- sqrt(SPA4.PreRec$var.y)
SPA4.PreRec$Pop <- SPA4.PreRec$Mean.nums*SPA4.PreRec$NH
SPA4.PreRec

#  Make Numbers as a dataframe 
SPA4.Numbers <- SPA4.PreRec
# Note only years > 1982 are used used in population dynamic modelling and it is the "Pop" field associated with Commercial size scallops that is used in the Model Data Input file 

# Write Out Data
write.csv(SPA4.Numbers, paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA4.Pre-Recruit.Index.Numbers.",surveyyear,".csv"))


#### ENDED EDITS HERE #### 

# ---- RECRUIT AND COMMERCIAL WEIGHT PER TOW AND POPULATION BIOMASS ----
#Use liveweight for years 1997+ (beginning of detailed sampling)

#.. Recruit Biomass Per Tow 
years <- 1983:surveyyear  
X <- length(years)

#Recruit no/tow and population
SPA4.PreRecWt <- data.frame(Year=years, Mean.wt=rep(NA,X),var.y=rep(NA,X), method=rep("simple",X), NH=rep(157128, X), Area=rep("SPA4", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA4.PreRecWt$Year)){
  if (years[i] != 2020) { 
temp.data <- BFliveweight[BFliveweight$YEAR==1982+i,]
  SPA4.PreRecWt[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID %in% c(1,2,3,4,5,8,9,10) & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
  SPA4.PreRecWt[i,3] <- var(apply(temp.data[temp.data$STRATA_ID %in% c(1,2,3,4,5,8,9,10) & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
}}
SPA4.PreRecWt

#in 2000, recruits were definded as 40-79 mm due to fast growth
BF2000 <- subset(BFliveweight, YEAR==2000)
SPA4.PreRecWt[18,2] <-  mean(apply(BF2000[BF2000$STRATA_ID %in% c(1,2,3,4,5,8,9,10) & BF2000$TOW_TYPE_ID==1, 13:20],1,sum)) #69.5929
SPA4.PreRecWt[18,3] <- var(apply(BF2000[BF2000$STRATA_ID%in% c(1,2,3,4,5,8,9,10)  & BF2000$TOW_TYPE_ID==1, 13:20],1,sum)) #7564.589
SPA4.PreRecWt

#in 2020 had no survey to linear interpolation 
approx(SPA4.PreRecWt$Year, SPA4.PreRecWt$Mean.wt, xout=2020) #  9.687776 Mean numbers 
SPA4.PreRecWt[SPA4.PreRecWt$Year == 2020,c("Mean.wt", "var.y")] <- c(9.687776, 287.6362) #assume 2019 variance 

SPA4.PreRecWt$cv <- sqrt(SPA4.PreRecWt$var.y)/SPA4.PreRecWt$Mean.wt
SPA4.PreRecWt$kg<-SPA4.PreRecWt$Mean.wt/1000
SPA4.PreRecWt$Bmass<-(SPA4.PreRecWt$kg*SPA4.PreRecWt$NH)/1000

SPA4.PreRecWt
SPA4.Weight <- SPA4.PreRecWt

# Write Out Data
write.csv(SPA4.Weight, paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA4.Pre-recruit.Index.Weight.",surveyyear,".csv"))


# ---- Plot numbers and weight per tow for SPA 4 ---- 
# DO NOT PLOT 2020 data point since no survey data that year!!! 
SPA4.Numbers$Size <- SPA4.Numbers$Age
SPA4.Numbers$Size[SPA4.Numbers$Age=="Pre-Recruit"] <- "Pre-Recruit"
SPA4.Numbers$Mean.nums[SPA4.Numbers$Year==2020] <- NA 

SPA4.Weight$Size <- SPA4.Weight$Age
SPA4.Weight$Size[SPA4.Weight$Age=="Pre-Recruit"] <- "Pre-Recruit"
SPA4.Weight$kg[SPA4.Weight$Year==2020] <- NA 


num.per.tow.full.ts <- ggplot(data = SPA4.Numbers, aes(x=Year, y=Mean.nums, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + 
  theme_bw() + ylab("Survey mean no./tow") + xlab("Year") + 
  theme(legend.position = c(0.9, 0.9)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
num.per.tow.full.ts

wt.per.tow.full.ts <- ggplot(data = SPA4.Weight, aes(x=Year, y= kg, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + 
  theme_bw() + ylab("Mean kg/tow") + xlab("Year") + 
  theme(legend.position = c(0.9, 0.9)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
wt.per.tow.full.ts

num.per.tow.recent.ts <- ggplot(data = SPA4.Numbers[SPA4.Numbers$Year>=2004,], aes(x=Year, y=Mean.nums, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + 
  theme_bw() + ylab("Survey mean no./tow") + xlab("Year") + 
  theme(legend.position = c(0.9, 0.9)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
num.per.tow.recent.ts

wt.per.tow.recent.ts <- ggplot(data = SPA4.Weight[SPA4.Weight$Year>=2004,], aes(x=Year, y= kg, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + 
  theme_bw() + ylab("Mean kg/tow") + xlab("Year") + 
  theme(legend.position = c(0.1, 0.9)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
wt.per.tow.recent.ts


png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA4_Pre-Recruit_NumberWeightPerTow.png"), type="cairo", width=35, height=25, units = "cm", res=300)
plot_grid(num.per.tow.full.ts, num.per.tow.recent.ts, 
          wt.per.tow.full.ts, wt.per.tow.recent.ts, 
          ncol = 2, nrow = 2, label_x = 0.15, label_y = 0.95)
dev.off()


#END OF PRE_RECRUIT INDICES EDITS ####


# ---- SPA 4 strata_id 47 (inside 0-2 miles) ----

#Define SQL query
#query2 <- ("SELECT * FROM scallsur.scliveres WHERE strata_id = 47 AND (cruise LIKE 'BA%' OR cruise LIKE 'BF%' OR cruise LIKE 'BI%' OR cruise LIKE 'GM%' OR cruise LIKE 'RF%')")

## Select data from database; execute query with ROracle; data from tows in the 0-2 mile strata 
#spa4inside <- dbGetQuery(chan, query2)

#add YEAR column to data
#spa4inside$YEAR <- as.numeric(substr(spa4inside$CRUISE,3,6))

# n tows by year 
#TowsbyYear <- aggregate (TOW_NO ~ STRATA_ID + YEAR, data=spa4inside, length)
#TowsbyYear

#no/tow
#years <- 1981:surveyyear 
#X <- length(years)
#stderr <- function(x) sqrt(var(x)/length(x))

#simple means
#Inside4.number <- data.frame(Year=years,  Mean.Com=rep(NA,X), sd.Com=rep(NA,X), Mean.Rec=rep(NA,X))
#for(i in 1:length(Inside4.number$Year)){
#	temp.data <- spa4inside[spa4inside$YEAR==1980+i,]
#	Inside4.number[i,2] <- mean(apply(temp.data[, 27:50],1,sum), na.rm=TRUE)
#	Inside4.number[i,3] <- sd(apply(temp.data[, 27:50],1,sum))
#  Inside4.number[i,4] <- mean(apply(temp.data[, 24:26],1,sum), na.rm=TRUE)
#	  }
#Inside4.number

#in 2020 had no survey but since this area not used for model don't need to interpolate a value for 2020 

#Write out data
#write.csv(Inside4.number, paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA4.Inside0to2.Index.Numbers.",surveyyear,".csv"))


# Plot time series for numbers in 0 to 2 mile strata of SPA 4 - NOTE these are EXPLORATORY TOWS in recent time period, thus don't read into trends too much 

#inside.2nm.for.plot <- pivot_longer(Inside4.number[,c("Year", "Mean.Com", "Mean.Rec")], 
#             cols = c("Mean.Com","Mean.Rec"),
#             names_to = "Size",
#             values_to = "Value",
#             values_drop_na = FALSE)
#inside.2nm.for.plot


#png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA4_NumberPerTow_0to2mile.png"), type="cairo", width=20, height=12, units = "cm", res=300)

#ggplot(data = inside.2nm.for.plot, aes(x=Year, y= Value, col=Size, pch=Size)) + 
#  geom_point() + 
#  geom_line(aes(linetype = Size)) + 
#  theme_bw() + ylab("Mean no./tow") + xlab("Year") + 
#  theme(legend.position = c(0.1, 0.8)) + 
#  scale_linetype_manual(values=c("solid", "dotted"))+
#  scale_color_manual( values=c('black','red'))

#dev.off()
