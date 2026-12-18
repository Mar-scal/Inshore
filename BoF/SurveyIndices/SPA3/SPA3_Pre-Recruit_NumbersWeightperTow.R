###........................................###
###
###    SPA3
###    Numbers per tow, Weight per tow
###    Population numbers and biomass
###    Revamped July 2021 J.Sameoto
###........................................###

options(stringsAsFactors = FALSE)

#required packages
library(tidyverse)
library(ROracle)
library(PBSmapping)
library(spr) #version 1.04

#Read in functions from Github
funcs <- "https://raw.githubusercontent.com/Mar-scal/Assessment_fns/master/Survey_and_OSAC/convert.dd.dddd.r" 
dir <- getwd()
for(fun in funcs) 
{
  temp <- dir
  download.file(fun,destfile = basename(fun))
  source(paste0(dir,"/",basename(fun)))
  file.remove(paste0(dir,"/",basename(fun)))
}

#FYI Strata IDs from db in SPA 3, but remember, we use VMS strata and those strata defs aren't in the database
#strata.spa3<-c(22:24)

# Define: 
uid <- keyring::key_list("Oracle")[1,2]
pwd <- keyring::key_get("Oracle", uid)

#uid <- un.sameotoj
#pwd <- pw.sameotoj
surveyyear <- 2026  #This is the last survey year 
assessmentyear <- 2026 #year in which you are conducting the survey 
area <- "3"  #SPA assessing recall SPA 1A, 1B, and 4 are grouped; options: "1A1B4and5", "3", "6"
path.directory <- "Y:/Inshore/Assessment/BoF/"
#path.directory <- "Y:/Inshore/BoF/"


#Query shell height data from database
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')
live.freq.query <- ("SELECT * FROM scallsur.scliveres WHERE strata_id IN (22,23,24)")
cross.ref.query <-  ("SELECT * FROM scallsur.sccomparisontows WHERE sccomparisontows.cruise LIKE 'BI%' AND COMP_TYPE= 'R'")
BIlivefreq.dat <- dbGetQuery(chan, live.freq.query)
crossref.spa3 <- dbGetQuery(chan,cross.ref.query)
dbDisconnect(chan)

#add YEAR and CRUISEID column to data
BIlivefreq.dat$YEAR <- as.numeric(substr(BIlivefreq.dat$CRUISE,3,6))
BIlivefreq.dat$CruiseID <- paste(BIlivefreq.dat$CRUISE,BIlivefreq.dat$TOW_NO,sep='.') #will be used to assign strata_id to cross ref files


# read in meat weight data; this is output from the meat weight/shell height modelling
#code for reading in multiple csvs at once and combining into one dataframe from D.Keith
Year <- c(seq(1996,2019),seq(2021,surveyyear))
num.years <- length(Year)

BIliveweight <- NULL
for(i in 1:num.years)
{
  # Make a list with each years data in it, extract it as needed later
  temp <- read.csv(paste0(path.directory,assessmentyear,"/Assessment/Data/SurveyIndices/SPA3/BIliveweight",Year[i],".csv",sep="") ,header=T)
  BIliveweight <- rbind( BIliveweight,temp)
}

#check data structure
summary(BIliveweight)
str(BIliveweight)
# You may lose column names in the rbind step if so just do this.
#colnames(data) <- c("Year","ID","etc")

unique(BIliveweight$YEAR)
table(BIliveweight$YEAR)


# ---- post-stratify SPA3 for VMS strata ----
#polygon to for assigning new strata to data
#spa3area <- read.csv("Y:/Offshore scallop/Assessment/Data/Maps/approved/Other_Borders/SPA3_VMSpoly.csv")
#spa3area <- read.csv("Y:/Inshore/Databases/Scallsur/SPA3/SPA3_VMSpoly.csv")
spa3area <- read.csv("Y:/Inshore/Databases/Scallsur/SPA3/SPA3_VMSpoly.csv")

#adjust data files for subsequent analysis
BIlivefreq.dat$lat<-convert.dd.dddd(BIlivefreq.dat$START_LAT)
BIlivefreq.dat$lon<-convert.dd.dddd(BIlivefreq.dat$START_LONG)
BIlivefreq.dat$ID<-1:nrow(BIlivefreq.dat)

BIliveweight$lat<-convert.dd.dddd(BIliveweight$START_LAT)
BIliveweight$lon<-convert.dd.dddd(BIliveweight$START_LONG)
BIliveweight$ID<-1:nrow(BIliveweight)
BIliveweight$CRUISE.ID <- paste0(BIliveweight$CRUISE,".",BIliveweight$TOW_NO)

#Check same number of records in BIlivefreq.dat and BIliveweight for cruises from 1996 on: 
table(BIlivefreq.dat$CRUISE) 
table(BIliveweight$CRUISE) 

#identify tows "inside" the VMS strata and assign new STRATA_ID to them (99)
events <- subset(BIlivefreq.dat,STRATA_ID%in%23:24,c("ID","lon","lat"))
names(events) <- c("EID","X","Y")
BIlivefreq.dat$STRATA_ID[BIlivefreq.dat$ID%in%findPolys(events,spa3area)$EID]<-99

events <- subset(BIliveweight,STRATA_ID%in%23:24,c("ID","lon","lat"))
names(events)<-c("EID","X","Y")
BIliveweight$STRATA_ID[BIliveweight$ID%in%findPolys(events,spa3area)$EID]<-99


#Create ID column on cross reference files for spr
crossref.spa3$CruiseID <- paste(crossref.spa3$CRUISE_REF,crossref.spa3$TOW_NO_REF,sep='.')  #create CRUISE_ID on "parent" tow
crossref.spa3$CruiseID.current <- paste0(crossref.spa3$CRUISE,".",crossref.spa3$TOW_NO) #create CRUISE_ID on "child - current year" tow

#Check for potential errors that will break the SPR estimates
#merge STRATA_ID from BIlivefreq to the crosssref files based on parent/reference tow and find those that don't match for their strata_ID 
crossref.spa3 <- left_join(crossref.spa3, BIlivefreq.dat %>% dplyr::select(CruiseID, STRATA_ID, TOW_TYPE_ID), by="CruiseID")

crossref.spa3 <- left_join(crossref.spa3, BIlivefreq.dat %>% dplyr::select(CruiseID, STRATA_ID.current = STRATA_ID, TOW_TYPE_ID.current = TOW_TYPE_ID), by=c("CruiseID.current" = "CruiseID"))

crossref.spa3$strata_diff <- crossref.spa3$STRATA_ID -  crossref.spa3$STRATA_ID.current

#Strata IDs that need fixing 
crossref.spa3 %>% filter(strata_diff!=0)

#tows that are not tow type 1 or 5 but are repeats that should not have been!
crossref.spa3.tow.type.2 <- crossref.spa3 %>% filter(!TOW_TYPE_ID%in%c(1,5) | !TOW_TYPE_ID.current%in%c(1,5))

##Subset data for individual years for SPR command (ONLY TOW_TYPE==1 AND  ONLY TOW_TYPE==5)
tows <- c(1,5)
#livefreq 
year <- c(seq(2006,2019),seq(2021,surveyyear)) 
for(i in unique(year)){
  sub <- subset(BIlivefreq.dat, YEAR==i & TOW_TYPE_ID%in%tows)
  assign(paste0("livefreq", i), sub)
}

#liveweight 
year <- c(seq(2006,2019),seq(2021,surveyyear)) 
for(i in unique(year)){
  sub <- subset(BIliveweight, YEAR==i & TOW_TYPE_ID%in%tows)
  assign(paste0("liveweight", i), sub)
}

#Crossref 
year <- c(seq(2007,2019),seq(2021,surveyyear)) 
for(i in unique(year)){
  sub <- subset(crossref.spa3, CRUISE==paste0("BI",i))
  assign(paste0("crossref.spa3.", i), sub)
}

####
# ---- correct data-sets for errors -----
####
#some repeated tows will not be assigned to the same strata as the "parent" tow due to where the START LAT and LONG are
#repeated tows should be corrected to match parent tow
#some experimental tows were used as parent tows for repeats, these should be removed

#1. Tow 19 in 2007 (159 in 2006) not assigned to 23
#   Tow 12 in 2007 (73 in 2006) not assigned to 23
# BI2007.12,  BI2007.19
livefreq2007$STRATA_ID[livefreq2007$TOW_NO %in% c(12,19)] <- 23
liveweight2007$STRATA_ID[liveweight2007$TOW_NO %in% c(12,19)] <- 23

#2. In 2008 tow 10 (77 in 2007) not assigned to 22; BI2008.10
livefreq2008$STRATA_ID[livefreq2008$TOW_NO %in% c(10) ] <- 22
liveweight2008$STRATA_ID[liveweight2008$TOW_NO %in% c(10) ] <- 22

#3. In 2009, tow 52 (repeat of tow 12 in 2008) was not assigned to 99.; BI2009.52
livefreq2009$STRATA_ID[livefreq2009$TOW_NO %in% c(52) ] <- 99
liveweight2009$STRATA_ID[liveweight2009$TOW_NO %in% c(52) ] <- 99

#4. Tow 116 in 2008 (140 in 2009)  <- 2008 tow was adaptive (TOW_TYPE_ID==2) and can't be used
#   tow 117 in 2008 (138 in 2009) <-2008 tows was adaptive (TOW_TYPE_ID==2) and can't be used
crossref.spa3.2009 <- crossref.spa3.2009[!crossref.spa3.2009$TOW_NO%in%c(140,138),]

#5. In 2009, tow 52 (repeated in 2010 as tow 51) was not assigned to 99, so the crossref file was not properly assigned.
crossref.spa3.2010$STRATA_ID[crossref.spa3.2010$CRUISE_REF=="BI2009"&crossref.spa3.2010$TOW_NO_REF==52] <- 99

#6. In 2010, tow 90 (repeated in 2011 as tow 66) is experimental (TOW_TYPE_ID==3). Removed from crossref
crossref.spa3.2011 <- crossref.spa3.2011[!(crossref.spa3.2011$CRUISE_REF=="BI2010"&crossref.spa3.2011$TOW_NO_REF==90),]

#7. In 2011, Tows 54,58,67 were experimental but repeated in 2012.
crossref.spa3.2012 <- crossref.spa3.2012[!(crossref.spa3.2012$CRUISE_REF=="BI2011"&crossref.spa3.2012$TOW_NO_REF%in%c(54,58,67)),]

#8. In 2013, tow 35 (repeat of tow 50 in 2012) was not assigned to 99.
#In 2013, tow 85 (repeat of tow 109 in 2012) was not assigned to 99.
#In 2013, tow 101 (repeat of tow 1118 in 2012) was not assigned to 99.
livefreq2013$STRATA_ID[livefreq2013$TOW_NO%in%c(35,85,101)] <- 99
liveweight2013$STRATA_ID[liveweight2013$TOW_NO%in%c(35,85,101)] <- 99

#9. In 2013 tow 109 (tow 92 in 2012) not assigned to 23
livefreq2013$STRATA_ID[livefreq2013$TOW_NO%in%c(109)] <- 23
liveweight2013$STRATA_ID[liveweight2013$TOW_NO%in%c(109)] <- 23

#10. In 2016, tow 90 (96 in 2015) not assigned to 99
livefreq2016$STRATA_ID[livefreq2016$TOW_NO%in%c(90)] <- 99
liveweight2016$STRATA_ID[liveweight2016$TOW_NO%in%c(90)] <- 99

#11. In 2017, tow 28 (4 in 2016) not assigned to 99
#In 2017, tow 61 (47 in 2016) not assigned to 99
#In 2017, tow 75 (69 in 2016) not assigned to 99
livefreq2017$STRATA_ID[livefreq2017$TOW_NO%in%c(28,61,75)] <-99
liveweight2017$STRATA_ID[liveweight2017$TOW_NO%in%c(28,61,75)] <-99

#12. In 2022, Tows 82 and 110 were experimental but repeated in 2023 (Tows 70 and 82 respectively).
crossref.spa3.2023 <- crossref.spa3.2023[!(crossref.spa3.2023$CRUISE_REF=="BI2022"&crossref.spa3.2023$TOW_NO_REF%in%c(82,110)),]

#write.csv(livefreq2017 %>% select(YEAR, CruiseID, CRUISE, TOW_NO, STRATA_ID), paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA3.Corrected.SPR.STRATA_IDs.csv"))

###
#---- PRE-RECRUIT NUMBERS PER TOW AND POPULATION NUMBERS ----
###


#---- St. Mary's Bay ----

# Pre-Recruit (< 65mm)
#use simple mean for Pre-recruit, only TOW_TYPE_ID==1

years <- 1991:surveyyear
X <- length(years)

SPA3.SMB.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep (117875.8905,X), Area=rep("SMB", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA3.SMB.PreRec.simple$Year)){
  temp.data <- BIlivefreq.dat[BIlivefreq.dat$YEAR==1990+i,]
	#add calculation of variance if required
	SPA3.SMB.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==22 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
	SPA3.SMB.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==22 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA3.SMB.PreRec.simple

#interpolate for missing data
approx(SPA3.SMB.PreRec.simple$Year, SPA3.SMB.PreRec.simple$Mean.nums, xout=1997) # 16.7307
approx(SPA3.SMB.PreRec.simple$Year, SPA3.SMB.PreRec.simple$Mean.nums, xout=1998) # 27.6114
approx(SPA3.SMB.PreRec.simple$Year, SPA3.SMB.PreRec.simple$Mean.nums, xout=2002) # 13.21195
approx(SPA3.SMB.PreRec.simple$Year, SPA3.SMB.PreRec.simple$Mean.nums, xout=2003) # 22.79486
approx(SPA3.SMB.PreRec.simple$Year, SPA3.SMB.PreRec.simple$Mean.nums, xout=2020) #  3.790175

#add to dataframe
SPA3.SMB.PreRec.simple[SPA3.SMB.PreRec.simple$Year==1997,c(2,3)]<-c(16.7307, 68.445000) #assume var from 1996
SPA3.SMB.PreRec.simple[SPA3.SMB.PreRec.simple$Year==1998,c(2,3)]<-c(27.6114, 68.445000) #assume var from 1996
SPA3.SMB.PreRec.simple[SPA3.SMB.PreRec.simple$Year==2002,c(2,3)]<-c(13.21195, 61.860796) #assume var from 2001
SPA3.SMB.PreRec.simple[SPA3.SMB.PreRec.simple$Year==2003,c(2,3)]<-c(22.79486, 61.860796) #assume var from 2001
SPA3.SMB.PreRec.simple[SPA3.SMB.PreRec.simple$Year==2020,c(2,3)]<-c(3.790175, 77.063524) #assume var from 2019


SPA3.SMB.PreRec <- SPA3.SMB.PreRec.simple

SPA3.SMB.PreRec$cv <- sqrt(SPA3.SMB.PreRec$var.y)/SPA3.SMB.PreRec$Mean.nums
SPA3.SMB.PreRec$Pop <- SPA3.SMB.PreRec$Mean.nums*SPA3.SMB.PreRec$NH
SPA3.SMB.PreRec

SPA3.SMB.Numbers <- SPA3.SMB.PreRec
SPA3.SMB.Numbers

####
# ---- Inside VMS Strata ----
####

# Pre-Recruit (< 65 mm)

#use simple mean for Pre-recruit, only TOW_TYPE_ID==1

years <- 1991:surveyyear
X <- length(years)

#simple means
SPA3.Inner.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(197553.4308, X), Area=rep("InVMS", X), Age=rep("Pre-Recruit",X))
for(i in 1:length(SPA3.Inner.PreRec.simple$Year)){
  temp.data <- BIlivefreq.dat[BIlivefreq.dat$YEAR==1990+i,]
	SPA3.Inner.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==99 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
	SPA3.Inner.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==99 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA3.Inner.PreRec.simple
#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA3.Inner.PreRec.simple$Year, SPA3.Inner.PreRec.simple$Mean.nums, xout=2020) #  22.45795
SPA3.Inner.PreRec.simple[SPA3.Inner.PreRec.simple$Year==2020,c(2,3)]<-c(22.45795, 2250.687) #assume var from 2019

SPA3.Inner.PreRec.simple

SPA3.Inner.PreRec <- SPA3.Inner.PreRec.simple
SPA3.Inner.PreRec$cv <- sqrt(SPA3.Inner.PreRec$var.y)/SPA3.Inner.PreRec$Mean.nums
SPA3.Inner.PreRec$Pop <- SPA3.Inner.PreRec$Mean.nums*SPA3.Inner.PreRec$NH
SPA3.Inner.PreRec


SPA3.InVMS.Numbers <- SPA3.Inner.PreRec
SPA3.InVMS.Numbers

###
# ---- Outside VMS Strata ----
###

# Pre-Recruit (<65 mm)
#use simple mean for Prerecruit, only TOW_TYPE_ID==1

years <- 1991:surveyyear
X <- length(years)

SPA3.Outer.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(555399.33, X), Area=rep("OutVMS", X), Age=rep("Pre-Recruit", X)
)
for(i in 1:length(SPA3.Outer.PreRec.simple$Year)){
  temp.data <- BIlivefreq.dat[BIlivefreq.dat$YEAR==1990+i,]
	#add calculation of variance if required
	SPA3.Outer.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID%in%23:24 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
	SPA3.Outer.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID%in%23:24 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA3.Outer.PreRec.simple

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA3.Outer.PreRec.simple$Year, SPA3.Outer.PreRec.simple$Mean.nums, xout=2020) #  1.107456
SPA3.Outer.PreRec.simple[SPA3.Outer.PreRec.simple$Year==2020,c(2,3)]<-c(15.05219,  1815.988) #assume var from 2019

SPA3.Outer.PreRec <- SPA3.Outer.PreRec.simple

SPA3.Outer.PreRec$cv <-sqrt(SPA3.Outer.PreRec$var.y)/SPA3.Outer.PreRec$Mean.nums
SPA3.Outer.PreRec$Pop <-SPA3.Outer.PreRec$Mean.nums*SPA3.Outer.PreRec$NH

SPA3.Outer.PreRec

SPA3.OutVMS.Numbers <- SPA3.Outer.PreRec
SPA3.OutVMS.Numbers


###
#  Make Numbers dataframe for SPA3
####
SPA3.Numbers <- rbind(SPA3.SMB.Numbers, SPA3.InVMS.Numbers, SPA3.OutVMS.Numbers)

write.csv(SPA3.Numbers, paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA3.Pre-Recruit.Index.Numbers.",surveyyear,".csv"))



###
###  ---- Pre-RECRUIT WEIGHT PER TOW AND POPULATION BIOMASS ----
###

####
# ---- St. Mary's Bay Weights ----
####

# Pre-Recruit (<65 mm)

# use simple mean for pre recruit, only TOW_TYPE_ID==1
years <- 1991:surveyyear
X <- length(years)

SPA3.SMB.PreRecWt.simple <- data.frame(Year=years, Mean.weight=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(117875.8905, X),Area=rep("SMB",X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA3.SMB.PreRecWt.simple$Year)){
  temp.data <- BIliveweight[BIliveweight$YEAR==1990+i,]
	#add calculation of variance if required
	SPA3.SMB.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==22 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
	SPA3.SMB.PreRecWt.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==22 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
}
SPA3.SMB.PreRecWt.simple

#interpolate missing values
approx(SPA3.SMB.PreRecWt.simple$Year, SPA3.SMB.PreRecWt.simple$Mean.weight, xout=1997) #   23.24178
approx(SPA3.SMB.PreRecWt.simple$Year, SPA3.SMB.PreRecWt.simple$Mean.weight, xout=1998) #  36.70205
approx(SPA3.SMB.PreRecWt.simple$Year, SPA3.SMB.PreRecWt.simple$Mean.weight, xout=2002) #12.50029
approx(SPA3.SMB.PreRecWt.simple$Year, SPA3.SMB.PreRecWt.simple$Mean.weight, xout=2003) # 18.41172
approx(SPA3.SMB.PreRecWt.simple$Year, SPA3.SMB.PreRecWt.simple$Mean.weight, xout=2020) # 8.050259

SPA3.SMB.PreRecWt.simple[SPA3.SMB.PreRecWt.simple$Year==1997, c(2,3)]<- c( 23.24178,191.355913) #var from 1996
SPA3.SMB.PreRecWt.simple[SPA3.SMB.PreRecWt.simple$Year==1998, c(2,3)]<- c(36.70205,191.355913) #var from 1996
SPA3.SMB.PreRecWt.simple[SPA3.SMB.PreRecWt.simple$Year==2002, c(2,3)]<-c(12.50029,234.779527) #var from 2001
SPA3.SMB.PreRecWt.simple[SPA3.SMB.PreRecWt.simple$Year==2003, c(2,3)]<-c(18.41172, 234.779527)#var from 2001
SPA3.SMB.PreRecWt.simple[SPA3.SMB.PreRecWt.simple$Year==2020, c(2,3)]<-c(8.050259, 383.655078)#var from 2019


SPA3.SMB.PreRecWt<- SPA3.SMB.PreRecWt.simple

SPA3.SMB.PreRecWt$cv <- sqrt(SPA3.SMB.PreRecWt$var.y)/SPA3.SMB.PreRecWt$Mean.weight
SPA3.SMB.PreRecWt$kg<-SPA3.SMB.PreRecWt$Mean.weight/1000
SPA3.SMB.PreRecWt$Bmass<-SPA3.SMB.PreRecWt$kg*SPA3.SMB.PreRecWt$NH

SPA3.SMB.PreRecWt

SPA3.SMB.Weight<-SPA3.SMB.PreRecWt
SPA3.SMB.Weight

####
# --- Inside VMS Strata Weights ---- 
###

############ Pre-Recruit (<65 mm)

#use simple mean for Pre-recruit, only TOW_TYPE_ID==1
years <- 1991:surveyyear
X <- length(years)

SPA3.Inner.PreRecWt.simple <- data.frame(Year=years, Mean.weight=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(197553.4308, X), Area=rep("InVMS", X), Age=rep("Pre-Recruit",X))
for(i in 1:length(SPA3.Inner.PreRecWt.simple$Year)){
  temp.data <- BIliveweight[BIliveweight$YEAR==1990+i,]
	#add calculation of variance if required
	SPA3.Inner.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==99 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
	SPA3.Inner.PreRecWt.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==99 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
}
SPA3.Inner.PreRecWt.simple

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA3.Inner.PreRecWt.simple$Year, SPA3.Inner.PreRecWt.simple$Mean.weight, xout=2020) #  30.65753
SPA3.Inner.PreRecWt.simple[SPA3.Inner.PreRecWt.simple$Year==2020,c(2,3)]<-c(30.65753,3115.114) #assume var from 2019

SPA3.Inner.PreRecWt <- SPA3.Inner.PreRecWt.simple

SPA3.Inner.PreRecWt$cv <- sqrt(SPA3.Inner.PreRecWt$var.y)/SPA3.Inner.PreRecWt$Mean.weight
SPA3.Inner.PreRecWt$kg<-SPA3.Inner.PreRecWt$Mean.weight/1000
SPA3.Inner.PreRecWt$Bmass<-SPA3.Inner.PreRecWt$kg*SPA3.Inner.PreRecWt$NH
SPA3.Inner.PreRecWt


SPA3.InVMS.Weight<-SPA3.Inner.PreRecWt
SPA3.InVMS.Weight

###
# ---- Outside VMS Strata ---- 
###

############ Pre-Recruit (<65 mm)
#use simple mean for Pre-recruit, only TOW_TYPE_ID==1
years <- 1991:surveyyear
X <- length(years)

SPA3.Outer.PreRecWt.simple <- data.frame(Year=years, Mean.weight=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(555399.33, X),Area=rep("OutVMS", X), Age=rep("Pre-Recruit",X))
for(i in 1:length(SPA3.Outer.PreRecWt.simple$Year)){
  temp.data <- BIliveweight[BIliveweight$YEAR==1990+i,]
	#add calculation of variance if required
	SPA3.Outer.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID%in%23:24 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
	SPA3.Outer.PreRecWt.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID%in%23:24 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
}

SPA3.Outer.PreRecWt.simple

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA3.Outer.PreRecWt.simple$Year, SPA3.Outer.PreRecWt.simple$Mean.weight, xout=2020) #  16.55323
SPA3.Outer.PreRecWt.simple[SPA3.Outer.PreRecWt.simple$Year==2020,c(2,3)]<-c(16.55323,1288.750060) #assume var from 2019


SPA3.Outer.PreRecWt<- SPA3.Outer.PreRecWt.simple

SPA3.Outer.PreRecWt$cv <- sqrt(SPA3.Outer.PreRecWt$var.y)/SPA3.Outer.PreRecWt$Mean.weight
SPA3.Outer.PreRecWt$kg<-SPA3.Outer.PreRecWt$Mean.weight/1000
SPA3.Outer.PreRecWt$Bmass<-SPA3.Outer.PreRecWt$kg*SPA3.Outer.PreRecWt$NH
SPA3.Outer.PreRecWt

SPA3.OutVMS.Weight<-SPA3.Outer.PreRecWt
SPA3.OutVMS.Weight

####
#  Make Weight indicies dataframe for SPA3 and export 
####
SPA3.Weight <- rbind(SPA3.SMB.Weight, SPA3.InVMS.Weight, SPA3.OutVMS.Weight)

write.csv(SPA3.Weight, paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA3.Pre-Recruit.Index.Weight.",surveyyear,".csv"))

####
# ---- FIGURE PLOTS -----
##
# ---- Plot No. per Tow ---- 

data.number <- SPA3.Numbers[SPA3.Numbers$Year>=1996,]
data.number$Size <- data.number$Age
data.number$Area_label <- data.number$Area
data.number$Area_label[data.number$Area=="SMB"] <- "Saint Mary's Bay"
data.number$Area_label[data.number$Area=="InVMS"] <- "BILU: Inside VMS"
data.number$Area_label[data.number$Area=="OutVMS"] <- "BILU: Outside VMS"
data.number$Area_label <- factor(data.number$Area_label, levels=c( "Saint Mary's Bay", "BILU: Inside VMS","BILU: Outside VMS" ))

png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA",area,"_Pre-Recruit_Numberpertow",surveyyear,".png"),width=8,height=11,units = "in",res=920)

ggplot(data = data.number, aes(x=Year, y=Mean.nums, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + facet_wrap(~Area_label, ncol = 1) + 
  theme_bw() + ylab("Survey mean no./tow") + xlab("Year") + 
  theme(legend.position = c(0.1, 0.92)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))

dev.off()

#---- Plot weight. per Tow ----

data.weight <- SPA3.Weight[SPA3.Weight$Year>=1996,]
data.weight$Size <- data.weight$Age
data.weight$Area_label <- data.weight$Area
data.weight$Area_label[data.weight$Area=="SMB"] <- "Saint Mary's Bay"
data.weight$Area_label[data.weight$Area=="InVMS"] <- "BILU: Inside VMS"
data.weight$Area_label[data.weight$Area=="OutVMS"] <- "BILU: Outside VMS"
data.weight$Area_label <- factor(data.weight$Area_label, levels=c( "Saint Mary's Bay", "BILU: Inside VMS","BILU: Outside VMS" ))

png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA",area,"_Pre-Recruit_Weightpertow",surveyyear,".png"),width=8,height=11,units = "in",res=920)

ggplot(data = data.weight, aes(x=Year, y=kg  , col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + facet_wrap(~Area_label, ncol = 1) + 
  theme_bw() + ylab("Mean kg/tow") + xlab("Year") + 
  theme(legend.position = c(0.1, 0.95)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))

dev.off()



 




