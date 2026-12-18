###........................................###
###
###    SPA 1B
###    Numbers per tow, Weight per tow
###    Population numbers and biomass
###
###   Rehauled July 2021J.Sameoto
###........................................###

options(stringsAsFactors = FALSE)

#required packages
library(tidyverse)
library(ROracle)
library(PBSmapping)
library(spr) #version 1.04
library(cowplot)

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


###
# read in shell height and meat weight data from database
###
#strata.spa1b<-c(35,37,38,49,51:53)

#SQL - numbers by shell height bin;!NB! this code will exclude cruises that shouldn't be used: UB2000,UB1998,UB1999,UB1999b,JJ2004
quer1 <- ("SELECT *
FROM scallsur.scliveres
WHERE strata_id IN (35, 37, 38, 49, 51, 52, 53)
AND (cruise LIKE 'BA%'
OR cruise LIKE 'BF%'
OR cruise LIKE 'BI%'
OR cruise LIKE 'GM%'
OR cruise LIKE 'RF%')")

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

# Select data from database; execute query with ROracle; numbers by shell height bin
livefreq <- dbGetQuery(chan, quer1)

#add YEAR column to data
livefreq$YEAR <- as.numeric(substr(livefreq$CRUISE,3,6))
livefreq$CruiseID <- paste(livefreq$CRUISE,livefreq$TOW_NO,sep='.') #will be used to assign strata_id to cross ref files

####
# read in meat weight data; this is output from the meat weight/shell height modelling
####

#code for reading in multiple csvs at once and combining into one dataframe from D.Keith (2015)
Year <- c(seq(1997,2019),seq(2021,surveyyear))  
num.years <- length(Year)

BFliveweight <- NULL
for(i in 1:num.years)
{
  # Make a list with each years data in it, extract it as needed later
  temp <- read.csv(paste0(path.directory,assessmentyear,"/Assessment/Data/SurveyIndices/SPA1A1B4and5/BFliveweight",Year[i],".csv",sep="") ,header=T)
  BFliveweight <- rbind(BFliveweight,temp)
}

#add YEAR column to data #NEW IN 2020 - check this doesn't break code!!!
BFliveweight$YEAR <- as.numeric(substr(BFliveweight$CRUISE,3,6))

#check data structure
table(BFliveweight$YEAR)
summary(BFliveweight)
str(BFliveweight)

#convert 
livefreq$lat <- convert.dd.dddd(livefreq$START_LAT) #format lat and lon
livefreq$lon <- convert.dd.dddd(livefreq$START_LONG)
livefreq$ID <- 1:nrow(livefreq)

BFliveweight$lat <- convert.dd.dddd(BFliveweight$START_LAT) #format lat and lon
BFliveweight$lon <- convert.dd.dddd(BFliveweight$START_LONG)
BFliveweight$ID <- 1:nrow(BFliveweight)


####
# post-stratify MBN for East/West line (do for both livefreq and liveweight)
####

# for Midbay North, need to assign strata to East/West
SPA1B.MBN.E <- data.frame(PID=58,POS=1:4,X=c(-65.710, -65.586, -65.197, -65.264),Y=c(45.280, 45.076, 45.237, 45.459)) #New strata
#SPA1B.MBN.E.sf <- st_as_sf(SPA1B.MBN.E, coords = c("X","Y"), crs = 4326) %>% summarise(do_union = FALSE) %>% st_cast("POLYGON")

# For Midbay North (strata id 38), separate into two areas, assign strata id "58" to MNB East   (strata_id 38 is now MBN West)
events <- subset(livefreq,STRATA_ID==38,c("ID","lon","lat"))
names(events) <- c("EID","X","Y")
livefreq$STRATA_ID[livefreq$ID%in%findPolys(events,SPA1B.MBN.E)$EID] <- 58

events <- subset(BFliveweight,STRATA_ID==38,c("ID","lon","lat"))
names(events) <- c("EID","X","Y")
BFliveweight$STRATA_ID[BFliveweight$ID%in%findPolys(events,SPA1B.MBN.E)$EID] <- 58

####
# read in cross reference files for spr
####

quer2 <- ( "SELECT *
          FROM scallsur.screpeatedtows
          WHERE screpeatedtows.cruise LIKE 'BF%'
          AND COMP_TYPE= 'R'")

crossref.BoF <- dbGetQuery(chan, quer2)

crossref.BoF$CruiseID <- paste(crossref.BoF$CRUISE_REF,crossref.BoF$TOW_NO_REF,sep='.')  #create CRUISE_ID on "parent/reference" tow

# merge STRATA_ID from BIlivefreq to the crosssref files based on parent/reference tow
crossref.BoF <- merge(crossref.BoF, subset (livefreq, select=c("STRATA_ID", "CruiseID")), by.x="CruiseID", all=FALSE)

str(crossref.BoF)

#Create ID column on cross reference files for spr
crossref.BoF$CruiseID <- paste(crossref.BoF$CRUISE_REF,crossref.BoF$TOW_NO_REF,sep='.')  #create CRUISE_ID on "parent" tow
crossref.BoF$CruiseID.current <- paste0(crossref.BoF$CRUISE,".",crossref.BoF$TOW_NO) #create CRUISE_ID on "child - current year" tow

#Check for potential errors that will break the SPR estimates
#merge STRATA_ID from BIlivefreq to the crosssref files based on parent/reference tow and find those that don't match for their strata_ID 
crossref.test <- left_join(crossref.BoF, livefreq %>% dplyr::select(CruiseID, STRATA_ID.current = STRATA_ID, TOW_TYPE_ID.current = TOW_TYPE_ID), by=c("CruiseID.current" = "CruiseID"))
crossref.test$STRATA_ID <- as.numeric(crossref.test$STRATA_ID)
crossref.test$STRATA_ID.current <- as.numeric(crossref.test$STRATA_ID.current)
crossref.test$strata_diff <- crossref.test$STRATA_ID -  crossref.test$STRATA_ID.current

#Strata IDs that need fixing 
crossref.test %>% filter(strata_diff!=0)

#tows that are not tow type 1 or 5 but are repeats that should not have been!
crossref.test %>% filter(!TOW_TYPE_ID.current%in%c(1,5))



# ---- correct data-sets for errors ----

#-some repearted tows will not be assigned to the same strata as the "parent" tow due to where the START LAT and LONG are
#-repeated tows should be corrected to match parent tow
#-some experimental tows were used as parent tows for repeats, these should be removed
#-these errors are identified by sleuthing after the spr function won't run

#1. In 2012, tow 323 assinged to 58, but parent tow in 38
livefreq[livefreq$CRUISE == "BF2012" & livefreq$TOW_NO == 323,]
livefreq$STRATA_ID[livefreq$CRUISE == "BF2012" & livefreq$TOW_NO == 323] <- "38"

BFliveweight[BFliveweight$CRUISE == "BF2012" & BFliveweight$TOW_NO == 323,]
BFliveweight$STRATA_ID[BFliveweight$CRUISE == "BF2012" & BFliveweight$TOW_NO == 323] <- "38"

#2. In 2013, Tow 288 was experimental but repeated in 2014.
crossref.BoF[crossref.BoF$CRUISE_REF == "BF2013" & crossref.BoF$TOW_NO_REF == 288,]
crossref.BoF <- crossref.BoF[-c(which(crossref.BoF$CRUISE_REF == "BF2013" & crossref.BoF$TOW_NO_REF == 288)),]

#3. In 2013, tow 96 was experimental, but repeated in 2014
crossref.BoF[crossref.BoF$CRUISE_REF == "BF2013" & crossref.BoF$TOW_NO_REF == "96",]
crossref.BoF <- crossref.BoF[-c(which(crossref.BoF$CRUISE_REF == "BF2013" & crossref.BoF$TOW_NO_REF == "96")),]

#4. In BF2019.211 was experimental but repated in BF2021 as tow 223
crossref.BoF[crossref.BoF$CRUISE_REF == "BF2019" & crossref.BoF$TOW_NO_REF == "211",]
crossref.BoF <- crossref.BoF[-c(which(crossref.BoF$CRUISE_REF == "BF2019" & crossref.BoF$TOW_NO_REF == "211")),]

#5. In 2026, tow 126 assinged to 38, but parent tow in 58
livefreq[livefreq$CRUISE == "BF2026" & livefreq$TOW_NO == 126,]
livefreq$STRATA_ID[livefreq$CRUISE == "BF2026" & livefreq$TOW_NO == 126] <- "58"

BFliveweight[BFliveweight$CRUISE == "BF2026" & BFliveweight$TOW_NO == 126,]
BFliveweight$STRATA_ID[BFliveweight$CRUISE == "BF2026" & BFliveweight$TOW_NO == 126] <- "58"


## ---- Subset data for individual years for SPR command (ONLY TOW_TYPE==1 AND  ONLY TOW_TYPE==5) ----
tows <- c(1,5)
#livefreq 
year <- c(seq(2008,2019),seq(2021,surveyyear)) 
for(i in unique(year)){
  sub <- subset(livefreq, YEAR==i & TOW_TYPE_ID%in%tows)
  assign(paste0("livefreq", i), sub)
}


#liveweight 
year <- c(seq(2008,2019),seq(2021,surveyyear)) 
for(i in unique(year)){
  sub <- subset(BFliveweight, YEAR==i & TOW_TYPE_ID%in%tows)
  assign(paste0("liveweight", i), sub)
}

#Crossref 
year <- c(seq(2009,2019),seq(2021,surveyyear)) 
for(i in unique(year)){
  sub <- subset(crossref.BoF, CRUISE==paste0("BF",i))
  assign(paste0("crossref.BoF.", i), sub)
}

#Note: checking for mismatches between parent and child tows for repeats in a pain in the a$$... 	

####
###
### ---- PRE-RECRUIT NUMBERS PER TOW AND POPULATION NUMBERS ---- 
###
####


####
# ---- 1. Cape Spencer (simple mean for whole area) ----
####

############ Pre-Recruit < 65mm

#use simple mean for pre-recruit, only TOW_TYPE_ID==1

years <- 1997:surveyyear
X <- length(years)

SPA1B.CS.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep (191023.77,X), Area=rep("CS", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA1B.CS.PreRec.simple$Year)){
  temp.data <- livefreq[livefreq$YEAR==1996+i,]

SPA1B.CS.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==37 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
SPA1B.CS.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==37 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA1B.CS.PreRec.simple

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA1B.CS.PreRec.simple$Year, SPA1B.CS.PreRec.simple$Mean.nums, xout=2020) #  54.87414
SPA1B.CS.PreRec.simple[SPA1B.CS.PreRec.simple$Year==2020,c("Mean.nums","var.y")] <- c(54.87414, 64404.172562) #assume var from 2019

#calculate CV and Pop. estimate
SPA1B.CS.PreRec.simple$sd <- sqrt(SPA1B.CS.PreRec.simple$var.y)
SPA1B.CS.PreRec.simple$Pop <- SPA1B.CS.PreRec.simple$Mean.nums*SPA1B.CS.PreRec.simple$NH

SPA1B.CS.Numbers <- SPA1B.CS.PreRec.simple

####
# ---- 2. Middle Bay North (spr) ----
####

#2a. Middle Bay North - EAST

####Pre-Recruit (< 65mm)

years <- 1997:surveyyear
X <- length(years)

SPA1B.MBNE.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), Prop=rep(0.732, X))
for(i in 1:length(SPA1B.MBNE.PreRec.simple$Year)){
	temp.data <- livefreq[livefreq$YEAR==1996+i,]
SPA1B.MBNE.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==58 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
SPA1B.MBNE.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==58 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}

SPA1B.MBNE.PreRec.simple

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA1B.MBNE.PreRec.simple$Year, SPA1B.MBNE.PreRec.simple$Mean.nums, xout=2020) #   32.899
SPA1B.MBNE.PreRec.simple[SPA1B.MBNE.PreRec.simple$Year==2020,c("Mean.nums","var.y")] <- c( 56.20931, 10078.994733) #assume var from 2019

SPA1B.MBNE.PreRec <- SPA1B.MBNE.PreRec.simple

#2b. Middle Bay North - WEST

############Pre-Recruit (< 65mm)

years <- 1997:surveyyear
X <- length(years)

SPA1B.MBNW.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), Prop=rep(0.268, X))
for(i in 1:length(SPA1B.MBNW.PreRec.simple$Year)){
	temp.data <- livefreq[livefreq$YEAR==1996+i,]

SPA1B.MBNW.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==38 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
SPA1B.MBNW.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==38 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA1B.MBNW.PreRec.simple

#fill in missing years, assume 1997-2002 same as MBNE, interpolate 2004
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==1997,c(2,3)]<-c(17.633333, 139.143333)
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==1998,c(2,3)]<-c(2.083333, 6.217667)
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==1999,c(2,3)]<-c(4.600000, 84.640000)
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==2000,c(2,3)]<-c(7.733333, 194.304242)
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==2001,c(2,3)]<-c(6.746154, 119.589359)
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==2002,c(2,3)]<-c(11.245455, 148.544727) #only 1 tow in West

#interpolate 2004
approx(SPA1B.MBNW.PreRec.simple$Year, SPA1B.MBNW.PreRec.simple$Mean.nums, xout=2004) #6.807941; No tows in W
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==2004,c(2,3)]<-c(30.72824, 65.701912) #var from previous year

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA1B.MBNW.PreRec.simple$Year, SPA1B.MBNW.PreRec.simple$Mean.nums, xout=2020) #  55.93472
SPA1B.MBNW.PreRec.simple[SPA1B.MBNW.PreRec.simple$Year==2020,c("Mean.nums","var.y")] <- c(55.93472, 6907.952778) #assume var from 2019

SPA1B.MBNW.PreRec <- SPA1B.MBNW.PreRec.simple


#Calculate survey index for MBN (east and west combined proportionally)

#PreRecruit
years <- 1997:surveyyear
X <- length(years)

SPA1B.MBNW.PreRec$prop.mean <- SPA1B.MBNW.PreRec$Prop*SPA1B.MBNW.PreRec$Mean.nums
SPA1B.MBNE.PreRec$prop.mean <- SPA1B.MBNE.PreRec$Prop*SPA1B.MBNE.PreRec$Mean.nums

#SPA1B.MBN.Rec <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=c(rep("simple",10),rep("spr",13)), NH=rep (294145.4,X), Area=rep("MBN", X), Age=rep("Recruit", X)) #update the value in ("spr", value) each year; eg 11 in 2017, 13 in 2019

SPA1B.MBN.PreRec <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep(NA,X), NH=rep(294145.4,X), Area=rep("MBN", X), Age=rep("Pre-Recruit", X)) 

SPA1B.MBN.PreRec$Mean.nums <- SPA1B.MBNW.PreRec$prop.mean + SPA1B.MBNE.PreRec$prop.mean
SPA1B.MBN.PreRec$var.y <- (SPA1B.MBNW.PreRec$Prop*SPA1B.MBNW.PreRec$var.y)+(SPA1B.MBNE.PreRec$Prop*SPA1B.MBNE.PreRec$var.y)
SPA1B.MBN.PreRec$sd <- sqrt(SPA1B.MBN.PreRec$var.y)
SPA1B.MBN.PreRec$Pop <- SPA1B.MBN.PreRec$Mean.nums*SPA1B.MBN.PreRec$NH
SPA1B.MBN.PreRec$method <- SPA1B.MBNW.PreRec$method 

SPA1B.MBN.PreRec

SPA1B.MBN.Numbers <- SPA1B.MBN.PreRec

####
# ---- 3. Upper Bay 28C (simple) ----
####

############Pre-Recruit (< 65mm)

years <- 2001:surveyyear
X <- length(years)

SPA1B.28C.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(88000.2,X),Area=rep("28C", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA1B.28C.PreRec.simple$Year)){
  temp.data <- livefreq[livefreq$YEAR==2000+i,]

SPA1B.28C.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==53 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
SPA1B.28C.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==53 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA1B.28C.PreRec.simple

#assume 1997-2000 same as MBN
SPA1B.28C.PreRec.simple <- rbind(SPA1B.MBN.PreRec[SPA1B.MBN.PreRec$Year<2001,c(1:7)], SPA1B.28C.PreRec.simple)
SPA1B.28C.PreRec.simple[c(1:4), "NH"] <- 88000.2
SPA1B.28C.PreRec.simple[c(1:4), "Area"] <- "28C"

#interpolate for other years
approx(SPA1B.28C.PreRec.simple$Year, SPA1B.28C.PreRec.simple$Mean.nums, xout=2004) #40.01952
SPA1B.28C.PreRec.simple[SPA1B.28C.PreRec.simple$Year==2004,"Mean.nums"] <- 40.01952
SPA1B.28C.PreRec.simple[SPA1B.28C.PreRec.simple$Year==2004,"var.y"] <-  62.56097  #assume var from 2003 
#SPA1B.28C.Rec.simple$sd <- sqrt(SPA1B.28C.Rec.simple$var.y)
#SPA1B.28C.Rec.simple$Pop<- SPA1B.28C.Rec.simple$Mean.nums*SPA1B.28C.Rec.simple$NH

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA1B.28C.PreRec.simple$Year, SPA1B.28C.PreRec.simple$Mean.nums, xout=2020) #  57.85
SPA1B.28C.PreRec.simple[SPA1B.28C.PreRec.simple$Year==2020,c("Mean.nums","var.y")] <- c(57.85, 18970.36309) #assume var from 2019

SPA1B.28C.PreRec.simple$sd <- sqrt(SPA1B.28C.PreRec.simple$var.y)
SPA1B.28C.PreRec.simple$Pop <- SPA1B.28C.PreRec.simple$Mean.nums*SPA1B.28C.PreRec.simple$NH

#combine Recruit and Commercial dataframes
SPA1B.28C.Numbers <- SPA1B.28C.PreRec.simple

####
# ---- 4. 28D Outer Bay ----
####

############ Pre-Recruit < 65mm
#use simple mean for pre-recruit, only TOW_TYPE_ID==1
years <- 2001:surveyyear
X <- length(years)

SPA1B.Out.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(56009.89, X),Area=rep("Out", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA1B.Out.PreRec.simple$Year)){
  temp.data <- livefreq[livefreq$YEAR==2000+i,]
SPA1B.Out.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==49 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
SPA1B.Out.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==49 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA1B.Out.PreRec.simple

#assume 1997-2000 same as MBN
SPA1B.Out.PreRec.simple <- rbind(SPA1B.MBN.PreRec[SPA1B.MBN.PreRec$Year<2001,c(1:7)], SPA1B.Out.PreRec.simple)
SPA1B.Out.PreRec.simple[c(1:4), "NH"]<-56009.89
SPA1B.Out.PreRec.simple[c(1:4), "Area"]<-"Out"

#interpolate missing year
approx(SPA1B.Out.PreRec.simple $Year, SPA1B.Out.PreRec.simple $Mean.nums, xout=2004)# 4.141667
SPA1B.Out.PreRec.simple[SPA1B.Out.PreRec.simple$Year==2004, c("Mean.nums", "var.y")]<- c(4.141667,3.12500) #assume same var as 2003 

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA1B.Out.PreRec.simple$Year, SPA1B.Out.PreRec.simple$Mean.nums, xout=2020) #   9.94375
SPA1B.Out.PreRec.simple[SPA1B.Out.PreRec.simple$Year==2020,c("Mean.nums","var.y")] <- c(10.46875, 1558.99125) #assume var from 2019 but since var was 0 in 2019, assume var from 2021


SPA1B.Out.PreRec.simple$sd <- sqrt(SPA1B.Out.PreRec.simple$var.y)
SPA1B.Out.PreRec.simple$Pop <- SPA1B.Out.PreRec.simple$Mean.nums*SPA1B.Out.PreRec.simple$NH


#combine Recruit and Commercial dataframes
SPA1B.Out.Numbers <- SPA1B.Out.PreRec.simple

####
# ---- 5. Advocate Harbour ----
####

############ Pre-Recruit < 65mm
#use simple mean for recruit, only TOW_TYPE_ID==1

years <- 2001:surveyyear
X <- length(years)

SPA1B.AH.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(8626.27, X),Area=rep("AH", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA1B.AH.PreRec.simple$Year)){
  temp.data <- livefreq[livefreq$YEAR==2000+i,]

SPA1B.AH.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==35 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
SPA1B.AH.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==35 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA1B.AH.PreRec.simple

#assume 1997-2000 same as MBN
SPA1B.AH.PreRec.simple <- rbind(SPA1B.MBN.PreRec[SPA1B.MBN.PreRec$Year<2001,c(1:7)], SPA1B.AH.PreRec.simple)
SPA1B.AH.PreRec.simple[c(1:4), "NH"]<-8626.27
SPA1B.AH.PreRec.simple[c(1:4), "Area"]<-"AH"

#interpolate missing year 2004 
approx(SPA1B.AH.PreRec.simple$Year, SPA1B.AH.PreRec.simple $Mean.nums, xout=2004)#121.6667
SPA1B.AH.PreRec.simple[SPA1B.AH.PreRec.simple$Year==2004,c("Mean.nums", "var.y")]<-c(121.6667,186.7633) #assume var from 2003

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA1B.AH.PreRec.simple$Year, SPA1B.AH.PreRec.simple$Mean.nums, xout=2020) #   112.7125
SPA1B.AH.PreRec.simple[SPA1B.AH.PreRec.simple$Year==2020,c("Mean.nums","var.y")] <- c(112.7125, 93527.65583 ) #assume var from 2019

SPA1B.AH.PreRec <- SPA1B.AH.PreRec.simple
SPA1B.AH.PreRec$sd <- sqrt(SPA1B.AH.PreRec$var.y)
SPA1B.AH.PreRec$Pop <- SPA1B.AH.PreRec$Mean.nums*SPA1B.AH.PreRec$NH


SPA1B.AH.Numbers <- SPA1B.AH.PreRec

####
# ---- 6. Spencer's Island ----
####

############ Pre-Recruit < 65mm

#use simple mean for recruit, only TOW_TYPE_ID==1

years <- 2005:surveyyear
X <- length(years)

SPA1B.SI.PreRec.simple <- data.frame(Year=years, Mean.nums = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), NH = rep (20337.96,X), Area = rep("SI", X),Age = rep("Pre-Recruit",X))
for (i in 1:length(SPA1B.SI.PreRec.simple$Year)) {
  temp.data <- livefreq[livefreq$YEAR == 2004 + i,]

	SPA1B.SI.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID == 52 & temp.data$TOW_TYPE_ID == 1, 11:23],1,sum))
	SPA1B.SI.PreRec.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID == 52 & temp.data$TOW_TYPE_ID == 1, 11:23],1,sum))
}
SPA1B.SI.PreRec.simple

#assume 1997-2000 same as MBN; assume 2001-2004 same as Outer
SPA1B.SI.PreRec.simple <- rbind(SPA1B.Out.PreRec.simple[c(5:8),c(1:7)], SPA1B.SI.PreRec.simple)
SPA1B.SI.PreRec.simple <- rbind(SPA1B.MBN.PreRec[SPA1B.MBN.PreRec$Year < 2001,c(1:7)], SPA1B.SI.PreRec.simple)
SPA1B.SI.PreRec.simple[SPA1B.SI.PreRec.simple$Year < 2005, "NH"] <- 20337.96
SPA1B.SI.PreRec.simple[SPA1B.SI.PreRec.simple$Year < 2005, "Area"] <- "SI"

#interpolate missing year 2020
approx(SPA1B.SI.PreRec.simple$Year, SPA1B.SI.PreRec.simple$Mean.nums, xout = 2020)#8.36
SPA1B.SI.PreRec.simple[SPA1B.SI.PreRec.simple$Year == 2020,c("Mean.nums", "var.y")] <- c(8.36, 649.80000) #assume 2019 variance 


#calculate CV and Pop. estimate
SPA1B.SI.PreRec.simple$sd <- sqrt(SPA1B.SI.PreRec.simple$var.y)
SPA1B.SI.PreRec.simple$Pop <- SPA1B.SI.PreRec.simple$Mean.nums*SPA1B.SI.PreRec.simple$NH


SPA1B.SI.Numbers <- SPA1B.SI.PreRec.simple


####
# ---- 7. Scots Bay ----
####

############ Pre-Recruit < 65mm

#use simple mean for pre-recruit, only TOW_TYPE_ID==1

years <- 2005:surveyyear
X <- length(years)

SPA1B.SB.PreRec.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep (19415.98,X), Area=rep("SB", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA1B.SB.PreRec.simple$Year)){
  temp.data <- livefreq[livefreq$YEAR==2004+i,]

	SPA1B.SB.PreRec.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==51 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
	SPA1B.SB.PreRec.simple[i,3] <- var(apply(temp.data[temp.data$STRATA_ID==51 & temp.data$TOW_TYPE_ID==1, 11:23],1,sum))
}
SPA1B.SB.PreRec.simple

#assume 1997-2000 same as MBN; assume 2001-2004 same as Outer
SPA1B.SB.PreRec.simple <- rbind(SPA1B.Out.PreRec.simple[c(5:8),c(1:7)], SPA1B.SB.PreRec.simple)
SPA1B.SB.PreRec.simple <- rbind(SPA1B.MBN.PreRec[SPA1B.MBN.PreRec$Year<2001,c(1:7)], SPA1B.SB.PreRec.simple)
SPA1B.SB.PreRec.simple[SPA1B.SB.PreRec.simple$Year<2005, "NH"] <- 19415.98
SPA1B.SB.PreRec.simple[SPA1B.SB.PreRec.simple$Year<2005, "Area"] <- "SB"

#interpolate missing year 2020
approx(SPA1B.SB.PreRec.simple$Year, SPA1B.SB.PreRec.simple$Mean.nums, xout = 2020)#42.8875
SPA1B.SB.PreRec.simple[SPA1B.SB.PreRec.simple$Year == 2020,c("Mean.nums", "var.y")] <- c(42.8875, 10745.94000) #assume 2019 variance 

#calculate CV and Pop. estimate
SPA1B.SB.PreRec.simple$sd <- sqrt(SPA1B.SB.PreRec.simple$var.y)
SPA1B.SB.PreRec.simple$Pop<-SPA1B.SB.PreRec.simple$Mean.nums*SPA1B.SB.PreRec.simple$NH

SPA1B.SB.Numbers <- SPA1B.SB.PreRec.simple

####
# ---- Make Numbers dataframe for SPA 1B ----
####

SPA1B.Numbers <- rbind (SPA1B.CS.Numbers, SPA1B.MBN.Numbers, SPA1B.28C.Numbers, SPA1B.Out.Numbers, SPA1B.AH.Numbers, SPA1B.SI.Numbers, SPA1B.SB.Numbers)

write.csv(SPA1B.Numbers, paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA1B.Prerecruit.Index.Numbers.",surveyyear,".csv"))


###
###
### ---- PRE-RECRUIT WEIGHT PER TOW  ----
###
###


####
# ---- 1. Cape Spencer (simple mean for whole area) ----
####

############ Pre-Recruit < 65mm
#use simple mean
years <- 1997:surveyyear
X <- length(years)

SPA1B.CS.PreRecWt.simple <- data.frame(Year=years, Mean.wt=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(191023.77, X),Area=rep("CS",X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA1B.CS.PreRecWt.simple$Year)){
  temp.data <- BFliveweight[BFliveweight$YEAR==1996+i,]

	SPA1B.CS.PreRecWt.simple[i,2]<- mean(apply(temp.data[temp.data$STRATA_ID==37 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
	SPA1B.CS.PreRecWt.simple[i,3]<- var(apply(temp.data[temp.data$STRATA_ID==37 & temp.data$TOW_TYPE_ID==1, 13:25],1,sum))
 }
SPA1B.CS.PreRecWt.simple

#interpolate missing year 2020
approx(SPA1B.CS.PreRecWt.simple$Year, SPA1B.CS.PreRecWt.simple$Mean.wt, xout = 2020)#30.64087
SPA1B.CS.PreRecWt.simple[SPA1B.CS.PreRecWt.simple$Year == 2020,c("Mean.wt", "var.y")] <- c(30.64087, 3489.761) #assume 2019 variance 

SPA1B.CS.PreRecWt.simple$cv <- sqrt(SPA1B.CS.PreRecWt.simple$var.y)/SPA1B.CS.PreRecWt.simple$Mean.wt
SPA1B.CS.PreRecWt.simple$kg.tow <- SPA1B.CS.PreRecWt.simple$Mean.wt/1000
SPA1B.CS.PreRecWt.simple$Bmass <- (SPA1B.CS.PreRecWt.simple$kg*SPA1B.CS.PreRecWt.simple$NH)/1000

#combine Recruit and Commercial dataframes
SPA1B.CS.Weight <- SPA1B.CS.PreRecWt.simple

####
# ---- 2. Middle Bay North (spr) ----
####

#2a. Middle Bay North - EAST (fake strada_id==58)

############ Pre-Recruit (< 65mm)
years <- 1997:surveyyear
X <- length(years)

SPA1B.MBNE.PreRecWt.simple <- data.frame(Year=years, Mean.wt = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), Prop = rep(0.732, X))
for (i in 1:length(SPA1B.MBNE.PreRecWt.simple$Year)){
	temp.data <- BFliveweight[BFliveweight$YEAR== 1996+i,]
SPA1B.MBNE.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID==58 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
SPA1B.MBNE.PreRecWt.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID==58 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
}
SPA1B.MBNE.PreRecWt.simple

#interpolate missing year 2020
approx(SPA1B.MBNE.PreRecWt.simple$Year, SPA1B.MBNE.PreRecWt.simple$Mean.wt, xout = 2020)#97.88638
SPA1B.MBNE.PreRecWt.simple[SPA1B.MBNE.PreRecWt.simple$Year == 2020,c("Mean.wt", "var.y")] <- c(97.88638, 13005.06335) #assume 2019 variance 


SPA1B.MBNE.PreRecWt <- SPA1B.MBNE.PreRecWt.simple
SPA1B.MBNE.PreRecWt$cv <- sqrt(SPA1B.MBNE.PreRecWt$var.y)/SPA1B.MBNE.PreRecWt$Mean.wt
SPA1B.MBNE.PreRecWt


#2b. Middle Bay North - WEST

############ Pre-Recruit (< 65 mm)
years <- 1997:surveyyear
X <- length(years)

SPA1B.MBNW.PreRecWt.simple <- data.frame(Year = years, Mean.wt = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), Prop = rep(0.268, X))
for (i in 1:length(SPA1B.MBNW.PreRecWt.simple$Year)) {
	temp.data <- BFliveweight[BFliveweight$YEAR == 1996 + i,]
SPA1B.MBNW.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID == 38 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
SPA1B.MBNW.PreRecWt.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID == 38 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
}
SPA1B.MBNW.PreRecWt.simple

#fill in missing years, assume 1997-2002 same as MBNE, interpolate 2004
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==1997, c(2,3)]<-c(27.310435,   465.03022)
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==1998, c(2,3)]<-c(3.573553,    16.78846)
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==1999, c(2,3)]<-c(4.638241,    86.05313)
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==2000, c(2,3)]<-c(9.110645,   200.296781)
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==2001, c(2,3)]<-c(11.148441,   306.12047)
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==2002, c(2,3)]<-c(12.001623,   266.08030)
#2004
approx(SPA1B.MBNW.PreRecWt.simple$Year, SPA1B.MBNW.PreRecWt.simple$Mean.wt, xout=2004) # 26.86311; No tows in W
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==2004,c(2,3)]<- c(26.86311,180.0534 )#previous years variance
#2020
approx(SPA1B.MBNW.PreRecWt.simple$Year, SPA1B.MBNW.PreRecWt.simple$Mean.wt, xout=2020) #66.15339
SPA1B.MBNW.PreRecWt.simple[SPA1B.MBNW.PreRecWt.simple$Year==2020,c(2,3)]<- c(66.15339,6466.6263) # take 2019 


SPA1B.MBNW.PreRecWt <- SPA1B.MBNW.PreRecWt.simple
SPA1B.MBNW.PreRecWt <- SPA1B.MBNW.PreRecWt %>% arrange(Year)
SPA1B.MBNW.PreRecWt

#Calculate survey index for MBN

#Pre-Recruit

years <- 1997:surveyyear
X <- length(years)

SPA1B.MBNW.PreRecWt$prop.mean <- SPA1B.MBNW.PreRecWt$Prop*SPA1B.MBNW.PreRecWt$Mean.wt
SPA1B.MBNE.PreRecWt$prop.mean <- SPA1B.MBNE.PreRecWt$Prop*SPA1B.MBNE.PreRecWt$Mean.wt

SPA1B.MBN.PreRecWt <- data.frame(Year=years, Mean.wt=rep(NA,X), var.y=rep(NA,X), method=rep(NA,X), NH=rep (294145.4,X), Area=rep("MBN", X), Age=rep("Pre-Recruit", X)) #

SPA1B.MBN.PreRecWt$Mean.wt <- SPA1B.MBNW.PreRecWt$prop.mean + SPA1B.MBNE.PreRecWt$prop.mean
SPA1B.MBN.PreRecWt$var.y <- (SPA1B.MBNW.PreRecWt$Prop*SPA1B.MBNW.PreRecWt$var.y) + (SPA1B.MBNE.PreRecWt$Prop*SPA1B.MBNE.PreRecWt$var.y)

SPA1B.MBN.PreRecWt$cv <- sqrt(SPA1B.MBN.PreRecWt$var.y)/SPA1B.MBN.PreRecWt$Mean.wt
SPA1B.MBN.PreRecWt$kg.tow <- SPA1B.MBN.PreRecWt$Mean.wt/1000
SPA1B.MBN.PreRecWt$Bmass <- (SPA1B.MBN.PreRecWt$kg.tow*SPA1B.MBN.PreRecWt$NH)/1000
SPA1B.MBN.PreRecWt$method <- SPA1B.MBNW.PreRecWt$method  


SPA1B.MBN.Weight <- SPA1B.MBN.PreRecWt


####
# ---- 3. Upper Bay 28C ----
####

############Pre-Recruit (< 65mm)
years <- 2001:surveyyear
X <- length(years)

SPA1B.28C.PreRecWt.simple <- data.frame(Year = years, Mean.wt = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), NH = rep(88000.2, X), Area = rep("28C",X), Age = rep("Pre-Recruit", X))
for (i in 1:length(SPA1B.28C.PreRecWt.simple$Year)) {
	temp.data <- BFliveweight[BFliveweight$YEAR == 2000 + i,]
SPA1B.28C.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID == 53 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
SPA1B.28C.PreRecWt.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID == 53 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
}
SPA1B.28C.PreRecWt.simple

#assume 1997:2000 was the same as MBN
SPA1B.28C.PreRecWt.simple <- rbind(SPA1B.MBN.PreRecWt[SPA1B.MBN.PreRecWt$Year<2001, c(1:7)], SPA1B.28C.PreRecWt.simple)
SPA1B.28C.PreRecWt.simple[SPA1B.28C.PreRecWt.simple$Year<2001, "NH"] <- 88000.2
SPA1B.28C.PreRecWt.simple[SPA1B.28C.PreRecWt.simple$Year<2001, "Area"] <- "28C"

#interpolate 2004
approx(SPA1B.28C.PreRecWt.simple$Year, SPA1B.28C.PreRecWt.simple$Mean.wt, xout=2004)#55.34895
SPA1B.28C.PreRecWt.simple[SPA1B.28C.PreRecWt.simple$Year==2004,c(2,3)]<-c(55.34895,138.6561) #prev year var 

#interpolate 2020
approx(SPA1B.28C.PreRecWt.simple$Year, SPA1B.28C.PreRecWt.simple$Mean.wt, xout=2020)#70.45906
SPA1B.28C.PreRecWt.simple[SPA1B.28C.PreRecWt.simple$Year==2020,c(2,3)]<-c(70.45906,7931.3881) #use 2019 year var

SPA1B.28C.PreRecWt <- SPA1B.28C.PreRecWt.simple
SPA1B.28C.PreRecWt$cv <- sqrt(SPA1B.28C.PreRecWt$var.y)/SPA1B.28C.PreRecWt$Mean.wt
SPA1B.28C.PreRecWt$kg.tow <- SPA1B.28C.PreRecWt$Mean.wt/1000
SPA1B.28C.PreRecWt$Bmass <- (SPA1B.28C.PreRecWt$kg.tow*SPA1B.28C.PreRecWt$NH)/1000

SPA1B.28C.Weight <- SPA1B.28C.PreRecWt

####
#---- 4. 28D Outer Bay ----
####

############ Pre-Recruit (< 65mm)
years <- 2001:surveyyear
X <- length(years)

SPA1B.Out.PreRecWt.simple <- data.frame(Year = years, Mean.wt = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), NH = rep(56009.89, X),Area = rep("Out",X), Age = rep("Pre-Recruit", X))
for (i in 1:length(SPA1B.Out.PreRecWt.simple$Year)) {
	temp.data <- BFliveweight[BFliveweight$YEAR == 2000 + i,]
SPA1B.Out.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID == 49 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
SPA1B.Out.PreRecWt.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID == 49 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
}
SPA1B.Out.PreRecWt.simple

#assume 1997:2000 was the same as MBN
SPA1B.Out.PreRecWt.simple <- rbind(SPA1B.MBN.PreRecWt[SPA1B.MBN.PreRecWt$Year<2001, c(1:7)], SPA1B.Out.PreRecWt.simple)
SPA1B.Out.PreRecWt.simple[SPA1B.Out.PreRecWt.simple$Year<2001, "NH"] <- 56009.89
SPA1B.Out.PreRecWt.simple[SPA1B.Out.PreRecWt.simple$Year<2001, "Area"] <- "Out"

#interpolate 2004
approx(SPA1B.Out.PreRecWt.simple$Year, SPA1B.Out.PreRecWt.simple$Mean.wt, xout=2004)#5.473561
SPA1B.Out.PreRecWt.simple[SPA1B.Out.PreRecWt.simple$Year==2004,c("Mean.wt","var.y")] <- c(5.473561,13.27692)# var from 2003

#interpolate 2020
approx(SPA1B.Out.PreRecWt.simple$Year, SPA1B.Out.PreRecWt.simple$Mean.wt, xout=2020)#11.3634
SPA1B.Out.PreRecWt.simple[SPA1B.Out.PreRecWt.simple$Year==2020,c("Mean.wt","var.y")] <- c(11.3634,1968.68724) #larger so take 2021 var 2019 too small 

SPA1B.Out.PreRecWt <- SPA1B.Out.PreRecWt.simple #as of 2022 -- since no major difference in esimators - easier to deal with cvs 
SPA1B.Out.PreRecWt$cv <- sqrt(SPA1B.Out.PreRecWt$var.y)/SPA1B.Out.PreRecWt$Mean.wt
SPA1B.Out.PreRecWt$kg.tow <- SPA1B.Out.PreRecWt$Mean.wt/1000
SPA1B.Out.PreRecWt$Bmass <- (SPA1B.Out.PreRecWt$kg.tow*SPA1B.Out.PreRecWt$NH)/1000

SPA1B.Out.Weight <- SPA1B.Out.PreRecWt


####
# ---- 5. Advocate Harbour -----
####

############ Pre-Recruit < 65mm
#use simple mean for pre- recruit, only TOW_TYPE_ID==1
years <- 2001:surveyyear
X <- length(years)

SPA1B.AH.PreRecWt.simple <- data.frame(Year = years, Mean.wt = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), NH = rep(8626.27, X), Area = rep("AH",X), Age = rep("Pre-Recruit", X))
for (i in 1:length(SPA1B.AH.PreRecWt.simple$Year)) {
	temp.data <- BFliveweight[BFliveweight$YEAR == 2000 + i,]
SPA1B.AH.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID == 35 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
SPA1B.AH.PreRecWt.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID == 35 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
}
SPA1B.AH.PreRecWt.simple

#assume 1997:2000 was the same as MBN
SPA1B.AH.PreRecWt.simple <- rbind(SPA1B.MBN.PreRecWt[SPA1B.MBN.PreRecWt$Year < 2001, c(1:7)], SPA1B.AH.PreRecWt.simple)
SPA1B.AH.PreRecWt.simple[SPA1B.AH.PreRecWt.simple$Year < 2001, "NH"] <- 8626.27
SPA1B.AH.PreRecWt.simple[SPA1B.AH.PreRecWt.simple$Year < 2001, "Area"] <- "AH"

#interpolate 2004
approx(SPA1B.AH.PreRecWt.simple$Year, SPA1B.AH.PreRecWt.simple$Mean.wt, xout = 2004) # 131.7752
SPA1B.AH.PreRecWt.simple[SPA1B.AH.PreRecWt.simple$Year == 2004,c("Mean.wt","var.y")] <- c(131.7752, 824.6359)

#interpolate 2020
approx(SPA1B.AH.PreRecWt.simple$Year, SPA1B.AH.PreRecWt.simple$Mean.wt, xout = 2020) #183.9493
SPA1B.AH.PreRecWt.simple[SPA1B.AH.PreRecWt.simple$Year == 2020,c("Mean.wt","var.y")] <- c(183.9493, 175007.1055)# prev year var 

SPA1B.AH.PreRecWt <- SPA1B.AH.PreRecWt.simple
SPA1B.AH.PreRecWt$cv <- sqrt(SPA1B.AH.PreRecWt$var.y)/SPA1B.AH.PreRecWt$Mean.wt
SPA1B.AH.PreRecWt$kg.tow <- SPA1B.AH.PreRecWt$Mean.wt/1000
SPA1B.AH.PreRecWt$Bmass <- SPA1B.AH.PreRecWt$kg.tow*SPA1B.AH.PreRecWt$NH/1000


SPA1B.AH.Weight <- SPA1B.AH.PreRecWt

####
#  ---- 6.Spencer's Island  (simple mean for whole area) ----
####

############ Pre-Recruit < 65mm
#use simple mean
years <- 2005:surveyyear
X <- length(years)

SPA1B.SI.PreRecWt.simple <- data.frame(Year = years, Mean.wt = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), NH = rep(20337.96, X), Area = rep("SI",X), Age = rep("Pre-Recruit", X))
for (i in 1:length(SPA1B.SI.PreRecWt.simple$Year)) {
  temp.data <- BFliveweight[BFliveweight$YEAR == 2004 + i,]
	SPA1B.SI.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID == 52 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
	SPA1B.SI.PreRecWt.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID == 52 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
}
SPA1B.SI.PreRecWt.simple

#assume 2001:2004 was the same as Outer Bay 28D
SPA1B.SI.PreRecWt.simple <- rbind(SPA1B.Out.PreRecWt.simple[c(5:8), c(1:7)], SPA1B.SI.PreRecWt.simple)

#assume 1997:2000 was the same as MBN
SPA1B.SI.PreRecWt.simple <- rbind(SPA1B.MBN.PreRecWt[SPA1B.MBN.PreRecWt$Year < 2001, c(1:7)], SPA1B.SI.PreRecWt.simple)

#interpolate missing year 2020
approx(SPA1B.SI.PreRecWt.simple$Year, SPA1B.SI.PreRecWt.simple$Mean.wt, xout = 2020)#12.12243

SPA1B.SI.PreRecWt.simple[SPA1B.SI.PreRecWt.simple$Year == 2020,c("Mean.wt","var.y")] <- c(12.12243, 1121.424818)

SPA1B.SI.PreRecWt.simple[SPA1B.SI.PreRecWt.simple$Year < 2005, "NH"] <- 20337.96
SPA1B.SI.PreRecWt.simple[SPA1B.SI.PreRecWt.simple$Year < 2009, "Area"] <- "SI"

SPA1B.SI.PreRecWt.simple$cv <- sqrt(SPA1B.SI.PreRecWt.simple$var.y)/SPA1B.SI.PreRecWt.simple$Mean.wt
SPA1B.SI.PreRecWt.simple$kg.tow <- SPA1B.SI.PreRecWt.simple$Mean.wt/1000
SPA1B.SI.PreRecWt.simple$Bmass <- (SPA1B.SI.PreRecWt.simple$kg*SPA1B.SI.PreRecWt.simple$NH)/1000


SPA1B.SI.Weight <- SPA1B.SI.PreRecWt.simple

####
# ----- 7. Scots Bay (simple mean for whole area) ----
####

############ Pre-Recruit (< 65mm)
#use simple mean
years <- 2005:surveyyear
X <- length(years)

SPA1B.SB.PreRecWt.simple <- data.frame(Year = years, Mean.wt = rep(NA,X), var.y = rep(NA,X), method = rep("simple",X), NH = rep(19415.98,X), Area = rep("SB",X), Age = rep("Pre-Recruit", X))
for (i in 1:length(SPA1B.SB.PreRecWt.simple$Year)) {
  temp.data <- BFliveweight[BFliveweight$YEAR == 2004 + i,]
	SPA1B.SB.PreRecWt.simple[i,2] <- mean(apply(temp.data[temp.data$STRATA_ID == 51 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
	SPA1B.SB.PreRecWt.simple[i,3] <-  var(apply(temp.data[temp.data$STRATA_ID == 51 & temp.data$TOW_TYPE_ID == 1, 13:25],1,sum))
}
SPA1B.SB.PreRecWt.simple

#assume 2001:2004 was the same as Outer Bay 28D
SPA1B.SB.PreRecWt.simple <- rbind(SPA1B.Out.PreRecWt.simple[c(5:8), c(1:7)], SPA1B.SB.PreRecWt.simple)
#assume 1997:2000 was the same as MBN
SPA1B.SB.PreRecWt.simple <- rbind(SPA1B.MBN.PreRecWt[SPA1B.MBN.PreRecWt$Year < 2001, c(1:7)], SPA1B.SB.PreRecWt.simple)
SPA1B.SB.PreRecWt.simple[SPA1B.SI.PreRecWt.simple$Year < 2005, "NH"] <- 19415.98
SPA1B.SB.PreRecWt.simple[SPA1B.SI.PreRecWt.simple$Year < 2009, "Area"] <- "SB"

#interpolate missing year 2020
approx(SPA1B.SB.PreRecWt.simple$Year, SPA1B.SB.PreRecWt.simple$Mean.wt, xout = 2020)# 39.06518
SPA1B.SB.PreRecWt.simple[SPA1B.SB.PreRecWt.simple$Year == 2020,c("Mean.wt","var.y")] <- c(39.06518,5888.65982)

SPA1B.SB.PreRecWt.simple$cv <- sqrt(SPA1B.SB.PreRecWt.simple$var.y)/SPA1B.SB.PreRecWt.simple$Mean.wt
SPA1B.SB.PreRecWt.simple$kg.tow <- SPA1B.SB.PreRecWt.simple$Mean.wt/1000
SPA1B.SB.PreRecWt.simple$Bmass <- (SPA1B.SB.PreRecWt.simple$kg.tow*SPA1B.SB.PreRecWt.simple$NH)/1000


SPA1B.SB.Weight <- SPA1B.SB.PreRecWt.simple

####
#  ---- Make Weight dataframe for SPA 1B ----
####

SPA1B.Weight <- rbind(SPA1B.CS.Weight, SPA1B.MBN.Weight, SPA1B.28C.Weight, 
                      SPA1B.Out.Weight, SPA1B.AH.Weight, SPA1B.SI.Weight, 
                      SPA1B.SB.Weight)

write.csv(SPA1B.Weight, paste0(path.directory, assessmentyear, "/Assessment/Data/SurveyIndices/SPA",area,"/SPA1B.Index.Weight.",surveyyear,".csv"))


####
### ---- Plot Numbers and weight per tow ----
###                   


###
### ----  Plot mean number per tow by strata group ----
###

# DO NOT PLOT 2020 data point since no survey data that year!!! 

#...Number per tow... 
data <- SPA1B.Numbers
data$Size <- data$Age
data$Mean.nums[data$Year==2020] <- NA 

#name strata for display  "CS"  "MBN" "28C" "Out" "AH"  "SI"  "SB" 
data$strata.name <- NA 
data$strata.name[data$Area=="CS"] <- "Cape Spencer"
data$strata.name[data$Area=="MBN"] <- "Mid Bay North"
data$strata.name[data$Area=="28C"] <- "Upper Bay (28C)"
data$strata.name[data$Area=="Out"] <- "28D Outer"
data$strata.name[data$Area=="AH"] <- "Advocate Harbour"
data$strata.name[data$Area=="SI"] <- "Spencer's Island"
data$strata.name[data$Area=="SB"] <- "Scots Bay"
  
#restrict ts to those year only with data (don't show interpolated data) 
#CS - full TS 
#MBN - full TS 
#28C (2001+)
data$Mean.nums[data$Year < 2001 & data$Area=="28C"] <- NA
#Outer (2001+)
data$Mean.nums[data$Year < 2001 & data$Area=="Out"] <- NA
#AH (2001+)
data$Mean.nums[data$Year < 2001 & data$Area=="AH"] <- NA
#SI (2005+)
data$Mean.nums[data$Year < 2005 & data$Area=="SI"] <- NA
#SB (2005+)
data$Mean.nums[data$Year < 2005 & data$Area=="SB"] <- NA

num.per.tow.full.ts <- ggplot(data = data, aes(x=Year, y=Mean.nums, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + facet_wrap(~strata.name,  ncol=1) + 
  theme_bw() + ylab("Survey mean no./tow") + xlab("Year") + 
  theme(legend.position = c(0.05, 0.95)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
num.per.tow.full.ts

png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA1B_Pre-Recruit_NumberPerTow_byStrata.png"), type="cairo", width=35, height=25, units = "cm", res=300)
num.per.tow.full.ts
dev.off()


#...weight per tow... 
data.kg <- SPA1B.Weight
data.kg$Size <- data.kg$Age
data.kg$kg.tow[data.kg$Year==2020] <- NA 

#name strata for display  "CS"  "MBN" "28C" "Out" "AH"  "SI"  "SB" 
data.kg$strata.name <- NA 
data.kg$strata.name[data.kg$Area=="CS"] <- "Cape Spencer"
data.kg$strata.name[data.kg$Area=="MBN"] <- "Mid Bay North"
data.kg$strata.name[data.kg$Area=="28C"] <- "Upper Bay (28C)"
data.kg$strata.name[data.kg$Area=="Out"] <- "28D Outer"
data.kg$strata.name[data.kg$Area=="AH"] <- "Advocate Harbour"
data.kg$strata.name[data.kg$Area=="SI"] <- "Spencer's Island"
data.kg$strata.name[data.kg$Area=="SB"] <- "Scots Bay"

#restrict ts to those year only with data (don't show interpolated data) 
#CS - full TS 
#MBN - full TS 
#28C (2001+)
data.kg$kg.tow[data.kg$Year < 2001 & data.kg$Area=="28C"] <- NA
#Outer (2001+)
data.kg$kg.tow[data.kg$Year < 2001 & data.kg$Area=="Out"] <- NA
#AH (2001+)
data.kg$kg.tow[data.kg$Year < 2001 & data.kg$Area=="AH"] <- NA
#SI (2005+)
data.kg$kg.tow[data.kg$Year < 2005 & data.kg$Area=="SI"] <- NA
#SB (2005+)
data.kg$kg.tow[data.kg$Year < 2005 & data.kg$Area=="SB"] <- NA


wt.per.tow.full.ts <- ggplot(data = data.kg, aes(x=Year, y= kg.tow, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + facet_wrap(~strata.name, ncol=1) + 
  theme_bw() + ylab("Mean kg/tow") + xlab("Year") + 
  theme(legend.position = c(0.05, 0.95)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
wt.per.tow.full.ts

png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA1B_Pre-Recruit_WeightPerTow_byStrata.png"), type="cairo", width=35, height=25, units = "cm", res=300)
wt.per.tow.full.ts
dev.off()

###
## Survey biomass by strata 2 panel 
### 


biomass.by.strata.prerec <- ggplot(data = data.kg %>% filter(Size=="Pre-Recruit"), aes(x=Year, y= Bmass, col=strata.name, pch=strata.name)) + 
  geom_point() + 
  geom_line(aes(linetype = strata.name))  + 
  theme_bw() + ylab("Survey biomass (mt)") + xlab("Year") + 
  theme(legend.position = c(0.1, 0.75)) #+ 
#scale_linetype_manual(values=c("solid", "dotted"))+
#scale_color_manual( values=c('black','red'))
biomass.by.strata.prerec

png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA1B_Pre-Recruit_SurveyBiomass_byStrata",surveyyear,".png"), type="cairo", width=35, height=25, units = "cm", res=300)
biomass.by.strata.prerec
dev.off()


###
## Survey numbers by strata 2 panel 
### 

numbers.by.strata.prerec <- ggplot(data = data %>% filter(Size=="Pre-Recruit"), aes(x=Year, y= Mean.nums, col=strata.name, pch=strata.name)) + 
  geom_point() + 
  geom_line(aes(linetype = strata.name))  + 
  theme_bw() + ylab("Survey Numbers per tow") + xlab("Year") + 
  theme(legend.position = c(0.1, 0.75)) #+ 
#scale_linetype_manual(values=c("solid", "dotted"))+
#scale_color_manual( values=c('black','red'))
numbers.by.strata.prerec


png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA1B_Pre-Recruit_SurveyNumbers_byStrata",surveyyear,".png"), type="cairo", width=35, height=25, units = "cm", res=300)
numbers.by.strata.prerec
dev.off()




