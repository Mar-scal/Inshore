###.............................###
### Survey No/tow & Weight/tow  ###
###    SPA 6 INSIDE VMS STRATA  ###
###                             ###
###    Revamped July 2021      ###
###     J.Sameoto              ###
###.............................###

#NOTES:
#2005 data in BF cruise data
#6A - SPR design started in 6A officially in 2007 (CSAS Res Doc: 2008/002)
# Tows from 2006 SPA 6B SPR design were reassigned to 'new' strata areas including 6A during the 2008 SCALLSUR restratification and cleanup. Some are now in 6A but are not used for the mean estimates.

library(tidyverse)
library(ROracle)
library(lubridate)
library(PBSmapping)
library(spr)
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

# polygons to for assigning new strata to data
inVMS <- read.csv("Y:/Inshore/Assessment/BoF/2015/SPA6/Survey/SPA6_VMS_IN_R_final_MOD.csv")
#inVMS <- read.csv("Y:/Inshore/BoF/2015/SPA6/Survey/SPA6_VMS_IN_R_final_MOD.csv")
outvms <- read.csv("Y:/Inshore/Assessment/BoF/2015/SPA6/Survey/SPA6_VMS_OUT_R_final_MOD.csv")
#outvms <- read.csv("Y:/Inshore/BoF/2015/SPA6/Survey/SPA6_VMS_OUT_R_final_MOD.csv")

# Define: 
#uid <- un.sameotoj
#pwd <- pw.sameotoj
uid <- keyring::key_list("Oracle")[1,2]
pwd <- keyring::key_get("Oracle", uid)

surveyyear <- 2026  #This is the last survey year 
assessmentyear <- 2026 #year in which you are conducting the survey 
area <- "6"  #SPA assessing recall SPA 1A, 1B, and 4 are grouped; options: "1A1B4and5", "3", "6" 
path.directory <- "Y:/Inshore/Assessment/BoF/"
#path.directory <- "Y:/Inshore/BoF/"

# ROracle; note this can take ~ 10 sec or so, don't panic
chan <- dbConnect(dbDriver("Oracle"), username = uid, password = pwd,'ptran')

### Livefreq data ###
#SQL query 2
quer2 <- "SELECT * 			                
FROM scallsur.scliveres s			
LEFT JOIN                         
(SELECT tow_date, cruise, tow_no     		
FROM SCALLSUR.sctows) t             
on (s.cruise = t.cruise and s.tow_no = t.tow_no)
where strata_id in (30, 31, 32)"

livefreq <- dbGetQuery(chan, quer2)

livefreq <- livefreq[,1:51]
livefreq$YEAR <- year(livefreq$TOW_DATE) 
livefreq$lat <- convert.dd.dddd(livefreq$START_LAT)
livefreq$lon <- convert.dd.dddd(livefreq$START_LONG)
livefreq.all <- livefreq

livefreq.all$lat <- convert.dd.dddd(livefreq.all$START_LAT)
livefreq.all$lon <- convert.dd.dddd(livefreq.all$START_LONG)
livefreq.all$ID <- 1:nrow(livefreq.all)

#identify tows "inside" the VMS strata and call them "IN"
livefreq.all$VMSSTRATA <- ""
events <- subset(livefreq.all,STRATA_ID%in%30:32,c("ID","lon","lat"))
names(events) <- c("EID","X","Y")
livefreq.all$VMSSTRATA[livefreq.all$ID%in%findPolys(events,inVMS)$EID] <- "IN"
livefreq.all$VMSSTRATA[livefreq.all$ID%in%findPolys(events,outvms)$EID] <- "OUT"
livefreq <- livefreq.all
livefreq$CruiseID <- paste0(livefreq$CRUISE,"." ,livefreq$TOW_NO)

#Clean up VMSSTRATA for GM2017
livefreq$VMSSTRATA[livefreq$TOW_NO==86&livefreq$CRUISE=='GM2017'] <- "OUT"
livefreq$VMSSTRATA[livefreq$TOW_NO==23&livefreq$CRUISE=='GM2017'] <- "OUT"
livefreq$VMSSTRATA[livefreq$TOW_NO==104&livefreq$CRUISE=='GM2017'] <- "OUT"
livefreq$VMSSTRATA[livefreq$TOW_NO==120&livefreq$CRUISE=='GM2017'] <- "OUT"

### Get Cross Reference Data ### 
#Set SQL 
quer1 <- "SELECT * FROM scallsur.screpeatedtows"

# Select data from database; execute query with ROracle
crossref <- dbGetQuery(chan, quer1)

# Clean crossref table - remove all cross ref tows where tow type ID in year t-1 was 3
	type3tows <- merge(crossref[,c('CRUISE_REF','TOW_NO_REF')], livefreq[,c('CRUISE','TOW_NO','TOW_TYPE_ID','VMSSTRATA')], by.x=c('CRUISE_REF','TOW_NO_REF'), by.y=c('CRUISE','TOW_NO'))
	type3tows <- type3tows[type3tows$TOW_TYPE_ID==3,]
	type3tows$ID <- paste(type3tows$CRUISE_REF, type3tows$TOW_NO_REF, sep='.')
	crossref$ID <- paste(crossref$CRUISE_REF, crossref$TOW_NO_REF, sep='.')
	crossref <- crossref[!crossref$ID %in% type3tows$ID,]

	
#merge STRATA_ID from livefreq to the crosssref files based on parent/reference tow
	livefreq$ID <- paste(livefreq$CRUISE, livefreq$TOW_NO, sep=".")
	crossref <-merge (crossref, subset(livefreq, select=c("VMSSTRATA", "ID")), by=c("ID"), all=FALSE)
	livefreq <- livefreq[livefreq$TOW_TYPE_I==1|livefreq$TOW_TYPE_I==5,] #limit tows to tow type 1 and 5. Requires that tow type 3 repeated tows be removed from crossref table (see above)

# Change name of VMSSTRATA to VMSAREA in crossref and livefreq  - so will match code from previous year
#	names(livefreq)[56] <- 'VMSAREA' #check column numbers!
#	names(crossref)[7] <- 'VMSAREA'
	names(livefreq)[names(livefreq)=="VMSSTRATA"] <- "VMSAREA"
	names(crossref)[names(crossref)=="VMSSTRATA"] <- "VMSAREA"
	
### Get meat weight data ### 
# read in meat weight data; this is output from the meat weight/shell height modelling
#code for reading in multiple csvs at once and combining into one dataframe from D.Keith
	#Year <- c(seq(1997,2003),seq(2005,2019))
	Year <- c(seq(1997,2003),seq(2005,2019),seq(2021,surveyyear))
	num.years <- length(Year)
	
	GMliveweight <- NULL
	for(i in 1:num.years)
	{
	  # Make a list with each years data in it, extract it as needed later
	  temp <- read.csv(paste0(path.directory,assessmentyear,"/Assessment/Data/SurveyIndices/SPA6/GMliveweight",Year[i],".csv",sep="") ,header=T)
	  GMliveweight <- rbind( GMliveweight,temp)
	}
	
	spa6shw.dat <- GMliveweight
	spa6shw.dat[,13:52] <-  spa6shw.dat[,13:52]/1000 #CHECK - convert tow size bins from grams to kg #SHOULD CHANGE THIS TO GREP 
	spa6shw.dat$lat <- convert.dd.dddd(spa6shw.dat$START_LAT)
	spa6shw.dat$lon <- convert.dd.dddd(spa6shw.dat$START_LONG)
	spa6shw.dat$ID <- 1:nrow(spa6shw.dat)
	
	#assign new strata based on VMS
	spa6shw.dat$VMSSTRATA <- ""
	
	events=subset(spa6shw.dat,STRATA_ID%in%30:32,c("ID","lon","lat"))
	names(events)<-c("EID","X","Y")
	spa6shw.dat$VMSSTRATA[spa6shw.dat$ID%in%findPolys(events,inVMS)$EID]<-"IN"
	spa6shw.dat$VMSSTRATA[spa6shw.dat$ID%in%findPolys(events,outvms)$EID]<-"OUT"
	
	spa6shw.dat <- spa6shw.dat[spa6shw.dat$TOW_TYPE_I==1|spa6shw.dat$TOW_TYPE_I==5,] #limit tows to tow type 1 and 5. Requires that tow type 3 repeated tows be removed from crossref table (see above)
	
	spa6shw.dat <- select(spa6shw.dat, !c("X","ID"))
	
	# Change name of VMSSTRATA to VMSAREA in crossref and livefreq  - so will match code from previous year
#	spa6shw.dat <- rename(spa6shw.dat, VMSAREA = VMSSTRATA)
	names(spa6shw.dat)[names(spa6shw.dat)=="VMSSTRATA"] <- "VMSAREA"
	
	
	###
	# ---- correct data-sets for errors ----
	###
	#some repearted tows will not be assigned to the same strata as the "parent" tow due to where the START LAT and LONG are
	#repeated tows should be corrected to match parent tow
	#some experimental tows were used as parent tows for repeats, these should be removed
	
	## Crossreference errors
	crossref$VMSAREA[crossref$TOW_NO==55 & crossref$CRUISE=='GM2013'] <- "IN"	
	crossref$VMSAREA[crossref$TOW_NO==20 & crossref$CRUISE == "GM2015"] <- "IN"
	crossref$VMSAREA[crossref$TOW_NO==56 & crossref$CRUISE == "GM2017"] <- "OUT"
	crossref$VMSAREA[crossref$TOW_NO==95 & crossref$CRUISE == "GM2017"] <- "IN"
	crossref$VMSAREA[crossref$TOW_NO==40 & crossref$CRUISE == "GM2018"] <- "OUT"
	crossref$VMSAREA[crossref$TOW_NO==95 & crossref$CRUISE == "GM2019"] <- "OUT"
	
	
	## LiveFreq errors 
	#1. Tow 32 in 2011 (73 in 2010) not assinged to IN
	#   Tow 70 in 2011 (90 in 2010) not assinged to IN
	livefreq$VMSAREA[livefreq$TOW_NO==32 & livefreq$CRUISE == "GM2011"] <- "IN"
	livefreq$VMSAREA[livefreq$TOW_NO==70 & livefreq$CRUISE == "GM2011"] <-"IN"
	
	#2. In 2012 tow 9, 27, 111 not assinged to IN
	livefreq$VMSAREA[livefreq$TOW_NO==9 & livefreq$CRUISE == "GM2012"] <- "IN"
	livefreq$VMSAREA[livefreq$TOW_NO==27 & livefreq$CRUISE == "GM2012"] <-"IN"
	livefreq$VMSAREA[livefreq$TOW_NO==111 & livefreq$CRUISE == "GM2012"] <-"IN"
	
	#3. In 2013 tow 9, 27, 111 not assinged to IN
	livefreq$VMSAREA[livefreq$TOW_NO==55 & livefreq$CRUISE == "GM2013"] <- "IN"
	livefreq$VMSAREA[livefreq$TOW_NO==109 & livefreq$CRUISE == "GM2013"] <-"IN"
	livefreq$VMSAREA[livefreq$TOW_NO==116 & livefreq$CRUISE == "GM2013"] <-"IN"
	
	#4. In 2014 tow 9, 27, 111 not assinged to IN
	livefreq$VMSAREA[livefreq$TOW_NO==31 & livefreq$CRUISE == "GM2014"] <- "IN"
	livefreq$VMSAREA[livefreq$TOW_NO==42 & livefreq$CRUISE == "GM2014"] <-"OUT"
	
	#5. In 2015 tow 20 not assigned to IN ( 2015 tow 20 links to 2014 tow 31 which links to a 2013 tow )
	livefreq$VMSAREA[livefreq$TOW_NO==20 & livefreq$CRUISE == "GM2015"] <-"IN"
	livefreq$VMSAREA[livefreq$TOW_NO==25 & livefreq$CRUISE == "GM2015"] <-"OUT"
	
	#6. In 2016 tow 15,75,92 not assinged to OUT
	livefreq$VMSAREA[livefreq$TOW_NO==15 & livefreq$CRUISE == "GM2016"] <-"OUT"
	livefreq$VMSAREA[livefreq$TOW_NO==75 & livefreq$CRUISE == "GM2016"] <-"OUT"
	livefreq$VMSAREA[livefreq$TOW_NO==92 & livefreq$CRUISE == "GM2016"] <-"OUT"
	
	#7. In 2017 tow 15 (is a repeat of GM2016 tow 15) assigned to OUT
	livefreq$VMSAREA[livefreq$TOW_NO==56 & livefreq$CRUISE == "GM2017"] <-"OUT"
	#8 In 2017, tow 95 needs to be IN
	livefreq$VMSAREA[livefreq$TOW_NO==95 & livefreq$CRUISE == "GM2017"] <- "IN"

	#Clean up VMSSTRATA for GM2017
	livefreq$VMSAREA[livefreq$TOW_NO==86 & livefreq$CRUISE == "GM2017"] <- "OUT"
	livefreq$VMSAREA[livefreq$TOW_NO==23 & livefreq$CRUISE == "GM2017"] <- "OUT"
	livefreq$VMSAREA[livefreq$TOW_NO==104 & livefreq$CRUISE == "GM2017"] <- "OUT"
	livefreq$VMSAREA[livefreq$TOW_NO==120 & livefreq$CRUISE == "GM2017"] <- "OUT"
	
	#8. In 2018 tow 40 (is a repeat of GM2017 tow 56) assigned to IN but needs to be OUT - a repeated repeat
	livefreq$VMSAREA[livefreq$TOW_NO==40 & livefreq$CRUISE == "GM2018"] <-"OUT"
	
	#9. In 2019 tow 95 assogmed to IN but needs to be OUT 
	livefreq$VMSAREA[livefreq$TOW_NO==95 & livefreq$CRUISE == "GM2019"] <-"OUT"
	
	
	## Weightfreq errors 
	#1. Tow 32 in 2011 (73 in 2010) not assinged to IN
	#   Tow 70 in 2011 (90 in 2010) not assinged to IN
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==32 & spa6shw.dat$CRUISE == "GM2011"] <- "IN"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==70 & spa6shw.dat$CRUISE == "GM2011"] <-"IN"
	
	#2. In 2012 tow 9, 27, 111 not assinged to IN
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==9 & spa6shw.dat$CRUISE == "GM2012"] <- "IN"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==27 & spa6shw.dat$CRUISE == "GM2012"] <-"IN"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==111 & spa6shw.dat$CRUISE == "GM2012"] <-"IN"
	
	#3. In 2013 tow 9, 27, 111 not assinged to IN
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==55 & spa6shw.dat$CRUISE == "GM2013"] <- "IN"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==109 & spa6shw.dat$CRUISE == "GM2013"] <-"IN"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==116 & spa6shw.dat$CRUISE == "GM2013"] <-"IN"
	
	#4. In 2014 tow 9, 27, 111 not assinged to IN
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==31 & spa6shw.dat$CRUISE == "GM2014"] <- "IN"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==42 & spa6shw.dat$CRUISE == "GM2014"] <-"OUT"
	
	#5. In 2015 tow 20 not assigned to IN ( 2015 tow 20 links to 2014 tow 31 which links to a 2013 tow )
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==20 & spa6shw.dat$CRUISE == "GM2015"] <-"IN"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==25 & spa6shw.dat$CRUISE == "GM2015"] <-"OUT"
	
	#6. In 2016 tow 15,75,92 not assinged to OUT
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==15 & spa6shw.dat$CRUISE == "GM2016"] <-"OUT"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==75 & spa6shw.dat$CRUISE == "GM2016"] <-"OUT"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==92 & spa6shw.dat$CRUISE == "GM2016"] <-"OUT"
	
	#7. In 2017 tow 15 (is a repeat of GM2016 tow 15) assigned to OUT
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==56 & spa6shw.dat$CRUISE == "GM2017"] <-"OUT"
	#8 In 2017, tow 95 needs to be IN
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==95 & spa6shw.dat$CRUISE == "GM2017"] <- "IN"
	
	#Clean up VMSSTRATA for GM2017
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==86 & spa6shw.dat$CRUISE == "GM2017"] <- "OUT"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==23 & spa6shw.dat$CRUISE == "GM2017"] <- "OUT"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==104 & spa6shw.dat$CRUISE == "GM2017"] <- "OUT"
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==120 & spa6shw.dat$CRUISE == "GM2017"] <- "OUT"
	
	#8. In 2018 tow 40 (is a repeat of GM2017 tow 56) assigned to IN but needs to be OUT - a repeated repeat
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==40 & spa6shw.dat$CRUISE == "GM2018"] <-"OUT"
	
	#9. In 2019 tow 95 assogmed to IN but needs to be OUT 
	spa6shw.dat$VMSAREA[spa6shw.dat$TOW_NO==95 & spa6shw.dat$CRUISE == "GM2019"] <-"OUT"

	#Check 
	table(livefreq$VMSAREA)
	table(spa6shw.dat$VMSAREA)
	#determine mismatched strataIDs - pull paired tows from crossref.GM.2019 and compare STRATAID
	#crossref.GM.2019#review matching stations for mis-matched strata id 
	
	
	#determine mismatched strataIDs - pull paired tows from crossref.GM.2019 and compare STRATAID
	#crossref.GM.2019#review matching stations for mis-matched strata id 
	
	#df <- NA
	#for (i in 1:dim(crossref.GM.2011)[1]){
	#tow.no <- crossref.GM.2011$TOW_NO[i]
	#tow.no.ref <- crossref.GM.2011$TOW_NO_REF[i]
	#df[i] <- crossref.GM.2011$VMSAREA[crossref.GM.2011$TOW_NO==tow.no] == GMlivefreq2010$VMSAREA[GMlivefreq2010$TOW_NO==tow.no.ref]
	#}
	
	#which(df=='FALSE')
	#crossref.GM.2019[17,]
	#crossref.GM.2019$TOW_NO[17]
	#which(GMlivefreq2019$TOW_NO==95) #Use to determine which row number to call 
	
	
## ---- Subset data for individual years for SPR command (ONLY TOW_TYPE==1 AND  ONLY TOW_TYPE==5) ----
	tows <- c(1,5)
#livefreq 
	year <- c(seq(2005,2019),seq(2021,surveyyear)) 
	for(i in unique(year)){
	  sub <- subset(livefreq, YEAR==i & TOW_TYPE_ID%in%tows)
	  assign(paste0("GMlivefreq", i), sub)
	}
	#create object for pre2005
	sub <- subset(livefreq, YEAR<2005 & TOW_TYPE_ID%in%tows)
	assign("GMlivefreqpre2005", sub)
	
	
#liveweight 
	year <- c(seq(2005,2019),seq(2021,surveyyear)) 
	for(i in unique(year)){
	  sub <- subset(spa6shw.dat, YEAR==i & TOW_TYPE_ID%in%tows)
	  assign(paste0("spa6shw", i), sub)
	}
	
#Crossref 
	year <- c(seq(2006,2019),seq(2021,surveyyear)) 
	for(i in unique(year)){
	  sub <- subset(crossref, CRUISE==paste0("GM",i))
	  assign(paste0("crossref.GM.", i), sub)
	}
	
	
#Note: checking for mismatches between parent and child tows for repeats in a pain in the a$$... 	

	### ---- INSIDE VMS STRATA ----
	### ---- Survey index - NUMBERS ---- 
	#PS <-    #precrecruit size that grows to recuit size in 1 year (50-64.9mm)
	
	###---- SPA 6  IN VMS Pre-Recruit size (<65mm) ----
	STRATA.ID <- "IN"
	
	#simple means
	years <- 1997:surveyyear
	X <- length(years)
	SPA6.PreRecruit.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(51945, X), Area=rep("InsideVMS", X), Age=rep("Pre-Recruit", X))
	for(i in 1:length(SPA6.PreRecruit.simple$Year)){
	  temp.data <- livefreq[livefreq$YEAR==1996+i,]
	  SPA6.PreRecruit.simple[i,2]<- mean(apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,13:25],1,sum))
	  SPA6.PreRecruit.simple[i,3]<- var(apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,13:25],1,sum))
	}
	SPA6.PreRecruit.simple
	
	#Interpolate missing years:
	approx(SPA6.PreRecruit.simple$Year, SPA6.PreRecruit.simple$Mean.nums, xout=2004) #  39.75374
	SPA6.PreRecruit.simple[SPA6.PreRecruit.simple$Year==2004,c("Mean.nums","var.y")] <- c(39.75374, 11898.7) #assume var from 2003
	
	#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
	approx(SPA6.PreRecruit.simple$Year, SPA6.PreRecruit.simple$Mean.nums, xout=2020) # 8.827594
	SPA6.PreRecruit.simple[SPA6.PreRecruit.simple$Year==2020,c("Mean.nums","var.y")] <- c(8.827594, 372.7521) #assume var from 2019
	
	#calculate CV and Pop. estimate
	SPA6.PreRecruit.simple$sd <- sqrt(SPA6.PreRecruit.simple$var.y)
	SPA6.PreRecruit.simple$Pop <- SPA6.PreRecruit.simple$Mean.nums*SPA6.PreRecruit.simple$NH
	
	SPA6.PreRecruit.IN.Numbers <- SPA6.PreRecruit.simple
	
	### ---- Survey Index WEIGHTS - wt/tow CFh ----
	
	
	### ---- Weight per tow Pre-recruit size (<65mm) ----
	# Pre-Recruits (<65);
	
	STRATA.ID <- "IN"
	
	# Get simple mean of all years - weights per tow
	years <- 1997:surveyyear
	X <- length(years)
	SPA6.cfPreRecruit.simple <- data.frame(Year=years, Mean.wt=rep(NA,X),var.y=rep(NA,X), method=rep("simple",X), NH=rep(146217.6603, X), Area=rep("InsideVMS", X), Age=rep("Pre-Recruit", X))
	for(i in 1:length(SPA6.cfPreRecruit.simple$Year)){
	  temp.data <- spa6shw.dat[spa6shw.dat$YEAR==1996+i,]
	  SPA6.cfPreRecruit.simple[i,2] <- mean (apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,11:23],1,sum))
	  SPA6.cfPreRecruit.simple[i,3] <- var(apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,11:23],1,sum))
	}
	
	SPA6.cfPreRecruit.simple
	
	#interpolate 2004 
	approx(SPA6.cfPreRecruit.simple$Year, SPA6.cfPreRecruit.simple$Mean.wt, xout=2004) # 0.3482224
	SPA6.cfPreRecruit.simple[SPA6.cfPreRecruit.simple$Year==2004,c("Mean.wt",  "var.y")] <- c(0.3482224, 0.04336906) #assume var from 2003
	
	#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
	approx(SPA6.cfPreRecruit.simple$Year, SPA6.cfRecruit.simple$Mean.wt, xout=2020) #  0.005949293
	SPA6.cfPreRecruit.simple[SPA6.cfRecruit.simple$Year==2020,c("Mean.wt",  "var.y")] <- c(0.005949293, 0.0001217785) #assume var from 2019
	
	
	SPA6.cfPreRecruit.simple
	
	SPA6.IN.PreRec <- SPA6.cfPreRecruit.simple
	SPA6.IN.PreRec$cv <- sqrt(SPA6.IN.PreRec$var.y)/SPA6.IN.PreRec$Mean.wt
	SPA6.IN.PreRec$kg.tow <- SPA6.IN.PreRec$Mean.wt/1000
	SPA6.IN.PreRec$Bmass <- (SPA6.IN.PreRec$kg.tow*SPA6.IN.PreRec$NH)/1000
	
	SPA6.IN.PreRec
	
	
	# ---- Calculate CV for Pre-Recruit Biomass Index ----
	# #    Note 'CV' is actually relative error (SE/mean)
	
	biomass.n <- spa6shw.dat %>% filter(VMSAREA==STRATA.ID) %>% group_by(Year = YEAR) %>%  summarise(ntows = n())
	biomass.n <- as.data.frame(biomass.n)
	#for 2020 when no survey, assume same number of tows as in 2019 
	biomass.n <- rbind(biomass.n, data.frame(Year=as.numeric(2020), ntows=74))
	biomass.n <- arrange(biomass.n, Year) #reorder 
	biomass.n
	
	
	#merge ntows to estimates so can calculate CVs for simple estimators
	SPA6.PreRecruit.IN.Numbers <- merge(SPA6.PreRecruit.IN.Numbers, biomass.n, by=c('Year'), all.x=TRUE)
	SPA6.IN.PreRec  <- merge(SPA6.IN.PreRec , biomass.n, by=c('Year'), all.x=TRUE)
	
	#Pre-recruit Numbers
	SPA6.PreRecruit.IN.Numbers$PRcv[SPA6.PreRecruit.IN.Numbers$method=='simple'] <- (sqrt(SPA6.PreRecruit.IN.Numbers$var.y[SPA6.PreRecruit.IN.Numbers$method=='simple'])/sqrt(SPA6.PreRecruit.IN.Numbers$ntows[SPA6.PreRecruit.IN.Numbers$method=='simple']))/SPA6.PreRecruit.IN.Numbers$Mean.nums[SPA6.PreRecruit.IN.Numbers$method=='simple']   #calculate CV for simple estimates
	
	#Pre-recruit Biomass
	SPA6.IN.PreRec$PRcv[SPA6.IN.PreRec$method=='simple'] <- (sqrt(SPA6.IN.PreRec$var.y[SPA6.IN.PreRec$method=='simple'])/sqrt(SPA6.IN.PreRec$ntows[SPA6.IN.PreRec$method=='simple']))/SPA6.IN.PreRec$Mean.wt[SPA6.IN.PreRec$method=='simple']   #calculate CV for simple estimatesect for spr estimates - assign to Rcv
	
	
	## ---- Population N ----
	##Bump Numbers per tow to Population total (N) in modelled (IN) area of SPA 6 
	#NOTE: in Inside VMS area of SPA 6, area is 623.94 sq km, standard tow is 0.0042672 sq km; therefore towable units = 146217.6603
	SPA6.PreRecruit.IN.Numbers$Age <- "Pre-Recruit"
	SPA6.PreRecruit.IN.Numbers$Pop <- (SPA6.PreRecruit.IN.Numbers$Mean.nums*146217.6603)
	
	SPA6.PreRecruit.IN.forexport <- SPA6.PreRecruit.IN.Numbers %>% select(Year,Mean.nums, var.y, method, Age, Area, ntows, cv = PRcv, Pop)
	
	SPA6.Numbers.IN <- SPA6.PreRecruit.IN.forexport
	
	write.csv(SPA6.Numbers.IN, paste0(path.directory, assessmentyear,"/Assessment/Data/SurveyIndices/SPA",area,"/SPA6.Pre-Recruit.Index.Numbers.IN.",surveyyear,".csv"))
	
	
	#---- Population Biomass (I and IR) ---- 
	#Bump weight per tow to biomass total in modelled (IN) area of SPA 6 
	#NOTE: in Inside VMS area of SPA 6, area is 623.94 sq km, standard tow is 0.0042672 sq km; therefore towable units = 146217.6603
	SPA6.IN.PreRec$Bmass <- (SPA6.IN.PreRec$Mean.wt*146217.6603)/1000
	
	SPA6.IN.PreRec.forexport <- SPA6.IN.PreRec %>% select(Year,Mean.wt, var.y, method, Age, Area, ntows, cv = PRcv, Bmass)
	
	SPA6.weights.IN <- SPA6.IN.PreRec.forexport
	
	write.csv(SPA6.weights.IN,paste0(path.directory, assessmentyear,"/Assessment/Data/SurveyIndices/SPA",area,"/SPA6.Pre-Recruit.Index.Weight.IN.",surveyyear,".csv"))	
	
	
	###
	### ----  Plots ----
	###
	
	data.number <- SPA6.Numbers.IN
	data.number$Size <- data.number$Age
	data.number$Mean.nums[data.number$Year==2020] <- NA
	
	data.weight <- SPA6.weights.IN
	data.weight$Size <- data.weight$Age
	data.weight$Mean.wt[data.weight$Year==2020] <- NA
	
	
	number.per.tow <- ggplot(data = data.number, aes(x=Year, y=Mean.nums, col=Size, pch=Size)) + 
	  geom_point() + 
	  geom_line(aes(linetype = Size)) + 
	  theme_bw() + ylab("Survey mean no./tow") + xlab("Year") + 
	  theme(legend.position = c(0.1, 0.9)) + 
	  scale_linetype_manual(values=c("solid", "dotted"))+
	  scale_color_manual( values=c('black','red'))
	number.per.tow
	
	weight.per.tow <- ggplot(data = data.weight, aes(x=Year, y=Mean.wt , col=Size, pch=Size)) + 
	  geom_point() + 
	  geom_line(aes(linetype = Size)) + 
	  theme_bw() + ylab("Mean kg/tow") + xlab("Year") + 
	  theme(legend.position = c(0.1, 0.9)) + 
	  scale_linetype_manual(values=c("solid", "dotted"))+
	  scale_color_manual( values=c('black','red'))
	weight.per.tow
	
	png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA",area,"InVMS_Pre-Recruit_NumberWeightpertow",surveyyear,".png"),width=8,height=11,units = "in",res=920)
	plot_grid(number.per.tow, weight.per.tow, 
	          ncol = 1, nrow = 2)
	dev.off()
	
	

### ---- OUTSIDE VMS STRATA ----
### ---- Survey index - NUMBERS ---- 
#PS <-    #precrecruit size that grows to recuit size in 1 year (50-64.9mm)

STRATA.ID <- "OUT"

#simple means
years <- 1997:surveyyear
X <- length(years)
SPA6.PreRecruit.simple <- data.frame(Year=years, Mean.nums=rep(NA,X), var.y=rep(NA,X), method=rep("simple",X), NH=rep(51945, X), Area=rep("OutsideVMS", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA6.PreRecruit.simple$Year)){
	temp.data <- livefreq[livefreq$YEAR==1996+i,]
	SPA6.PreRecruit.simple[i,2]<- mean(apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,13:25],1,sum))
	SPA6.PreRecruit.simple[i,3]<- var(apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,13:25],1,sum))
}
SPA6.PreRecruit.simple

#Interpolate missing years:
approx(SPA6.PreRecruit.simple$Year, SPA6.PreRecruit.simple$Mean.nums, xout=2004) #  3.024
SPA6.PreRecruit.simple[SPA6.PreRecruit.simple$Year==2004,c("Mean.nums","var.y")] <- c(3.024, 29.44667) #assume var from 2003

approx(SPA6.PreRecruit.simple$Year, SPA6.PreRecruit.simple$Mean.nums, xout=2005) #  3.948
SPA6.PreRecruit.simple[SPA6.PreRecruit.simple$Year==2005,c("Mean.nums","var.y")] <- c(3.948, 29.44667) #assume var from 2003

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA6.PreRecruit.simple$Year, SPA6.PreRecruit.simple$Mean.nums, xout=2020) # 9.268548
SPA6.PreRecruit.simple[SPA6.PreRecruit.simple$Year==2020,c("Mean.nums","var.y")] <- c(9.268548, 728.9019) #assume var from 2019

#calculate CV and Pop. estimate
SPA6.PreRecruit.simple$sd <- sqrt(SPA6.PreRecruit.simple$var.y)
SPA6.PreRecruit.simple$Pop <- SPA6.PreRecruit.simple$Mean.nums*SPA6.PreRecruit.simple$NH

SPA6.Numbers.OUT <- SPA6.PreRecruit.simple
SPA6.Numbers.OUT

write.csv(SPA6.Numbers.OUT, paste0(path.directory, assessmentyear,"/Assessment/Data/SurveyIndices/SPA",area,"/SPA6.Pre-Recruit.Index.Numbers.OUT.",surveyyear,".csv"))


### ---- Survey Index WEIGHTS - wt/tow CFh ----


### ---- Weight per tow Pre-recruit size (<65mm) ----
# Pre-Recruits (<65);

STRATA.ID <- "OUT"

# Get simple mean of all years - weights per tow
years <- 1997:surveyyear
X <- length(years)
SPA6.cfPreRecruit.simple <- data.frame(Year=years, Mean.wt=rep(NA,X),var.y=rep(NA,X), method=rep("simple",X), NH=rep(146217.6603, X), Area=rep("OutsideVMS", X), Age=rep("Pre-Recruit", X))
for(i in 1:length(SPA6.cfPreRecruit.simple$Year)){
	temp.data <- spa6shw.dat[spa6shw.dat$YEAR==1996+i,]
	SPA6.cfPreRecruit.simple[i,2] <- mean (apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,11:23],1,sum))
	SPA6.cfPreRecruit.simple[i,3] <- var(apply(temp.data[temp.data$VMSAREA==STRATA.ID & temp.data$TOW_TYPE_ID==1 ,11:23],1,sum))
}

SPA6.cfPreRecruit.simple

#interpolate 2004 
approx(SPA6.cfPreRecruit.simple$Year, SPA6.cfPreRecruit.simple$Mean.wt, xout=2004) # 0.002293732
SPA6.cfPreRecruit.simple[SPA6.cfPreRecruit.simple$Year==2004,c("Mean.wt",  "var.y")] <- c(0.002293732, 4.181817e-06) #assume var from 2003

approx(SPA6.cfPreRecruit.simple$Year, SPA6.cfPreRecruit.simple$Mean.wt, xout=2005) # 0.003991155
SPA6.cfPreRecruit.simple[SPA6.cfPreRecruit.simple$Year==2005,c("Mean.wt",  "var.y")] <- c(0.003991155, 4.181817e-06) #assume var from 2003

#in 2020 had no survey to linear interpolation from SPR estimate (note very different result from simple estimate)
approx(SPA6.cfPreRecruit.simple$Year, SPA6.cfRecruit.simple$Mean.wt, xout=2020) #  0.005949293
SPA6.cfPreRecruit.simple[SPA6.cfRecruit.simple$Year==2020,c("Mean.wt",  "var.y")] <- c(0.005949293, 0.0004425218) #assume var from 2019


SPA6.cfPreRecruit.simple

SPA6.OUT.PreRec <- SPA6.cfPreRecruit.simple
SPA6.OUT.PreRec$cv <- sqrt(SPA6.OUT.PreRec$var.y)/SPA6.OUT.PreRec$Mean.wt
SPA6.OUT.PreRec$kg.tow <- SPA6.OUT.PreRec$Mean.wt/1000
SPA6.OUT.PreRec$Bmass <- (SPA6.OUT.PreRec$kg.tow*SPA6.OUT.PreRec$NH)/1000

SPA6.weights.OUT <- SPA6.OUT.PreRec
SPA6.weights.OUT

write.csv(SPA6.weights.OUT,paste0(path.directory, assessmentyear,"/Assessment/Data/SurveyIndices/SPA",area,"/SPA6.Pre-Recruit.Index.Weight.OUT.",surveyyear,".csv"))	


###
### ----  Plots ----
###

data.number <- SPA6.Numbers.IN
data.number$Size <- data.number$Age
data.number$Mean.nums[data.number$Year==2020] <- NA
  
data.weight <- SPA6.weights.IN
data.weight$Size <- data.weight$Age
data.weight$Mean.wt[data.weight$Year==2020] <- NA


number.per.tow <- ggplot(data = data.number, aes(x=Year, y=Mean.nums, col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + 
  theme_bw() + ylab("Survey mean no./tow") + xlab("Year") + 
  theme(legend.position = c(0.1, 0.9)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
number.per.tow

weight.per.tow <- ggplot(data = data.weight, aes(x=Year, y=Mean.wt , col=Size, pch=Size)) + 
  geom_point() + 
  geom_line(aes(linetype = Size)) + 
  theme_bw() + ylab("Mean kg/tow") + xlab("Year") + 
  theme(legend.position = c(0.1, 0.9)) + 
  scale_linetype_manual(values=c("solid", "dotted"))+
  scale_color_manual( values=c('black','red'))
weight.per.tow

png(paste0(path.directory,assessmentyear,"/Assessment/Figures/SPA",area,"InVMS_Pre-Recruit_NumberWeightpertow",surveyyear,".png"),width=8,height=11,units = "in",res=920)
plot_grid(number.per.tow, weight.per.tow, 
          ncol = 1, nrow = 2)
dev.off()


### EXTRA 
###
### ---- PLOT REPEATED TOWS ----
###

#subset for years
#GMlivefreq2018 (from above)
#GMlivefreq2019(from above)



crossref.GM.2019[ crossref.GM.2019$VMSAREA=='IN',]
crossref.GM.2019$TOW_NO_REF[ crossref.GM.2019$VMSAREA=='IN'] #before year 
crossref.GM.2019$TOW_NO[ crossref.GM.2019$VMSAREA=='IN'] #after year 


#Inside VMS
before<-crossref.GM.2019$TOW_NO_REF[ crossref.GM.2019$VMSAREA=='IN'] #before year #2017; update (tow_no_ref)
after<-crossref.GM.2019$TOW_NO[ crossref.GM.2019$VMSAREA=='IN']  #2018; update

data.before<-GMlivefreq2018 #update
data.after<-GMlivefreq2019 #update

In.Before<-subset (data.before, TOW_NO%in%c(before))
In.After<-subset (data.after, TOW_NO%in%c(after))

In.beforemeans<-sapply(split(In.Before[c(11:50)], In.Before$YEAR), function(x){apply(x,2,mean)})
In.aftermeans<-sapply(split(In.After[c(11:50)], In.After$YEAR), function(x){apply(x,2,mean)})

###plot

y.lim <-c(0,60)
data.ref<-In.beforemeans
data.year<-In.aftermeans
year=2017 #before year 
tows= dim(In.After)[1] #18 

windows()
par(mfrow=c(2, 1), mar = c(2,2,0,0), omi =  c(0.75, 0.75, 0.1, 0.1), plt=c(0.1,1,0.1,1))

barplot(data.ref[1:35],xaxt="n",ylab="",xlab=" ",ylim=y.lim)
text(1,y.lim[2]-3, paste (year))
abline(v=c(19.323,15.74), lty=3)
text (30, y.lim[2]-3, paste ("N tows", tows, sep=" :"))

a<-barplot(data.year[1:35],xaxt="n",ylab="",xlab=" ",ylim=y.lim)
text(1,y.lim[2]-3,paste (year+1))
abline(v=c(19.323,15.74), lty=3)
text (30, y.lim[2]-3, paste ("N tows", tows, sep=" :"))

axis(side=1,at=a[seq(1,35,by=2)],labels=seq(2.5,172.5,by=10),outer=F)
mtext(side=1,line=2.5,"Shell height (mm)",outer=TRUE)
mtext("Survey mean no./tow", 2, -1, outer = T)

### ............................ ###
### Comparisons of SPR estimates ###
### ............................ ###

# commerical size
windows()
par(mfrow=c(4,3))
plot(test.2006, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2007, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2008, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2009, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2010, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2011, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2012, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2013, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2014, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2015, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2016, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2017, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2018, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2019, ylim=c(0,2500),xlim=c(0,2500))
plot(test.2021, ylim=c(0,2500),xlim=c(0,2500))



# ONCE IN and OUT VMS Estimates are BOTH run - can run this combined plot: 

#Plot all IN VMS and OUT VMS indicies on one plot
setwd("Y:/INSHORE SCALLOP/BoF/")
maxyear #check that it's the right year
com.OUT <- read.csv(paste0('dataoutput/SPA6.Commercial.OUT.',maxyear,'.csv'))
rec.OUT <- read.csv(paste0('dataoutput/SPA6.Recruit.OUT.',maxyear,'.csv'))
comcf.OUT <- read.csv(paste0('dataoutput/SPA6.cfComm.OUT.',maxyear,'.csv'))
reccf.OUT <- read.csv(paste0('dataoutput/SPA6.cfRecruit.OUT.',maxyear,'.csv'))

windows()
text1 <- c("Commercial Inside", "Recruits Inside", "Commercial Outside", "Recruits Outside")
x <- c(1997,maxyear) #update to most recent year
y1 <- c(0,300)
y2 <- c(0,6)
#panel mean number per tow
par(mfrow=c(2,1), mar = c(0,4,1,1), omi =  c(0.75, 0.75, 0.1, 0.1))
plot (x,y1, type="n",xlab="",xaxt="n", ylab= "Survey Index (mean no./tow)")
lines(SPA6.Comm[,c("Year","Mean.nums")], type="b", pch=1, lty=1)
lines(SPA6.Recruit[,c("Year","Mean.nums")], type="b", pch=3, lty=3)
lines(com.OUT[,c("Year","Mean.nums")], type="b", pch=2, lty=2)
lines(rec.OUT[,c("Year","Mean.nums")], type="b", pch=4, lty=4)
legend (1997,300, legend=text1, pch=c(1,3,2,4), bty="n", lty=c(1,3,2,4))

#panel mean kg per tow
text2 <- c("Commercial Inside", "Recruits Inside", "Commercial Outside", "Recruits Outside")
plot (x,y2, type="n",xlab="Year", ylab= "Survey Index (mean kg/tow)")
lines(SPA6.cfComm[,c("Year","Mean.wt")], type="b", pch=1, lty=1)
lines(SPA6.cfRecruit[,c("Year","Mean.wt")], type="b", pch=3, lty=3)
lines(comcf.OUT[,c("Year","Mean.wt")], type="b", pch=2, lty=2)
lines(reccf.OUT [,c("Year","Mean.wt")], type="b", pch=4, lty=4)
legend (1997,6, legend=text2, pch=c(1,3,2,4), bty="n", lty=c(1,3,2,4))













