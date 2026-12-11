# Script information ------------------------------------------------------
# script from Rosana Ourens 14.11.2025

# Date: 2025

# Load libraries --------------------------------------------------------------
rm(list=ls())


library(r4ss)
#library(parallel)
#library(doParallel)
library(foreach)
library(tidyverse)
library(dplyr)
library(here)

### Directories
here("output","stf","prob")

run.dir <- here("model", "prob","run")
stf.dir <- here("output","stf","prob")

dir.create(stf.dir, showWarnings = T, recursive = T)
#Create forecast scenarios folder
scenarios.dir <- file.path(stf.dir,"Scenarios")
dir.create(scenarios.dir, recursive = T)
SS3_exe_path <- here(run.dir,"ss3.exe") 


#Reference Points

MSYBtrigger = 78.7
fp05<-0.453 #not used 
Fmsy = fp05
Blim=56.300
Bpa= 78.7
Flim=0.757
Fp05=0.453
Fpa=0.453 


#number of years (-1) over which to average weights, selectivity
Naver = 2  # most recent 3-years

#Create scenarios
file.copy(file.path(run.dir, "forecast.ss"),file.path(stf.dir, "forecast.ss"),overwrite = TRUE)
#file.copy(file.path(run.dir, "forecast_hm.ss"),file.path(stf.dir, "forecast_hm.ss"),overwrite = TRUE)

#read in the forecast file
fore <- r4ss::SS_readforecast(file = file.path(stf.dir, "forecast.ss"),verbose = FALSE)
#fore_hm <- r4ss::SS_readforecast(file = file.path(stf.dir, "forecast_hm.ss"),verbose = FALSE)

#read in assessment ouput
replist <- r4ss::SS_output(dir = run.dir, verbose=TRUE, printstats=TRUE) 

#exploitation
dat <- replist$exploitation
#### mean years
Nfor <- fore$Nforecastyrs
startyear <- max(dat$Yr) - Nfor - Naver
endyear <- max(dat$Yr) - Nfor
year_inter <- endyear+1


### intermediate year assumption
fore_dat_int <- fore$ForeCatch[1,]

##### ----- SET GEOMEAN Recruitment (use or not depends on uncertainty)
# Get assessment outputs for geomean recruitment
ass.sum <- SSsummarize(SSgetoutput(dirvec=run.dir))
hist.rec <- as.data.frame(ass.sum$recruits) %>% filter(Yr %in% 2003:(year_inter-1)) %>% .[,1]  # 
virg.rec <- as.data.frame(ass.sum$recruits) %>% filter(Label == "Recr_Virgin") %>% .[,1]
gmrec <- exp(mean(log(hist.rec)))#Geometric mean since 2003
fore_rec_int<-as.data.frame(ass.sum$recruits) %>% filter(Yr==year_inter)#forecast value using S-R 


#############plot recruitment
recruitment<-read.csv("C:/Users/RO03/Documents/WHM/WGWIDE/WGWIDE_2025/output tables/rec.csv")
recruitment$Yr<-as.numeric(substr(recruitment$label,6,9))
recruitment<-recruitment[recruitment$Yr>1982&recruitment$Yr<2025,]

ggplot(recruitment, aes(x=Yr, y=rec/1000)) + 
  #geom_errorbar(aes(ymin=rec_lo, ymax=rec_hi), width=.1, linetype=2) +
 geom_line() +
  geom_point() +
  theme_bw() +
  geom_hline(yintercept=12198,lty=3,col='red')+
   geom_hline(yintercept=22259,lty=3,col='blue')+
#  annotate("text",y=0.23,x=1985,label="Flim",col="red")+
#  annotate("text",y=0.09,x=1985,label="Fmsy",col="blue")+
 ylab("Recruitment (millions)")


#### Run the zero catch scenario to obtain values for the intermediate year
##### -----

aux=fore_dat_int # F last year

### CREATE forecast.ss with interim year F
for (i in 1){
  fore_dat=fore_dat_int;aux_fore=fore_dat_int
  for(j in 2:(Nfor-1)){
    aux_fore$year=endyear+j
    aux_fore$catch_or_F=0
    aux_fore$basis <- 99
    fore_dat=rbind(fore_dat,aux_fore)
  }
  j=Nfor
  aux_fore$year=endyear+j
  aux_fore$catch_or_F=0
  aux_fore$basis <- 99
  fore_dat=rbind(fore_dat,aux_fore)
  
  # input ------------------------------------------------------------------------
  fore$InputBasis<- -1 # 99 for F, 2 for Catch, -1 for mix of catch and F
  fore$ForeCatch<-fore_dat # input ForeCatch(orF) data
  fore$fcast_rec_option <- 2 #= value*(virgin recruitment) # Select this option to use the geomean, 0 to use the BH model
  fore$fcast_rec_val <- gmrec/virg.rec # geomean / virgin rec # 
  
  ## write all forecast files/scenarios
  
  r4ss::SS_writeforecast(fore, dir = scenarios.dir, file = paste0("forecast",0, ".ss"), 
                         overwrite = TRUE, verbose = FALSE)
}


# create forecast folder and subfolders
for (i in 1){
  
  dir.FMult <- file.path(scenarios.dir,paste0("FMult-20y",0))
  dir.create(path = dir.FMult, showWarnings = F, recursive = T)
  
  
  file.copy(file.path(run.dir, "starter.ss"), file.path(dir.FMult, "starter.ss"))
  file.copy(paste(run.dir, "control.ss", sep="/"), paste(dir.FMult, "control.ss", sep="/"))
  file.copy(paste(run.dir, "data.ss", sep="/"), paste(dir.FMult, "data.ss", sep="/"))	
    file.copy(paste(run.dir, "wtatage.ss", sep="/"), paste(dir.FMult, "wtatage.ss", sep="/"))
  
  #copy the forecast file
  file.copy(paste(scenarios.dir,paste0("forecast",0,".ss") , sep="/"),
            paste(dir.FMult, "forecast.ss", sep="/"),overwrite = TRUE)
  
  
}

# -- run the forecast models
all.models <- c(paste0("FMult-20y", 0))

for (m in all.models) {r4ss::run(dir = file.path(stf.dir,"Scenarios",m), exe = SS3_exe_path, show_in_console = TRUE, skipfinished = FALSE)}




### Find the ratio between fbar and Fapic needed to estimate the F catch scenarios
dat$Fapic <- apply(as.matrix(dat[,-c(1:6)]),1,sum,na.rm=TRUE)

Fapic <- aggregate(Fapic~Yr,dat,mean)
Fbar <- aggregate(annual_F~Yr,dat,mean)

endyr = endyear
Fratio = Fapic$Fapic[Fapic$Yr%in%endyear]/Fbar$annual_F[Fbar$Yr%in%endyear]
Fratio

#read in F0 forecast ouput
replistF0 <- r4ss::SS_output(dir = file.path(stf.dir,"Scenarios",m), verbose=TRUE, printstats=TRUE) 

#Scenarios to be run:
#F0,fmsy,fmsyreduced,fpa,flim,fsq,ssb=blimn, ssb=btrigger

#**************************************
#################Scenarios based on F
#****************************************
FMult <- c(0, Fmsy*Fratio, Fmsy*Fratio*ifelse(replistF0$derived_quants$Value[replistF0$derived_quants$Label %in% "SSB_2026"]/MSYBtrigger >1, 1, replistF0$derived_quants$Value[replistF0$derived_quants$Label %in% "SSB_2026"]/MSYBtrigger),Fpa*Fratio,Flim*Fratio,replistF0$derived_quants$Value[replistF0$derived_quants$Label %in% "F_2025"]*Fratio)



FMult_names <- c("F0_20","Fmsy_20","Fmsyreduced_20","Fpa_20","Flim_20","Fsq_20")
l_FMult <- length(FMult)



### CREATE forecast.ss with interim year F
for (i in 1:l_FMult){
  fore_dat=fore_dat_int;aux_fore=fore_dat_int
  for(j in 2:(Nfor-1)){
    aux_fore$year=endyear+j
    aux_fore$catch_or_F=FMult[i]
    aux_fore$basis <- 99
    fore_dat=rbind(fore_dat,aux_fore)
  }
  j=Nfor
  aux_fore$year=endyear+j
  aux_fore$catch_or_F=FMult[i]
  aux_fore$basis <- 99
  fore_dat=rbind(fore_dat,aux_fore)
  
  # input ------------------------------------------------------------------------
  fore$InputBasis<- -1 # 99 for F, 2 for Catch, -1 for mix of catch and F
  fore$ForeCatch<-fore_dat # input ForeCatch(orF) data
  fore$fcast_rec_option <- 2 #= value*(virgin recruitment) 
  fore$fcast_rec_val <- gmrec/virg.rec # geomean / virgin rec 
  
  ## write all forecast files/scenarios
  
  r4ss::SS_writeforecast(fore, dir = scenarios.dir, file = paste0("forecast",FMult_names[i], ".ss"), 
                         overwrite = TRUE, verbose = FALSE)
}


# create forecast folder and subfolders
for (i in 1:l_FMult){
  
  dir.FMult <- file.path(scenarios.dir,paste0(FMult_names[i]))
  dir.create(path = dir.FMult, showWarnings = F, recursive = T)
  
  
  file.copy(file.path(run.dir, "starter.ss"), file.path(dir.FMult, "starter.ss"))
  file.copy(paste(run.dir, "control.ss", sep="/"), paste(dir.FMult, "control.ss", sep="/"))
  file.copy(paste(run.dir, "data.ss", sep="/"), paste(dir.FMult, "data.ss", sep="/"))	
   file.copy(paste(run.dir, "wtatage.ss", sep="/"), paste(dir.FMult, "wtatage.ss", sep="/"))
  
  #copy the forecast file
  file.copy(paste(scenarios.dir,paste0("forecast",FMult_names[i],".ss") , sep="/"),
            paste(dir.FMult, "forecast.ss", sep="/"),overwrite = TRUE)
  
  
}

# -- run the forecast models
all.models <- c(paste0(FMult_names))

for (m in all.models) {r4ss::run(dir = file.path(stf.dir,"Scenarios",m), exe = SS3_exe_path, show_in_console = TRUE, skipfinished = FALSE)}

#**************************************************
##################### IMprovement of F scenarios
#********************************************************
## the F values are not completely hit. Finding a better fmult.FMSY
FMult <- c(seq(1.04,1.05,by=0.001)*Fmsy*Fratio)
#Fmsy6 hits FMSY


FMult_names <- c(paste0("Fmsy_20y",1:10))
l_FMult <- length(FMult)



### CREATE forecast.ss with interim year F
for (i in 1:l_FMult){
  fore_dat=fore_dat_int;aux_fore=fore_dat_int
  for(j in 2:(Nfor-1)){
    aux_fore$year=endyear+j
    aux_fore$catch_or_F=FMult[i]
    aux_fore$basis <- 99
    fore_dat=rbind(fore_dat,aux_fore)
  }
  j=Nfor
  aux_fore$year=endyear+j
  aux_fore$catch_or_F=FMult[i]
  aux_fore$basis <- 99
  fore_dat=rbind(fore_dat,aux_fore)
  
  # input ------------------------------------------------------------------------
  fore$InputBasis<- -1 # 99 for F, 2 for Catch, -1 for mix of catch and F
  fore$ForeCatch<-fore_dat # input ForeCatch(orF) data
  fore$fcast_rec_option <- 2 #
  fore$fcast_rec_val <- gmrec/virg.rec 
  
  ## write all forecast files/scenarios
  
  r4ss::SS_writeforecast(fore, dir = scenarios.dir, file = paste0("forecast",FMult_names[i], ".ss"), 
                         overwrite = TRUE, verbose = FALSE)
}


# create forecast folder and subfolders
for (i in 1:l_FMult){
  
  dir.FMult <- file.path(scenarios.dir,paste0(FMult_names[i]))
  dir.create(path = dir.FMult, showWarnings = F, recursive = T)
  
  
  file.copy(file.path(run.dir, "starter.ss"), file.path(dir.FMult, "starter.ss"))
  file.copy(paste(run.dir, "control.ss", sep="/"), paste(dir.FMult, "control.ss", sep="/"))
  file.copy(paste(run.dir, "data.ss", sep="/"), paste(dir.FMult, "data.ss", sep="/"))	
  file.copy(paste(run.dir, "wtatage.ss", sep="/"), paste(dir.FMult, "wtatage.ss", sep="/"))
  
  #copy the forecast file
  file.copy(paste(scenarios.dir,paste0("forecast",FMult_names[i],".ss") , sep="/"),
            paste(dir.FMult, "forecast.ss", sep="/"),overwrite = TRUE)
  
  
}

# -- run the forecast models
all.models <- c(paste0(FMult_names))

for (m in all.models) {r4ss::run(dir = file.path(stf.dir,"Scenarios",m), exe = SS3_exe_path, show_in_console = TRUE, skipfinished = FALSE)}


### Fsq scenario

FMult <- c(seq(1.0,1.9,by=0.01)*replistF0$derived_quants$Value[replistF0$derived_quants$Label %in% "F_2025"]*Fratio)
#Fsq5 hits Fsq


FMult_names <- c(paste0("Fsq_20y",1:10))
l_FMult <- length(FMult)



### CREATE forecast.ss with interim year F
for (i in 1:l_FMult){
  fore_dat=fore_dat_int;aux_fore=fore_dat_int
  for(j in 2:(Nfor-1)){
    aux_fore$year=endyear+j
    aux_fore$catch_or_F=FMult[i]
    aux_fore$basis <- 99
    fore_dat=rbind(fore_dat,aux_fore)
  }
  j=Nfor
  aux_fore$year=endyear+j
  aux_fore$catch_or_F=FMult[i]
  aux_fore$basis <- 99
  fore_dat=rbind(fore_dat,aux_fore)
  
  # input ------------------------------------------------------------------------
  fore$InputBasis<- -1 # 99 for F, 2 for Catch, -1 for mix of catch and F
  fore$ForeCatch<-fore_dat # input ForeCatch(orF) data
  fore$fcast_rec_option <- 2 #
  fore$fcast_rec_val <- gmrec/virg.rec 
  
  ## write all forecast files/scenarios
  
  r4ss::SS_writeforecast(fore, dir = scenarios.dir, file = paste0("forecast",FMult_names[i], ".ss"), 
                         overwrite = TRUE, verbose = FALSE)
}


# create forecast folder and subfolders
for (i in 1:l_FMult){
  
  dir.FMult <- file.path(scenarios.dir,paste0(FMult_names[i]))
  dir.create(path = dir.FMult, showWarnings = F, recursive = T)
  
  
  file.copy(file.path(run.dir, "starter.ss"), file.path(dir.FMult, "starter.ss"))
  file.copy(paste(run.dir, "control.ss", sep="/"), paste(dir.FMult, "control.ss", sep="/"))
  file.copy(paste(run.dir, "data.ss", sep="/"), paste(dir.FMult, "data.ss", sep="/"))	
  file.copy(paste(run.dir, "wtatage.ss", sep="/"), paste(dir.FMult, "wtatage.ss", sep="/"))
  
  #copy the forecast file
  file.copy(paste(scenarios.dir,paste0("forecast",FMult_names[i],".ss") , sep="/"),
            paste(dir.FMult, "forecast.ss", sep="/"),overwrite = TRUE)
  
  
}

# -- run the forecast models
all.models <- c(paste0(FMult_names))

for (m in all.models) {r4ss::run(dir = file.path(stf.dir,"Scenarios",m), exe = SS3_exe_path, show_in_console = TRUE, skipfinished = FALSE)}


#**************************
#*SSB SCenarios
#**************************
##### SSB = Btrigger
#

## since fishing at Flim is just below MSY Btrigger we need to fish a bit less
FMult <- c(seq(0.5973,0.5974,by=0.00001)*Flim*Fratio)
#Brigger_20y7 hits Btrigger

FMult_names <- c(paste0("Btrigger_20y",1:10))
l_FMult <- length(FMult)



### CREATE forecast.ss with interim year F
for (i in 1:l_FMult){
  fore_dat=fore_dat_int;aux_fore=fore_dat_int
  for(j in 2:(Nfor-1)){
    aux_fore$year=endyear+j
    aux_fore$catch_or_F=FMult[i]
    aux_fore$basis <- 99
    fore_dat=rbind(fore_dat,aux_fore)
  }
  j=Nfor
  aux_fore$year=endyear+j
  aux_fore$catch_or_F=FMult[i]
  aux_fore$basis <- 99
  fore_dat=rbind(fore_dat,aux_fore)
  
  # input ------------------------------------------------------------------------
  fore$InputBasis<- -1 # 99 for F, 2 for Catch, -1 for mix of catch and F
  fore$ForeCatch<-fore_dat # input ForeCatch(orF) data
  fore$fcast_rec_option <- 2 #
  fore$fcast_rec_val <- gmrec/virg.rec 
  
  ## write all forecast files/scenarios
  
  r4ss::SS_writeforecast(fore, dir = scenarios.dir, file = paste0("forecast",FMult_names[i], ".ss"), 
                         overwrite = TRUE, verbose = FALSE)
}


# create forecast folder and subfolders
for (i in 1:l_FMult){
  
  dir.FMult <- file.path(scenarios.dir,paste0(FMult_names[i]))
  dir.create(path = dir.FMult, showWarnings = F, recursive = T)
  
  
  file.copy(file.path(run.dir, "starter.ss"), file.path(dir.FMult, "starter.ss"))
  file.copy(paste(run.dir, "control.ss", sep="/"), paste(dir.FMult, "control.ss", sep="/"))
  file.copy(paste(run.dir, "data.ss", sep="/"), paste(dir.FMult, "data.ss", sep="/"))	
  file.copy(paste(run.dir, "wtatage.ss", sep="/"), paste(dir.FMult, "wtatage.ss", sep="/"))
  
  #copy the forecast file
  file.copy(paste(scenarios.dir,paste0("forecast",FMult_names[i],".ss") , sep="/"),
            paste(dir.FMult, "forecast.ss", sep="/"),overwrite = TRUE)
  
  
}

# -- run the forecast models
all.models <- c(paste0(FMult_names))

for (m in all.models) {r4ss::run(dir = file.path(stf.dir,"Scenarios",m), exe = SS3_exe_path, show_in_console = TRUE, skipfinished = FALSE)}



#####SSB=Blim

## since fishing at Flim is just below MSY Btrigger we need to fish much higher

FMult <- c(seq(2.425,2.426,by=0.0001)*Flim*Fratio)
#Blim 7 achieves Blim


FMult_names <- c(paste0("Blim_20y",1:10))
l_FMult <- length(FMult)



### CREATE forecast.ss with interim year F
for (i in 1:l_FMult){
  fore_dat=fore_dat_int;aux_fore=fore_dat_int
  for(j in 2:(Nfor-1)){
    aux_fore$year=endyear+j
    aux_fore$catch_or_F=FMult[i]
    aux_fore$basis <- 99
    fore_dat=rbind(fore_dat,aux_fore)
  }
  j=Nfor
  aux_fore$year=endyear+j
  aux_fore$catch_or_F=FMult[i]
  aux_fore$basis <- 99
  fore_dat=rbind(fore_dat,aux_fore)
  
  # input ------------------------------------------------------------------------
  fore$InputBasis<- -1 # 99 for F, 2 for Catch, -1 for mix of catch and F
  fore$ForeCatch<-fore_dat # input ForeCatch(orF) data
  fore$fcast_rec_option <- 2 
  fore$fcast_rec_val <- gmrec/virg.rec # geomean / virgin rec 
  
  ## write all forecast files/scenarios
  
  r4ss::SS_writeforecast(fore, dir = scenarios.dir, file = paste0("forecast",FMult_names[i], ".ss"), 
                         overwrite = TRUE, verbose = FALSE)
}


# create forecast folder and subfolders
for (i in 1:l_FMult){
  
  dir.FMult <- file.path(scenarios.dir,paste0(FMult_names[i]))
  dir.create(path = dir.FMult, showWarnings = F, recursive = T)
  
  
  file.copy(file.path(run.dir, "starter.ss"), file.path(dir.FMult, "starter.ss"))
  file.copy(paste(run.dir, "control.ss", sep="/"), paste(dir.FMult, "control.ss", sep="/"))
  file.copy(paste(run.dir, "data.ss", sep="/"), paste(dir.FMult, "data.ss", sep="/"))	
  file.copy(paste(run.dir, "wtatage.ss", sep="/"), paste(dir.FMult, "wtatage.ss", sep="/"))
  
  #copy the forecast file
  file.copy(paste(scenarios.dir,paste0("forecast",FMult_names[i],".ss") , sep="/"),
            paste(dir.FMult, "forecast.ss", sep="/"),overwrite = TRUE)
  
  
}

# -- run the forecast models
all.models <- c(paste0(FMult_names))

for (m in all.models) {r4ss::run(dir = file.path(stf.dir,"Scenarios",m), exe = SS3_exe_path, show_in_console = TRUE, skipfinished = FALSE)}





################# Get the outputs
#retrieve and summarise outputs

FMult_names <- c("F0_20","Fmsy_20y6","Fmsy_20y6","Flim","Fsq_20y5","Btrigger_20y7","Blim_20y7")


forecastModels <- r4ss::SSgetoutput(dirvec = file.path(stf.dir,"Scenarios", c(FMult_names)), getcovar = FALSE)
save(forecastModels,file=file.path(scenarios.dir, "forecast.RData"))
forecastSummary <- SSsummarize(forecastModels)

#SSB, F, Recr
SSB <- as.data.frame(forecastSummary$SpawnBio)
SSB.SD <- as.data.frame(forecastSummary$SpawnBioSD)   #SD
SSB.Lower <- as.data.frame(forecastSummary$SpawnBioLower)   #SSB + 1.96SD
SSB.Upper <- as.data.frame(forecastSummary$SpawnBioUpper)   #SSB - 1.96SD
Fvalue <- as.data.frame(forecastSummary$Fvalue)
Recr <- as.data.frame(forecastSummary$recruits)

#summarise results
all.scen <-FMult_names
num.scen <- length(all.scen)
dfSummary_20y <- 
  data.frame(Scenario.Type = c("F0","Fmsy","Fpa","Flim","Fsq","Btrigger","Blim"),
             Val = all.scen,
             SSB_2026 = as.numeric(SSB[SSB$Yr==2026,paste0('replist',seq(1,num.scen))]),
             SSB_2026_SD = as.numeric(SSB.SD[SSB.SD$Yr==2026,paste0('replist',seq(1,num.scen))]),
             SSB_2027 = as.numeric(SSB[SSB$Yr==2027,paste0('replist',seq(1,num.scen))]),
             SSB_2027_SD = as.numeric(SSB.SD[SSB.SD$Yr==2027,paste0('replist',seq(1,num.scen))]),
             F_2026 = as.numeric(Fvalue[Fvalue$Yr==2026,paste0('replist',seq(1,num.scen))]),
             F_2027 = as.numeric(Fvalue[Fvalue$Yr==2027,paste0('replist',seq(1,num.scen))]),
             Rec_2026 = as.numeric(Recr[Recr$Yr==2026,paste0('replist',seq(1,num.scen))]),
             Rec_2027 = as.numeric(Recr[Recr$Yr==2027,paste0('replist',seq(1,num.scen))]),
             Catch_2026 = NA, Catch_2027 = NA, Fmsy=Fmsy, Blim=Blim)

#probablility of being below Blim
dfSummary_20y$pBlim_2026 <- pnorm(Blim, dfSummary_20y$SSB_2027, dfSummary_20y$SSB_2027_SD)

#catches
for (i in 1:num.scen){
  output = forecastModels[[i]]
  catch <- output$timeseries %>% filter(Era == "FORE" ) %>% 
    dplyr::select("Yr", starts_with("dead(B)")) %>% 
    mutate(FMult = FMult[i])
  names(catch) <- c("Year","Catch","FMult")
  catch <- catch %>% pivot_wider(names_from = Year, values_from = Catch, names_prefix = "Catch_")
  dfSummary_20y$Catch_2026[i] <- catch$Catch_2026
  dfSummary_20y$Catch_2027[i] <- catch$Catch_2027
}


write.csv(dfSummary_20y, file = paste0(stf.dir,"/catch_option_table20y.csv"))









