# Script information ------------------------------------------------------

# generate outputs from retrospective analysis for pil.27.8c9a 

# Authors: Laura Wise (lwise@ipma.pt)
# Date: 2022/12/02

# load libraries ----------------------------------------------------------

library(icesTAF)
library(icesAdvice)
library(tidyverse)
library(reshape)
getwd()
# retro's directories

retro_dir <- "model/retro"
mkdir("output/retro")

plot_dir <- "output/retro"

# set assessment year (interim year)
load(file=file.path("./model/retro/retrospectives","retroSummary.RData"))

ass.yr <- lubridate::year(Sys.Date())
endyrvec <- retroSummary$endyrs + 0:-5

SSplotComparisons(retroSummary, endyrvec=endyrvec, legendlabels=paste("Data",0:-5,"years"), subplots = c(2))
savePlot(file.path("output","retro","plotretros_series_biom.png"),type="png")

SSplotComparisons(retroSummary, endyrvec=endyrvec, legendlabels=paste("Data",0:-5,"years"), subplots = c(8))
savePlot(file.path("output","retro","plotretros_series_F.png"),type="png")

SSplotComparisons(retroSummary, endyrvec=endyrvec, legendlabels=paste("Data",0:-5,"years"), subplots = c(10))
savePlot(file.path("output","retro","plotretros_series_Rec.png"),type="png")




# Comparer 2 graphes
library(r4ss)
getwd()
mkdir("output/retro/2025w@a_corrected")
DIR1 <- "C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2026/2026_pil.27.8abd_assessment/model/run"
DIR2 <- "C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2025/2025_pil.27.8abd_assessment/V3.20b.w@a_129/model/run"
out1 <- SS_output(DIR1, covar=T)
out2 <- SS_output(DIR2, covar=T)
msummary <- SSsummarize(list(out1,out2))
labels <- c("2026","2025w@a_corrected")
i<-2026
#SSplotComparisons(msummary,legendlabels=labels,
 #                 endyr=i,indexQdigits=2,
  #                plotdir="C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2026/2026_pil.27.8abd_assessment/output/retro/2025w@a_corrected",print=T)
#getwd()


i <- 2026

# Copie pour ne pas écraser l'original
msummary2 <- msummary

# Années de fin par modèle
endyrs <- c(2025,2024)

# Mortalité par pêche : msummary$Fvalue (colonnes = modèles, lignes = années)
# Si la colonne Yr existe, on l'utilise pour repérer les années
yrs <- msummary2$FvalueLower$Yr   # idem pour Fvalue / FvalueUpper
for (m in seq_along(endyrs)) {
  idx <- which(msummary2$Fvalue$Yr > endyrs[m])
  msummary2$Fvalue[idx, m]       <- NA
  msummary2$FvalueLower[idx, m]  <- NA
  msummary2$FvalueUpper[idx, m]  <- NA
}

SSplotComparisons(msummary2, legendlabels = labels,
                  endyr = i, indexQdigits = 2,
                  plotdir = "C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2026/2026_pil.27.8abd_assessment/output/retro/2025w@a_corrected",
                  print = TRUE)

# ------------------------------------------------------------------------------------------------------------------------------------------------



# Comparer 2 graphes
library(r4ss)
getwd()
mkdir("output/retro/2025")
DIR1 <- "C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2026/2026_pil.27.8abd_assessment/model/run"
DIR2 <- "C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2025/2025_pil.27.8abd_assessment/V3.20b/model/run"
out1 <- SS_output(DIR1, covar=T)
out2 <- SS_output(DIR2, covar=T)
msummary <- SSsummarize(list(out1,out2))
labels <- c("2026","2025")
i<-2026
#SSplotComparisons(msummary,legendlabels=labels,
#                  endyr=i,indexQdigits=2,
#                  plotdir="C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2026/2026_pil.27.8abd_assessment/output/retro/2025",print=T)
getwd()

# Copie pour ne pas écraser l'original
msummary2 <- msummary

# Années de fin par modèle
endyrs <- c(2025,2024)

# Mortalité par pêche : msummary$Fvalue (colonnes = modèles, lignes = années)
# Si la colonne Yr existe, on l'utilise pour repérer les années
yrs <- msummary2$FvalueLower$Yr   # idem pour Fvalue / FvalueUpper
for (m in seq_along(endyrs)) {
  idx <- which(msummary2$Fvalue$Yr > endyrs[m])
  msummary2$Fvalue[idx, m]       <- NA
  msummary2$FvalueLower[idx, m]  <- NA
  msummary2$FvalueUpper[idx, m]  <- NA
}

SSplotComparisons(msummary2, legendlabels = labels,
                  endyr = i, indexQdigits = 2,
                  plotdir = "C:/Users/molmos/Documents/01_GIT/WORKING_GROUPS/WGHANSA/2026/2026_pil.27.8abd_assessment/output/retro/2025",
                  print = TRUE)
# End of script -----------------------------------------------------------

rm(list=ls())
