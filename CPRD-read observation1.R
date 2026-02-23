library(dplyr)
library(data.table)
library(readr)
library(rlist)

#### read the codelist of SMI
setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/code list for SMI/Final SMI codelist")
SMI.codelist <- read_delim("SMI.Aurum.txt",
                           col_types = cols_only("MedCodeId" = "character",
                                                 "OriginalReadCode" = "character",
                                                 "CleansedReadCode" = "character",
                                                 "Term" = "character",
                                                 "SnomedCTConceptId" = "character",
                                                 "SnomedCTDescriptionId" = "character"))

## delect Eu319-1 read code that include in the codelist by mistake, only 295 read codes for SMI in the list
SMI.codelist <- SMI.codelist %>%
  filter(OriginalReadCode != "Eu319-1")


### read the observation datasets
setwd("Z:/Extract/codelist1_aurum/Observation")

## file 001-005
filelist1 = list.files(pattern = ".*00[1-5].txt")
datalist1 = lapply(filelist1, function(x)read_delim(x, 
                                                    col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "obsid" = "character",
                                                                          "obsdate" = "character",
                                                                          "enterdate" = "character",
                                                                          "medcodeid" = "character",
                                                                          "obstypeid" = "character")))

datalist1_SMI <- lapply(datalist1, function(x) x %>% filter(medcodeid %in% SMI.codelist$MedCodeId))
SMI_obs001_005 = do.call("rbind", datalist1_SMI)
###setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list")
###save(SMI_obs001_005, file = "SMI_obs001_005.Rdata")


### file 006-009
filelist2 = list.files(pattern = ".*00[6-9].txt")
datalist2 = lapply(filelist2, function(x)read_delim(x, 
                                                    col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "obsid" = "character",
                                                                          "obsdate" = "character",
                                                                          "enterdate" = "character",
                                                                          "medcodeid" = "character",
                                                                          "obstypeid" = "character")))

datalist2_SMI <- lapply(datalist2, function(x) x %>% filter(medcodeid %in% SMI.codelist$MedCodeId))
SMI_obs006_009 = do.call("rbind", datalist2_SMI)
#setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list")
#save(SMI_obs006_009, file = "SMI_obs006_009.Rdata")

### file 010-015
filelist3 = list.files(pattern = ".*01[0-5].txt")
datalist3 = lapply(filelist3, function(x)read_delim(x, 
                                                    col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "obsid" = "character",
                                                                          "obsdate" = "character",
                                                                          "enterdate" = "character",
                                                                          "medcodeid" = "character",
                                                                          "obstypeid" = "character")))


datalist3_SMI <- lapply(datalist3, function(x) x %>% filter(medcodeid %in% SMI.codelist$MedCodeId))
SMI_obs010_015 = do.call("rbind", datalist3_SMI)
#setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list")
#save(SMI_obs010_015, file = "SMI_obs010_015.Rdata")


### file 016-019
filelist4 = list.files(pattern = ".*01[6-9].txt")
datalist4 = lapply(filelist4, function(x)read_delim(x, 
                                                    col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "obsid" = "character",
                                                                          "obsdate" = "character",
                                                                          "enterdate" = "character",
                                                                          "medcodeid" = "character",
                                                                          "obstypeid" = "character")))


datalist4_SMI <- lapply(datalist4, function(x) x %>% filter(medcodeid %in% SMI.codelist$MedCodeId))
SMI_obs016_019 = do.call("rbind", datalist4_SMI)
#setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list")
#save(SMI_obs016_019, file = "SMI_obs016_019.Rdata")


### file 020-025
filelist5 = list.files(pattern = ".*02[0-5].txt")
datalist5 = lapply(filelist5, function(x)read_delim(x, 
                                                    col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "obsid" = "character",
                                                                          "obsdate" = "character",
                                                                          "enterdate" = "character",
                                                                          "medcodeid" = "character",
                                                                          "obstypeid" = "character")))


datalist5_SMI <- lapply(datalist5, function(x) x %>% filter(medcodeid %in% SMI.codelist$MedCodeId))
SMI_obs020_025 = do.call("rbind", datalist5_SMI)
#setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list")
#save(SMI_obs020_025, file = "SMI_obs020_025.Rdata")

### file 026-029

filelist6 = list.files(pattern = ".*02[6-9].txt")
datalist6 = lapply(filelist6, function(x)read_delim(x, 
                                                    col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "obsid" = "character",
                                                                          "obsdate" = "character",
                                                                          "enterdate" = "character",
                                                                          "medcodeid" = "character",
                                                                          "obstypeid" = "character")))


datalist6_SMI <- lapply(datalist6, function(x) x %>% filter(medcodeid %in% SMI.codelist$MedCodeId))
SMI_obs026_029 = do.call("rbind", datalist6_SMI)
#setwdsetwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list")
#save(SMI_obs026_029, file = "SMI_obs026_029.Rdata")


### file 30
filelist7 = list.files(pattern = ".*03[0-5].txt")
datalist7 = lapply(filelist7, function(x)read_delim(x, 
                                                    col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "obsid" = "character",
                                                                          "obsdate" = "character",
                                                                          "enterdate" = "character",
                                                                          "medcodeid" = "character",
                                                                          "obstypeid" = "character")))

datalist7_SMI <- lapply(datalist7, function(x) x %>% filter(medcodeid %in% SMI.codelist$MedCodeId))
SMI_obs030 = do.call("rbind", datalist7_SMI)
#setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list")
#save(SMI_obs030, file = "SMI_obs030.Rdata")
