library(dplyr)
library(data.table)
library(readr)
library(rlist)
library(ggplot2)
library(summarytools)
library(viridis)


##### read the observation data ####
load("C:/Users/nzc20/OneDrive - The University of Hong Kong/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/R.data/obs_SMI code list/SMI_obs.Rdata")

### change the date from character into date format
SMI_obs$obsdate <- as.Date(SMI_obs$obsdate, "%d/%m/%Y")
SMI_obs$enterdate <- as.Date(SMI_obs$enterdate, "%d/%m/%Y")
length(unique(SMI_obs$patid))
length(unique(SMI_obs$medcodeid))


##### read the practice data ####
setwd("Z:/Extract/codelist1_aurum/Practice")
prac <- read.delim("codelist1_Extract_Practice_001.txt")
table(prac$region, useNA = "always")
prac$pracid <- as.character(prac$pracid)

##### read the patient data ####
setwd("Z:/Extract/codelist1_aurum/Patient")

pat <- read_delim("codelist1_Extract_Patient_001.txt",
                  col_types = cols_only("patid" = "character",
                                        "pracid" = "character",
                                        "gender" = "character",
                                        "yob" = "numeric",
                                        "mob" = "numeric",
                                        "emis_ddate" = "character",
                                        "regstartdate" = "character",
                                        "patienttypeid" = "character",
                                        "regenddate" = "character",
                                        "acceptable" = "character",
                                        "cprd_ddate" = "character"))

### change the date from character into date format
pat$emis_ddate <- as.Date(pat$emis_ddate, "%d/%m/%Y")
pat$regstartdate <- as.Date(pat$regstartdate, "%d/%m/%Y")
pat$regenddate <- as.Date(pat$regenddate, "%d/%m/%Y")
pat$cprd_ddate <- as.Date(pat$cprd_ddate, "%d/%m/%Y")


############## getting the number of the flow chart ############################
### combine all the observation, patient and practice data
SMI_obs <- left_join(SMI_obs,prac, by = "pracid")
SMI_obs <- left_join(SMI_obs, pat, by = c("patid", "pracid"))
length(unique(SMI_obs$patid))
length(unique(SMI_obs$pracid))

### 29 practices have merged into other contributing practices and suggested  to be excluded 
### reference: https://cprd.com/sites/default/files/2022-08/CPRD%20Aurum%20FAQs%20v2.3.pdf

dup_prac_list <- c("20024", "20036", "20091", "20202", "20254", "20389", "20430", 
                   "20469", "20487", "20552", "20554","20734", "20790", "20803",
                   "20868", "20996", "21001", "21078", "21118", "21172", "21173", 
                   "21277", "21334", "21390","21444", "21451", "215532", "21558", 
                   "21585")

dup_prac <- SMI_obs %>%
  filter(pracid %in% dup_prac_list)
length(unique(dup_prac$pracid))
length(unique(dup_prac$patid))

### exclude the practices in Ireland (region = 12)
Ireland <- SMI_obs %>%
  filter(region == 12)
length(unique(Ireland$patid))

SMI_obs <- SMI_obs %>%
  filter(!pracid %in% dup_prac_list) %>%
  filter(region != 12)
length(unique(SMI_obs$patid))

### filter the data with acceptable quality
SMI_obs <- SMI_obs %>%
  filter(acceptable == 1)



## No of people wtih SMI: 290368
length(unique(SMI_obs$patid))

## range of the event date
min(SMI_obs$obsdate, na.rm = T)
max(SMI_obs$obsdate, na.rm = T)



### filter the observations with NA obsdate
obsdate_na <- SMI_obs %>%
  filter(is.na(obsdate))

## 6945 patients having missing obsdate
length(unique(obsdate_na$patid))

### filter the observations with NA enterdate
enterdate_na <- SMI_obs %>%
  filter(is.na(enterdate))
## 0 patients having missing enterdate

### filter patients with missing obsdate
SMI_pat_obsdate_na <- SMI_obs %>%
  filter(patid %in% obsdate_na$patid)

## double check, 6945 patients having missing obsdate
length(unique(SMI_pat_obsdate_na$patid))

### select the min enterdate for patents with missing obsdate
min_enter_na <- SMI_pat_obsdate_na %>% 
  group_by(patid) %>% 
  slice(which.min(enterdate))

### select missing obsdate in min enterdate, 3619 patients have missing obsdate in the first enterdate
obs_na_at_min_enter <- min_enter_na %>%
  filter(is.na(obsdate))



### patid having full data on the date of SMI event 283423
pat_nona <- SMI_obs %>%
  filter(!patid %in% obsdate_na$patid)
length(unique(pat_nona$patid))

#### filter patients with no missing obsdate, or  missing obsdate not at the first enterdate
SMI_pat_obs_nona_at_min_enter <- SMI_obs %>%
  filter(!(patid %in% obs_na_at_min_enter$patid))
## 286749 patients with no missing obsdate, or missing obsdate not at the first enterdate 
length(unique(SMI_pat_obs_nona_at_min_enter$patid))


### For these patients (286749), extract the observations with min obsdate
min_obs_nona_at_min_enter <- SMI_pat_obs_nona_at_min_enter  %>% 
  group_by(patid) %>% 
  slice(which.min(obsdate))

########### NOT USED ##########################################################
# replace the NA obsdate with first enterdate
#min_obs_replace <- obs_na_at_min_enter 
#min_obs_replace$obsdate <-  min_obs_replace$enterdate
### combine all the patients with min obsdate
#min_obs <- bind_rows(min_obs_nona_at_min_enter, min_obs_replace)
###############################################################################


#### first records of SMI for each unique patient IDs
first_dia  <- min_obs_nona_at_min_enter
table(first_dia$region, useNA = "always")
length(unique(first_dia$pracid))
length(unique(first_dia$patid))

#### obsdate before regstartdate (116,713;these records were transferred from previous practices, duplicated)
obsdate_before <- first_dia %>%
  filter(obsdate < regstartdate)

##### obsdate after regenddate (547, record mistake)
obsdate_after <- first_dia %>%
  filter(obsdate > regenddate)

#### obsdate after regstartdate, but before the regendate (169,489)
obsdate_within <- first_dia %>%
  filter(obsdate >= regstartdate) %>%
  filter(obsdate <= regenddate | is.na(regenddate))
length(unique(obsdate_within$patid))

#### extract the year of first SMI event
obsdate_within$obsy <- format(obsdate_within$obsdate, format = "%Y")
obsdate_within$obsy <- as.numeric(obsdate_within$obsy)

### calculate the the age at first SMI event
obsdate_within$age <- obsdate_within$obsy - obsdate_within$yob

### calculate the duration of registration
obsdate_within$redur <- obsdate_within$regenddate - obsdate_within$regstartdate

### calculate the duration from registration date to observation date
obsdate_within$window <- obsdate_within$obsdate - obsdate_within$regstartdate


#### registration period at least one year
data <- obsdate_within %>%
  filter(redur > 365 | is.na(redur))

#### registration period less than one year (9,531)
durless <- obsdate_within %>%
  filter(redur <= 365)


#### age at first diagnosis younger than 5 (35)
age5 <- obsdate_within %>%
  filter(age < 5)

data <- data %>%
  filter(age >=5)

##### first diagnosis NOT between 2000 to 2022 (31,567)
outtime <- obsdate_within %>%
  filter(obsdate < "2000-1-1" | obsdate > "2022-12-31")
data <- data %>%
  filter(obsdate >= "2000-1-1" & obsdate <= "2022-12-31")

##### first diagnosis within the first 12 months of registration (47,154)
inwindow <- obsdate_within %>%
  filter(window <= 365)

data <- data %>%
  filter(window >365)

##### 98,568 patients with first SMI diagnosis ######
######## read the linkage data ################
setwd("C:/Users/nzc20/OneDrive - The University of Hong Kong - Connect/Post-doc research -NCU/Age at onset and incidence of mental illness/CPRD SMI data/Linkeage data/23_002850/Results/Aurum_linked/Final")
IMD <- read_delim("patient_2019_imd_23_002850.txt", col_types = cols_only("patid" = "character",
                                                                          "pracid" = "character",
                                                                          "e2019_imd_5" = "integer"))

rural_urban <- read_delim("patient_urban_rural_23_002850.txt", col_types = cols_only("patid" = "character",
                                                                                     "pracid" = "character",
                                                                                     "e2011_urban_rural" = "integer"))

ethinicity <- read_delim("Ethnicity_record_23_002850.txt", col_types = cols_only("patid" = "character",
                                                                                 "ethnic_6" = "integer"))

data_link <- left_join(data, IMD, by = c("patid", "pracid")) %>%
  left_join(., rural_urban, by = c("patid", "pracid")) %>%
  left_join(., ethinicity, by = "patid") %>%
  filter(!is.na(e2019_imd_5)&!is.na(e2011_urban_rural)& !is.na(ethnic_6))

############# 96,270 patients with first SMI diagnosis have the linkage data ######
  

############### combine the data from SMI categories ##########################
load("C:/Users/nzc20/OneDrive - The University of Hong Kong - Connect/Post-doc research -NCU/Age at onset and incidence of mental illness/code list for SMI/Final SMI codelist/SMI.cat.Rdata")
data_link <- left_join(data_link, SMI.cat, by = c("medcodeid" = "MedCodeId"))


data_link$year.c <- ifelse(data_link$obsy >=2000 & data_link$obsy <= 2004, "2000-2004",
                           ifelse(data_link$obsy >= 2005 & data_link$obsy <= 2009, "2005-2009",
                                  ifelse(data_link$obsy >= 2010 & data_link$obsy <= 2014, "2010-2014",
                                         ifelse(data_link$obsy >= 2015 & data_link$obsy <= 2019, "2015-2019", "2020-2022"))))

data_link$year.c1 <- ifelse(data_link$obsy >=2000 & data_link$obsy <= 2004, "2000-2004",
                            ifelse(data_link$obsy >= 2018 & data_link$obsy <= 2022, "2018-2022", "2005-2017"))

##################### Number of patients with SMI overll and by subgroups #############
freq(data_link$group)
freq(data_link$gender)
freq(data_link$ethnic_6)
freq(data_link$region)
freq(data_link$e2019_imd_5)
freq(data_link$e2011_urban_rural)




freq(data_link$year.c1)


data.schi <- data_link %>%
  filter(group == "schizophrenia")
freq(data.schi$gender)
freq(data.schi$ethnic_6)
freq(data.schi$region)
freq(data.schi$e2019_imd_5)
freq(data.schi$e2011_urban_rural)
freq(data.schi$year.c1)

data.bio <- data_link %>%
  filter(group == "bipolar")
freq(data.bio$gender)
freq(data.bio$ethnic_6)
freq(data.bio$region)
freq(data.bio$e2019_imd_5)
freq(data.bio$e2011_urban_rural)
freq(data.bio$year.c1)


data.psy <- data_link %>%
  filter(group == "other psychosis")
freq(data.psy$gender)
freq(data.psy$ethnic_6)
freq(data.psy$region)
freq(data.psy$e2019_imd_5)
freq(data.psy$e2011_urban_rural)
freq(data.psy$year.c1)

############## distribution of age at first diagnosis of SMI ####################
hist(data_link$age)

pro <- data_link %>%                             
  group_by(age) %>%
  summarise(n = n()) %>%
  mutate(Percentage = n / sum(n)*100) %>%
  ungroup()

pro <- pro %>%
  mutate(cumulative = cumsum(Percentage))

ggplot(data=pro, aes(x=age, y=Percentage)) +
  geom_line()+
  geom_point() +
  scale_x_continuous(name="Age at first diagnosis", breaks=seq(5, 105, 5)) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20))  


ggplot(data_link, aes(x=age)) + 
  geom_histogram(breaks = seq(5, 100, by = 5), fill="deepskyblue3", color="#e9ecef", alpha=0.9) +
  scale_x_continuous(breaks = seq(5, 100, 5), name="Age at first diagnosis") +
  geom_line(data = pro, aes(x = age, y = cumulative*100), color = "red4", size = 0.8) +
  scale_y_continuous(name = 'Count', breaks = seq(0, 12000, 1000), sec.axis = sec_axis(~./100, breaks = seq(0,100,10),
                                                                                       name = "Cumulative percentage")) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20))



################# median age at first diagnosis of SMI #########################
median(data_link$age)
IQR(data_link$age)
quantile(data_link$age,3/4)
quantile(data_link$age,1/4)

median_type <- data_link %>%
  group_by(group) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 



median_gender <- data_link %>%
  group_by(gender) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 

median_gender_type <- data_link %>%
  group_by(group, gender) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


median_ethnicity <- data_link %>%
  group_by(ethnic_6) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


median_ethnicity_type <- data_link %>%
  group_by(group, ethnic_6) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4))

median_region <- data_link %>%
  group_by(region) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 

median_region_type <- data_link %>%
  group_by(group, region) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


median_IMD <- data_link %>%
  group_by(e2019_imd_5) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


median_IMD_type <- data_link %>%
  group_by(group, e2019_imd_5) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


median_rural_urban <- data_link %>%
  group_by(e2011_urban_rural) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 

median_rural_urban_type <- data_link %>%
  group_by(group, e2011_urban_rural) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


median_year.1 <- data_link %>%
  group_by(year.c1) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


median_year_type.1 <- data_link %>%
  group_by(group, year.c1) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


################ Temporal trends in age at diagnosis by IMD ####################


median_temporal.IMD <- data_link %>%
  group_by(obsy, e2019_imd_5) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


ggplot(median_temporal.IMD, aes(x = obsy, y = median, color = factor(e2019_imd_5), linetype = factor(e2019_imd_5))) + 
  geom_point() + 
  geom_smooth(method = "lm", se = T) +
  scale_y_continuous(name = 'Median age at first diagnosis') +
  scale_x_continuous(name = "Year") +
  scale_color_manual(values = c("#5CB6F2", "#5E8CAD", "#2F5F8A", "#003366", "black"), 
                     name = "IMD", labels = c("1 (least deprived)", "2", "3", "4", "5 (most deprived)")) +
  scale_linetype_manual(name="IMD", 
                        values =c("solid", "dashed","dotted", "dotdash", "twodash"), 
                        labels = c("1 (least deprived)", "2", "3", "4", "5 (most deprived)")) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20)) +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))


# only black color
ggplot(median_temporal.IMD, aes(x = obsy, y = median, linetype = factor(e2019_imd_5))) + 
  geom_point() + 
  geom_smooth(method = "lm", se = T, color = "black") +
  scale_y_continuous(name = 'Median age at first diagnosis') +
  scale_x_continuous(name = "Year") +
  scale_linetype_manual(name="IMD", 
                        values =c("solid", "dashed","dotted", "dotdash", "twodash"), 
                        labels = c("1 (least deprived)", "2", "3", "4", "5 (most deprived)")) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20)) +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))



################ Temporal trends in age at diagnosis by ethnicity ############## 
median_temporal.ethinicity <- data_link %>%
  group_by(obsy, ethnic_6) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 

ggplot(median_temporal.ethinicity, aes(x = obsy, y = median, color = factor(ethnic_6), linetype = factor(ethnic_6))) + 
  geom_point() + 
  geom_smooth(method = "lm", se = T) +
  scale_y_continuous(name = 'Median age at first diagnosis') +
  scale_x_continuous(name = "Year") +
  scale_color_manual(values = c("#5CB6F2", "#5E8CAD", "#2F5F8A" , "black","#003366","#A0D1EC"), name = "Ethnicity", labels = c("Asian", "Black", "Mixed", "White", "Other", "Unknown")) + 
  scale_linetype_manual(name="Ethnicity", 
                        values =c("dashed", "solid","dotdash", "twodash", "longdash", "dotted"), 
                        labels = c("Asian", "Black", "Mixed", "White", "Other", "Unknown")) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20)) +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))

# only black color
ggplot(median_temporal.ethinicity, aes(x = obsy, y = median, linetype = factor(ethnic_6))) + 
  geom_point() + 
  geom_smooth(method = "lm", se = T, color = "black") +
  scale_y_continuous(name = 'Median age at first diagnosis') +
  scale_x_continuous(name = "Year") +
  scale_linetype_manual(name="Ethnicity", 
                        values =c("dashed", "solid","dotdash", "twodash", "longdash", "dotted"), 
                        labels = c("Asian", "Black", "Mixed", "White", "Other", "Unknown")) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20)) +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))

  

################ Temporal trends in age at diagnosis by urban rural classification ############## 
median_temporal.rural_urban <- data_link %>%
  group_by(obsy, e2011_urban_rural) %>%
  summarise(median = median(age),
            lower = quantile(age,1/4),
            upper = quantile(age,3/4)) 


ggplot(median_temporal.rural_urban, aes(x = obsy, y = median, color = factor(e2011_urban_rural), linetype = factor(e2011_urban_rural))) + 
  geom_point() + 
  geom_smooth(method = "lm", se = T) +
  scale_y_continuous(name = 'Median age at first diagnosis') +
  scale_x_continuous(name = "Year") +
  scale_color_manual(values = c("#7EC4EF", "#44648E"), name = "Urban-rural classification", labels = c("Urban", "Rural")) + 
  scale_linetype_manual(name="Urban-rural classification", 
                        values =c("solid", "dashed"), 
                        labels = c("Urban", "Rural")) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20)) +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))

# only black color
ggplot(median_temporal.rural_urban, aes(x = obsy, y = median, linetype = factor(e2011_urban_rural))) + 
  geom_point() + 
  geom_smooth(method = "lm", se = T, color = "black") +
  scale_y_continuous(name = 'Median age at first diagnosis') +
  scale_x_continuous(name = "Year") +
  scale_linetype_manual(name="Urban-rural classification", 
                        values =c("solid", "dashed"), 
                        labels = c("Urban", "Rural")) +
  theme(axis.text = element_text(size = 18),
        text = element_text(size = 20)) +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))




#### proportion histogram
data_link$age.c <- ifelse(data_link$age <20, "1",
                     ifelse(data_link$age >=20 & data_link$age <30, "2",
                            ifelse(data_link$age >= 30 & data_link$age <40, "3",
                                   ifelse(data_link$age >=40 & data_link$age <50, "4",
                                          ifelse(data_link$age >= 50 & data_link$age <60, "5", "6")))))
table(data_link$age.c, useNA = "always")



pro <- data_link %>%                             
  group_by(age.c, factor(e2019_imd_5)) %>%
  summarise(n = n()) %>%
  mutate(Percentage = n / sum(n)*100) %>%
  mutate(pos=cumsum(Percentage)-(Percentage*0.5)) %>%
  dplyr::mutate(pos=ifelse(Percentage==0,NA,pos)) %>%
  ungroup() %>%
  rename("e2019_imd_5"= "factor(e2019_imd_5)")

pro$e2019_imd_5 <- factor(pro$e2019_imd_5, levels = rev(levels(pro$e2019_imd_5)))

ggplot(data=pro,aes(x=age.c,y=Percentage,fill= e2019_imd_5)) +
  geom_bar(stat="identity") +
  geom_text(data=pro, aes(x = age.c, y = pos,
                            label = paste0(round(Percentage),"%")), size=3) +
  scale_fill_manual(values = c("#44648E", "#5B80AF","#5CB6F2","#7EC4EF", "#A0D1EC"), name = "IMD", labels = c("5 (most deprived)", "4", "3", "2", "1 (least deprived)"))
  
  


  pro <- data_link %>%                             
    group_by(factor(e2019_imd_5), age.c) %>%
    summarise(n = n()) %>%
    mutate(Percentage = n / sum(n)*100) %>%
    mutate(pos=cumsum(Percentage)-(Percentage*0.5)) %>%
    dplyr::mutate(pos=ifelse(Percentage==0,NA,pos)) %>%
    ungroup() %>%
    rename("e2019_imd_5"= "factor(e2019_imd_5)")
  
  pro$age.c <- factor(pro$age.c, levels = c("6", "5", "4", "3", "2", "1"))

  

  ggplot(data=pro,aes(x=e2019_imd_5,y=Percentage,fill= age.c)) +
    geom_bar(stat="identity") +
    geom_text(data=pro, aes(x = e2019_imd_5, y = pos,
                            label = paste0(round(Percentage),"%")), size=3)

  pro <- data_link %>%                             
    group_by(age.c, factor(ethnic_6)) %>%
    summarise(n = n()) %>%
    mutate(Percentage = n / sum(n)*100) %>%
    mutate(pos=cumsum(Percentage)-(Percentage*0.5)) %>%
    dplyr::mutate(pos=ifelse(Percentage==0,NA,pos)) %>%
    ungroup() %>%
    rename("ethnic_6"= "factor(ethnic_6)")
  pro$ethnic_6 <- factor(pro$ethnic_6, levels = rev(levels(pro$ethnic_6)))

  ggplot(data=pro,aes(x=age.c,y=Percentage,fill= ethnic_6)) +
    geom_bar(stat="identity") +
    geom_text(data=pro, aes(x = age.c, y = pos,
                            label = paste0(round(Percentage),"%")), size=3)
  
  
####################### regression analysis ##############################  
hist(data_link$age)  

data_link$group <- factor(data_link$group, levels = c("schizophrenia", "bipolar", "other psychosis"))
m1 <- lm(age ~ group, data = data_link)
summary(m1)
round(coef(m1), 2) 
round(confint(m1), 2)  

data_link$gender <- factor(data_link$gender, levels = c("2","1","3"))
m2 <- lm(age ~ gender, data = data_link)
summary(m2)
round(coef(m2), 2) 
round(confint(m2), 2)  

data_link$ethnic_6 <- factor(data_link$ethnic_6, levels = c("4","1", "2", "3", "5", "6"))
m3 <- lm(age ~ ethnic_6, data = data_link)
summary(m3)
round(coef(m3), 2) 
round(confint(m3), 2)  

data_link$region <- factor(data_link$region, levels = c("7","1", "2", "3", "4", "5", "6", "8", "9"))
m4 <- lm(age ~ region, data = data_link)
summary(m4)
round(coef(m4), 2) 
round(confint(m4), 2) 

data_link$e2019_imd_5 <- as.factor(data_link$e2019_imd_5)
m5 <- lm(age ~ e2019_imd_5, data = data_link)
summary(m5)
round(coef(m5), 2) 
round(confint(m5), 2) 

data_link$e2011_urban_rural <- factor(data_link$e2011_urban_rural, levels = c("2","1"))
m6 <- lm(age ~ e2011_urban_rural, data = data_link)
summary(m6)
round(coef(m6), 2) 
round(confint(m6), 2)

m7 <- lm(age ~ year.c1 , data = data_link)
summary(m7)
round(coef(m7), 2) 
round(confint(m7), 2)


m8 <- lm(age ~ group + gender + ethnic_6 + region + e2019_imd_5 + e2011_urban_rural +  year.c1, data = data_link)
summary(m8)
round(coef(m8), 2) 
round(confint(m8), 2)


m9 <- lm(age ~ group gender + ethnic_6 + region + e2019_imd_5 + e2011_urban_rural +  year.c1, data = data_link)
summary(m9)
round(coef(m9), 2) 
round(confint(m9), 2)


########## subgroup by subtypes of SMI ##########################
m1.1 <- lm(age ~ gender, data = subset(data_link, group == "schizophrenia"))
summary(m1.1)
round(coef(m1.1), 2) 
round(confint(m1.1), 2)  


m1.2 <- lm(age ~ ethnic_6, data = subset(data_link, group == "schizophrenia"))
summary(m1.2)
round(coef(m1.2), 2) 
round(confint(m1.2), 2)  


m1.3 <- lm(age ~ region, data = subset(data_link, group == "schizophrenia"))
summary(m1.3)
round(coef(m1.3), 2) 
round(confint(m1.3), 2) 

m1.4 <- lm(age ~ e2019_imd_5, data = subset(data_link, group == "schizophrenia"))
summary(m1.4)
round(coef(m1.4), 2) 
round(confint(m1.4), 2) 


m1.5 <- lm(age ~ e2011_urban_rural, data = subset(data_link, group == "schizophrenia"))
summary(m1.5)
round(coef(m1.5), 2) 
round(confint(m1.5), 2)

m1.6 <- lm(age ~ year.c1 , data = subset(data_link, group == "schizophrenia"))
summary(m1.6)
round(coef(m1.6), 2) 
round(confint(m1.6), 2)

m1.7 <- lm(age ~ gender + ethnic_6 + region + e2019_imd_5 + e2011_urban_rural +  year.c1, data = subset(data_link, group == "schizophrenia"))
summary(m1.7)
round(coef(m1.7), 2) 
round(confint(m1.7), 2)


m2.1 <- lm(age ~ gender, data = subset(data_link, group == "bipolar"))
summary(m2.1)
round(coef(m2.1), 2) 
round(confint(m2.1), 2)  

m2.2 <- lm(age ~ ethnic_6, data = subset(data_link, group == "bipolar"))
summary(m2.2)
round(coef(m2.2), 2) 
round(confint(m2.2), 2)  


m2.3 <- lm(age ~ region, data = subset(data_link, group == "bipolar"))
summary(m2.3)
round(coef(m2.3), 2) 
round(confint(m2.3), 2) 


m2.4 <- lm(age ~ e2019_imd_5, data = subset(data_link, group == "bipolar"))
summary(m2.4)
round(coef(m2.4), 2) 
round(confint(m2.4), 2) 


m2.5 <- lm(age ~ e2011_urban_rural, data = subset(data_link, group == "bipolar"))
summary(m2.5)
round(coef(m2.5), 2) 
round(confint(m2.5), 2)

m2.6 <- lm(age ~ year.c1 , data = subset(data_link, group == "bipolar"))
summary(m2.6)
round(coef(m2.6), 2) 
round(confint(m2.6), 2)

m2.7 <- lm(age ~ gender + ethnic_6 + region + e2019_imd_5 + e2011_urban_rural +  year.c1, data = subset(data_link, group == "bipolar"))
summary(m2.7)
round(coef(m2.7), 2) 
round(confint(m2.7), 2)


m3.1 <- lm(age ~ gender, data = subset(data_link, group == "other psychosis"))
summary(m3.1)
round(coef(m3.1), 2) 
round(confint(m3.1), 2)  

m3.2 <- lm(age ~ ethnic_6, data = subset(data_link, group == "other psychosis"))
summary(m2.2)
round(coef(m2.2), 2) 
round(confint(m2.2), 2)  

m3.3 <- lm(age ~ region, data = subset(data_link, group == "other psychosis"))
summary(m3.3)
round(coef(m3.3), 2) 
round(confint(m3.3), 2) 

m3.4 <- lm(age ~ e2019_imd_5, data = subset(data_link, group == "other psychosis"))
summary(m3.4)
round(coef(m3.4), 2) 
round(confint(m3.4), 2) 

m3.5 <- lm(age ~ e2011_urban_rural, data = subset(data_link, group == "other psychosis"))
summary(m3.5)
round(coef(m3.5), 2) 
round(confint(m3.5), 2)

m3.6 <- lm(age ~ year.c1 , data = subset(data_link, group == "other psychosis"))
summary(m3.6)
round(coef(m3.6), 2) 
round(confint(m3.6), 2)


m3.7 <- lm(age ~ gender + ethnic_6 + region + e2019_imd_5 + e2011_urban_rural +  year.c1, data = subset(data_link, group == "other psychosis"))
summary(m3.7)
round(coef(m3.7), 2) 
round(confint(m3.7), 2)
