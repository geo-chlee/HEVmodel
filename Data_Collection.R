#install.packages("dataRetrival")  # It does not work.
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(remotes)
#install_github("DOI-USGS/dataRetrieval",
#               build_vignettes = TRUE, 
#               build_opts = c("--no-resave-data",
#                              "--no-manual"))

library(dataRetrieval)
library(dplyr)
library(zoo)

# Parameter code: https://help.waterdata.usgs.gov/codes-and-parameters/parameters
# Parameters regarding Discharge: https://help.waterdata.usgs.gov/code/parameter_cd_nm_query?parm_nm_cd=%25discharge%25&fmt=html
# 00060	(Mean	1 Day) Physical	Discharge, cubic feet per second	, 
# 62856	(Maximum	1 Day) Physical	Discharge, peak for storm event, cubic feet per second, 	USGS use and no use by EPA	
# 00065	Physical	Gage height, feet
# 00045	Physical	Precipitation, total, inches
print("OK")
# StatCd : https://help.waterdata.usgs.gov/stat_code

""" 
Statistics Codes (stat_cd)
00001	MAXIMUM	MAXIMUM VALUES
00002	MINIMUM	MINIMUM VALUES
00003	MEAN	MEAN VALUES
00004	AM	VALUES TAKEN BETWEEN 0001 AND 1200
00005	PM	VALUES TAKEN BETWEEN 1201 AND 2400
00006	SUM	SUMMATION VALUES
00007	MODE	MODAL VALUES
00008	MEDIAN	MEDIAN VALUES
00009	STD	STANDARD DEVIATION VALUES
00010	VARIANCE	VARIANCE VALUES
"""


stn_info <- read.csv("d:/data_discharge/station_list.csv")
parameterCd <- c("00045","00060","62856","00065")

tbl_fmt<-data.frame("agency_cd"=character(1),"site_no"=character(1),"Date"=as.Date("2024-01-01", format = "%Y-%m-%d"),
                    "X_00060_00003"=numeric(1),"X_00060_00003_cd"=character(1),"X_00060_00001"=numeric(1),"X_00060_00001_cd"=character(1),
                    "X_..2.._00060_00003"=numeric(1),"X_..2.._00060_00003_cd"=character(1),
                    "X_AUX.GAGE_00060_00003"=numeric(1),"X_AUX.GAGE_00060_00003_cd"=character(1),"X_AUX.GAGE_00060_00001"=numeric(1),"X_AUX.GAGE_00060_00001_cd"=character(1),
                    "X_00065_00003"=numeric(1),"X_00065_00003_cd"=character(1),"X_00065_00001"=numeric(1),"X_00065_00001_cd"=character(1),
                    "X_Upstream.Gage.Height_00065_00003"=numeric(1),"X_Upstream.Gage.Height_00065_00003_cd"=character(1),"X_Upstream.Gage.Height_00065_00001"=numeric(1),"X_Upstream.Gage.Height_00065_00001_cd"=character(1),
                    "X_Downstream.Gage.Height_00065_00001"=numeric(1),"X_Downstream.Gage.Height_00065_00001_cd"=character(1),
                    "X_Upstream.Bridge_00065_00003"=numeric(1),"X_Upstream.Bridge_00065_00003_cd"=character(1),
                    "X_.from.Radar._00065_00003"=numeric(1),"X_.from.Radar._00065_00003_cd"=character(1),"X_.from.Radar._00065_00001"=numeric(1),"X_.from.Radar._00065_00001_cd"=character(1),
                    "X_Seaward_00065_00001"=numeric(1),"X_Seaward_00065_00001_cd"=character(1),"X_Landward_00065_00001"=numeric(1),"X_Landward_00065_00001_cd"=character(1),
                    "X_..2.._00065_00003"=numeric(1),"X_..2.._00065_00003_cd"=character(1), "X_..2.._00065_00001"=numeric(1),"X_..2.._00065_00001_cd"=character(1)
) # end of tbl_fmt

for (i in 1:nrow(stn_info)){
#for (i in c(21)){
  siteNumbers <- ifelse(nchar(stn_info$STAID[i])==7,paste("0",stn_info$STAID[i],sep=""),stn_info$STAID[i])
  
  tbl<-readNWISdv(
    siteNumbers,
    parameterCd,
    startDate = "",
    endDate = "",
    statCd = c("00003","00001","00009")
  )
  
  if(nrow(tbl)!=0){tbl_fmt <- bind_rows(tbl_fmt,tbl)}
  
  # if(c("dateTime") %in% colnames(tbl)){
  #   print(i)
  # }
  
  # if(i==1&nrow(tbl)!=0){
  #   col_names <- colnames(tbl)
  # }else{
  # if(nrow(tbl)!=0){col_names <- append(col_names,colnames(tbl))}
  # }
  #print(paste("ncol",ncol(tbl),"i",i))
  #print(colnames(tbl))
}

tbl_fmt<-tbl_fmt[2:nrow(tbl_fmt),]  
rownames(tbl_fmt)<-1:nrow(tbl_fmt)
tbl_fmt$site_no <- as.factor(tbl_fmt$site_no)

summary(tbl_fmt)

tbl_fmt2<-tbl_fmt

tbl_fmt2$X_00060_00003[!is.na(tbl_fmt2["X_..2.._00060_00003"])]<-tbl_fmt2[!is.na(tbl_fmt2["X_..2.._00060_00003"]),"X_..2.._00060_00003"]
tbl_fmt2$X_00060_00003_cd[!is.na(tbl_fmt2["X_..2.._00060_00003_cd"])]<-tbl_fmt2[!is.na(tbl_fmt2["X_..2.._00060_00003_cd"]),"X_..2.._00060_00003_cd"]

## A little bit number of NA, between 471 and 497, but I am not sure that replace NA with X_Upstream.Gage.Height
#tbl_fmt2$X_00065_00003[!is.na(tbl_fmt2["X_Upstream.Gage.Height_00065_00003"])]<-tbl_fmt2[!is.na(tbl_fmt2["X_Upstream.Gage.Height_00065_00003"]),"X_Upstream.Gage.Height_00065_00003"]
#hist(tbl_fmt2$X_00065_00003[!is.na(tbl_fmt2["X_Upstream.Gage.Height_00065_00003"])])
#hist(tbl_fmt2[!is.na(tbl_fmt2["X_Upstream.Gage.Height_00065_00003"]),"X_Upstream.Gage.Height_00065_00003"])

## 00001 Statistics has lots of NAs so there is meaningless to do replacement.
#tbl_fmt2$X_00065_00001[!is.na(tbl_fmt2["X_Upstream.Gage.Height_00065_00001"])]<-tbl_fmt2[!is.na(tbl_fmt2["X_Upstream.Gage.Height_00065_00001"]),"X_Upstream.Gage.Height_00065_00001"]

tbl_fmt2$X_00065_00003[!is.na(tbl_fmt2["X_.from.Radar._00065_00003"])]<-tbl_fmt2[!is.na(tbl_fmt2["X_.from.Radar._00065_00003"]),"X_.from.Radar._00065_00003"]
tbl_fmt2$X_00065_00003_cd[!is.na(tbl_fmt2["X_.from.Radar._00065_00003_cd"])]<-tbl_fmt2[!is.na(tbl_fmt2["X_.from.Radar._00065_00003_cd"]),"X_.from.Radar._00065_00003_cd"]

## A little bit number of NA, between 40 and 98, but I am not sure that replace NA with X_..2.._00065_00003
tbl_fmt2$X_00065_00003[!is.na(tbl_fmt2["X_..2.._00065_00003"])]<-tbl_fmt2[!is.na(tbl_fmt2["X_..2.._00065_00003"]),"X_..2.._00065_00003"]

## Set columns names
colnames(tbl_fmt2)[4] <- "Discharge_avg"
colnames(tbl_fmt2)[6] <- "Discharge_max"
colnames(tbl_fmt2)[14] <- "Height_avg"
colnames(tbl_fmt2)[16] <- "Height_max"

tbl_fmt2$month <- format(tbl_fmt2$Date, "%m")
tbl_fmt2$year <- format(tbl_fmt2$Date, "%Y")

#save(tbl_fmt2,file="d:/data_discharge/tbl_fmt2.rdata")
####################################################################
library(dplyr)
load("d:/data_discharge/tbl_fmt2.rdata")

tbl_fmt3<-tbl_fmt2[,c(2,3,38,39,4,6,14,16)]
tbl_fmt3$year<-as.integer(tbl_fmt3$year)
tbl_fmt3<-tbl_fmt3[order(tbl_fmt3$site_no,tbl_fmt3$Date),]
tbl_fmt3_2002<-tbl_fmt3[tbl_fmt3$year>=2002,]

site_95qt<-aggregate(tbl_fmt3$Discharge_avg,by=list(tbl_fmt3$site_no),FUN=quantile,probs=0.95,na.rm=T)
colnames(site_95qt)<-c("site_no","qt95pct")

NA_site<-site_95qt[is.na(site_95qt$qt95pct),]$site_no
tbl_fmt3<-tbl_fmt3[!tbl_fmt3$site_no%in%NA_site,]

chk_over95pct_df<- tbl_fmt3[NULL,]
for (site_i in unique(tbl_fmt3$site_no)){
  chk_over95pct_chunk<-tbl_fmt3[tbl_fmt3$site_no==site_i,]
  chk_over95pct_chunk$Discharge_over95pct <- ifelse(chk_over95pct_chunk$Discharge_avg > site_95qt[site_95qt$site_no==site_i,]$qt95pct,1,0)
  chk_over95pct_df<-rbind(chk_over95pct_df,chk_over95pct_chunk)
}

cnt_year_site<-aggregate(chk_over95pct_df$Discharge_over95pct,by=list(chk_over95pct_df$year,chk_over95pct_df$site_no),FUN=sum)
colnames(cnt_year_site)<-c("year","site_no","freq_over95")

library(tidyr)
cnt_year_site_wide<-pivot_wider(cnt_year_site[order(cnt_year_site$year),], names_from = "year", values_from="freq_over95" )
summary(cnt_year_site_wide)
#######################################################################
### After 2002 ####
tbl_fmt3<-tbl_fmt2[,c(2,3,38,39,4,6,14,16)]
tbl_fmt3$year<-as.integer(tbl_fmt3$year)
tbl_fmt3_2002<-tbl_fmt3[tbl_fmt3$year>=2002,]

site_95qt_2002<-aggregate(tbl_fmt3_2002$Discharge_avg,by=list(tbl_fmt3_2002$site_no),FUN=quantile,probs=0.95,na.rm=T)
colnames(site_95qt_2002)<-c("site_no","qt95pct")
NA_site_2002<-site_95qt_2002[is.na(site_95qt_2002$qt95pct),]$site_no
tbl_fmt3_2002<-tbl_fmt3_2002[!tbl_fmt3_2002$site_no%in%NA_site_2002,]

chk_over95pct_df_2002<- tbl_fmt3_2002[NULL,]
for (site_i in unique(tbl_fmt3_2002$site_no)){
  chk_over95pct_chunk_2002<-tbl_fmt3_2002[tbl_fmt3_2002$site_no==site_i,]
  chk_over95pct_chunk_2002$Discharge_over95pct <- ifelse(chk_over95pct_chunk_2002$Discharge_avg > site_95qt_2002[site_95qt_2002$site_no==site_i,]$qt95pct,1,0)
  chk_over95pct_df_2002<-rbind(chk_over95pct_df_2002,chk_over95pct_chunk_2002)
}

cnt_year_site_2002<-aggregate(chk_over95pct_df_2002$Discharge_over95pct,by=list(chk_over95pct_df_2002$year,chk_over95pct_df_2002$site_no),FUN=sum)
colnames(cnt_year_site_2002)<-c("year","site_no","freq_over95")

library(tidyr)
cnt_year_site_wide_2002<-pivot_wider(cnt_year_site_2002[order(cnt_year_site_2002$year),], names_from = "year", values_from="freq_over95" )
summary(cnt_year_site_wide_2002)

#write.csv(cnt_year_site_wide_2002,"d:/data_discharge/Site_records_over95pct_quantile.csv",row.names=F)
site_freq_clean<-read.csv("d:/data_discharge/Site_records_over95pct_quantile - Copy.csv",na.strings="-999")


cbind(site_freq_clean$site_no,rowMeans(site_freq_clean[,2:24],na.rm=T))

# Draw boxplot
library(tidyverse)
library(ggplot2)
colnames(site_freq_clean)[2:24]<-2002:2024
df_long <- site_freq_clean %>% pivot_longer(cols=c(colnames(site_freq_clean)[2:24]),names_to="Year",values_to="Frequency")
ggplot(df_long,aes(x=Year,y=Frequency))+geom_boxplot()+theme_minimal()


#######################################################################
# Merge predicted Freq into a table
library(sf)
pred_pt_list<-list.files(path="d:/data_discharge/krig_pt",pattern=".shp$",full.names = T)
y<-2002
for (file_elem in pred_pt_list){
  if(file_elem==pred_pt_list[1]){
    df_elem<-st_read(file_elem)[,c("geoid1","Predicted")]
    df_elem$Predicted<-round(df_elem$Predicted,0)
    colnames(df_elem)[2]<-y
    df<-df_elem
    }
  else{
    df_elem<-st_read(file_elem)[,c("geoid1","Predicted")]
    df_elem$Predicted<-round(df_elem$Predicted,0)
    colnames(df_elem)[2]<-y
    df<-left_join(df,st_drop_geometry(df_elem),by=join_by("geoid1"))
  }
  y<-y+1
}

# Organize flood chance
flood_df<-st_read("d:/data_discharge/HarrisCounty_floodway_3types_Tracts.shp")
flood_geoidf<-data.frame("geoid1"=unique(st_drop_geometry(flood_df$geoid1)))
flood_geoidf$floodProb<-1
geoid_filter<-unique(st_drop_geometry(flood_df[flood_df$ZONE_SUBTY==unique(flood_df$ZONE_SUBTY)[2],"geoid1"]))
flood_geoidf[flood_geoidf$geoid1%in%geoid_filter$geoid1,"floodProb"]<-2
geoid_filter<-unique(st_drop_geometry(flood_df[flood_df$ZONE_SUBTY==unique(flood_df$ZONE_SUBTY)[3],"geoid1"]))
flood_geoidf[flood_geoidf$geoid1%in%geoid_filter$geoid1,"floodProb"]<-3

flood_geoidf$floodProb<-factor(flood_geoidf$floodProb,levels=0:3)
summary(flood_geoidf)

# Organize whole data into a Harris County
Harris_df_orig <- st_read("d:/data_discharge/HarrisCounty_tract_WGS84.shp")
Harris_df<-Harris_df_orig[,c("geoid1")]
Harris_df<-left_join(Harris_df,flood_geoidf,by=join_by("geoid1"))
Harris_df[is.na(Harris_df$floodProb),"floodProb"]<-0

Harris_df<-left_join(Harris_df,st_drop_geometry(df),by=join_by("geoid1"))
Harris_df <- Harris_df %>%  mutate(across(where(is.numeric), ~ifelse(. < 0, 0, .)))
summary(Harris_df)

Harris_df_Flood <- Harris_df %>% pivot_longer(cols=c(colnames(Harris_df)[3:25]),names_to="Year",values_to="FloodFreq")
Harris_df_Flood[is.na(Harris_df_Flood)]<-0


# Organize annual population data
library(tidycensus)
library(purrr)
#census_api_key("d190a30152d4b98b8ec3a328257381a7680ffd29",install=T)
# Function to fetch ACS data by year

get_population_by_year <- function(y) {
  sdf<-get_acs(
    geography = "tract",
    variables = c("B01003_001"),
    state = "TX",
    county = "Harris County",
    year = y,
    survey = "acs5",
    geometry = TRUE
  ) %>%
    rename(population = estimate) %>%
    mutate(
      year = y,
      geometry = st_make_valid(geometry),
      area_km2 = as.numeric(st_area(geometry))/1e6,
      density=population/area_km2
      )
  
  out_path <- file.path("d:/data_discharge/population",paste0("pop_tracts_",y,".shp"))
  st_write(sdf[c("GEOID","density")],out_path,delete_layer=T,quiet=T)
}

get_medinc_by_year <- function(y) {
  sdf<-get_acs(
    geography = "tract",
    variables = c("B19013_001"),
    state = "TX",
    county = "Harris County",
    year = y,
    survey = "acs5",
    geometry = TRUE
  ) %>%
    rename(medinc = estimate) %>%
    mutate(
      year = y
    )
  
  out_path <- file.path("d:/data_discharge/medinc",paste0("medinc_tracts_",y,".shp"))
  st_write(sdf[c("GEOID","medinc")],out_path,delete_layer=T,quiet=T)
}

for (y in 2009:2023){
  #get_population_by_year(y)
  #get_medinc_by_year(y)
}


#st_write(df_2023["GEOID"],"d:/data_discharge/population/GEOMtracts_2023.shp",delete_layer=T,quiet=T)

#######################################################################
# Merge into Spatial data
library(sf)
library(tigris)

med_f_list<-list.files(path="d:/data_discharge/medinc/medinc_calculate",pattern=".shp$",full.names = T)
y<-2009
for(med_elem in med_f_list){
  if(med_elem==med_f_list[1]){
    elem_df<-st_read(med_elem)[c("GEOID","MEAN_medin")]  
    colnames(elem_df)[2]<-y
  }else{
    elem<-st_drop_geometry(st_read(med_elem)[c("GEOID","MEAN_medin")])
    colnames(elem)[2]<-y
    elem_df<-left_join(elem_df,elem,by=join_by("GEOID"))
  }
  y<-y+1
}
medinc_df<-elem_df
Harris_df_Medinc <- medinc_df %>% pivot_longer(cols=c(colnames(medinc_df)[2:16]),names_to="Year",values_to="Medinc")
summary(Harris_df_Medinc)



pop_f_list<-list.files(path="d:/data_discharge/population/population_calculate",pattern=".shp$",full.names = T)
y<-2009
for(med_elem in pop_f_list){
  if(med_elem==pop_f_list[1]){
    elem_df<-st_read(med_elem)[c("GEOID","SUM_W_pop")]  
    colnames(elem_df)[2]<-y
  }else{
    elem<-st_drop_geometry(st_read(med_elem)[c("GEOID","SUM_W_pop")])
    colnames(elem)[2]<-y
    elem_df<-left_join(elem_df,elem,by=join_by("GEOID"))
  }
  y<-y+1
}
pop_df<-elem_df
Harris_df_Pop <- pop_df %>% pivot_longer(cols=c(colnames(pop_df)[2:16]),names_to="Year",values_to="Pop")
summary(Harris_df_Pop)

colnames(Harris_df_Flood)[1]<-"GEOID"
Harris_df_all<-left_join(Harris_df_Flood,st_drop_geometry(Harris_df_Pop),by=c("GEOID","Year"))
Harris_df_all<-left_join(Harris_df_all,st_drop_geometry(Harris_df_Medinc),by=c("GEOID","Year"))

Harris_mod_df<-filter(Harris_df_all,Year >= 2009&Year <= 2023&Pop>1&Medinc>0)

Harris_mod_df<-Harris_mod_df%>%
  mutate(
    geometry = st_make_valid(geometry),
    area_km2 = as.numeric(st_area(geometry))/1e6,
    Popden=Pop/area_km2,
    Year = as.Date(paste0(Year,"-01-01")),
    GEOID = factor(GEOID)
  )

summary(Harris_mod_df)
###################################################################
## Modeling
# Poisson GLM (initial)
glm_p <- glm(FloodFreq ~ floodProb + Popden + Medinc, family = poisson(link="log"), data = Harris_mod_df)
summary(glm_p)
# Check overdispersion
dispersion_ratio <- sum(residuals(glm_p, type="pearson")^2) / df.residual(glm_p)
dispersion_ratio  # if >> 1, consider NB

#overdispersed, we switch to an NB model (e.g. via MASS::glm.nb). 
library(MASS)
glm_nb <- glm.nb(FloodFreq ~ floodProb + Popden + Medinc, data = Harris_mod_df)
summary(glm_nb)

#Using an offset can further adjust for exposure: 
#if flood counts are aggregated over areas of different population
#, including offset(log(Population)) yields models of flood rates per capita.

glm_nb2 <- glm.nb(FloodFreq ~ floodProb + Popden + Medinc + offset(log(Pop)), data = Harris_mod_df)
summary(glm_nb2)

#Incorporating FloodProb as Additive and Interaction Terms
# Negative binomial GLM with interactions
glm_nb_int <- glm.nb(FloodFreq ~ floodProb * Popden + floodProb * Medinc, data = Harris_mod_df)
summary(glm_nb_int)

# Compare additive vs interaction model
AIC(glm_nb, glm_nb_int)
anova(glm_nb, glm_nb_int, test="Chisq")  # LRT for nested models

#Random-Effects GLMM for Spatial Clustering
library(lme4)
glmer_mod <- glmer(FloodFreq ~ floodProb * Popden + floodProb * Medinc + 
                     (1 | area_km2) + (1 | Year),
                   family = poisson(link="log"), data = Harris_mod_df)
summary(glmer_mod)
# For NB: use glmmTMB
library(glmmTMB)
glmmTMB_mod <- glmmTMB(FloodFreq ~ floodProb * Popden + floodProb * Medinc + 
                         (1 | area_km2) + (1 | Year),
                       family = nbinom2(link="log"), data = Harris_mod_df)
summary(glmmTMB_mod)

##CAR Models for Spatial Autocorrelation (Neighbour-Based)
# Define adjacency matrix for tracts:
# Make sure Year is a factor (or ordered)
Harris_mod_df$Year_f <- as.integer(format(Harris_mod_df$Year, "%Y"))
Harris_mod_df$GEOID_int <- as.integer(factor(Harris_mod_df$GEOID))
range(Harris_mod_df$GEOID_int)  # Should be from 1 to length(unique(GEOID))

library(spdep)
# Ensure geometry is valid
Harris_mod_df <- sf::st_make_valid(Harris_mod_df)
# Get neighbor structure from polygon data
neighbors <- poly2nb(Harris_mod_df,queen=F)
nb2INLA("harris.adj", neighbors)

# Fit a BYM model (Besag + independent) for spatial random effect
library(INLA)

formula <- FloodFreq ~ floodProb * Popden + floodProb * Medinc +
  f(GEOID_int, model = "bym", graph = "harris.adj") +
  f(Year_f, model = "ar1")

result <- inla(
  formula,
  family = "nbinomial",
  data = Harris_mod_df,
  control.compute = list(dic = TRUE, waic = TRUE),
  control.inla = list(strategy = "simplified.laplace")
)
summary(result)

# Temporal Components
# Adding year as random effect in glmmTMB
glmmTMB_mod2 <- glmmTMB(FloodFreq ~ floodProb + Popden + Medinc + (1|area_km2) + (1|Year),
                        family=nbinom2, data=Harris_mod_df)
summary(glmmTMB_mod2)
# Or AR1 within areas:
# Create a spatial unit/grouping ID if not already available
Harris_mod_df$AreaID <- as.factor(Harris_mod_df$GEOID)  # or another ID
library(glmmTMB)
glmmTMB_mod <- glmmTMB(
  FloodFreq ~ floodProb + Popden + Medinc + (1 | AreaID) + ar1(Year_f + 0 | AreaID),
  family = nbinom2,
  data = Harris_mod_df
)
summary(glmmTMB_mod3)
#####################################################
# Second Stage

# Poisson GLM
model_pois <- glm(FloodFreq ~ floodProb + Popden + Medinc, 
                  data = Harris_mod_df, family = poisson)
# Check overdispersion (ratio of residual deviance to df)
dispersion_ratio <- model_pois$deviance / model_pois$df.residual

# Negative Binomial GLM (if overdispersed)
library(MASS)
model_nb <- glm.nb(FloodFreq ~ floodProb + Popden + Medinc, data = Harris_mod_df)
AIC(model_pois, model_nb)  # compare AICs


library(DHARMa)
sim_res <- simulateResiduals(model_nb)
testOverdispersion(sim_res)

# Transform and scale predictors
Harris_mod_df$logPopden <- log(Harris_mod_df$Popden + 1)         # +1 if zeros possible
Harris_mod_df$logMedInc <- log(Harris_mod_df$Medinc)             # log income
Harris_mod_df$scaled_logPopden <- scale(Harris_mod_df$logPopden) # center and scale
Harris_mod_df$scaled_logMedInc <- scale(Harris_mod_df$logMedInc)
Harris_mod_df$floodProb <- relevel(factor(Harris_mod_df$floodProb),
                                ref = "0")              # set baseline level


# Model 1 - NBGLM
model_nb <- glm.nb(FloodFreq ~ floodProb + scaled_logPopden + scaled_logMedInc, data = Harris_mod_df)
AIC(model_pois, model_nb)  # compare AICs
summary(model_nb)

# Model - NBOFFSET
glm_nb2 <- glm.nb(FloodFreq ~ floodProb + scaled_logPopden + scaled_logMedInc + offset(log(Pop)), data = Harris_mod_df)
summary(glm_nb2)

# Mode 2 - NBINT
glm_nb_int <- glm.nb(FloodFreq ~ floodProb * scaled_logPopden + floodProb * scaled_logMedInc, data = Harris_mod_df)
summary(glm_nb_int)

# Model 3 - NBTMB
model_tmb <- glmmTMB(FloodFreq ~ floodProb + scaled_logPopden + scaled_logMedInc,
                     data = Harris_mod_df, family = nbinom2)
summary(model_tmb)

##Use Mixed Models for Spatial/Temporal Effects
library(glmmTMB)
# Create spatial coordinate factor and dummy group
latlong<-st_coordinates(st_centroid(Harris_mod_df))
Harris_mod_df$pos <- numFactor(latlong[,2], latlong[,1])
Harris_mod_df$group <- factor(1)  # all data in one group (dummy factor)

# Model 4- Spatial NB
# Fit glmmTMB with spatial exponential covariance and (optional) year random effect
model_spatial <- glmmTMB(FloodFreq ~ floodProb + scaled_logPopden + scaled_logMedInc 
                         + (1|Year) + exp(pos + 0 | group),
                         data = Harris_mod_df, family = nbinom2)
re_with_sd <- ranef(model_spatial, condVar = TRUE)

# Year random effects with SD
year_df <- as.data.frame(re_with_sd$cond$Year)
year_df$Year <- rownames(year_df)

# Spatial random effects
spatial_df <- as.data.frame(re_with_sd$cond$group)
spatial_df$pos_id <- as.integer(rownames(spatial_df))

exp(year_df$`(Intercept)`)  # Relative rate by year
exp(spatial_df$`(Intercept)`)  # Relative rate by location

# Visualize Year
library(ggplot2)

year_effects <- as.data.frame(re$cond$Year)
year_effects$Year <- as.character(2009:2023)

ggplot(year_effects, aes(x = Year, y = `(Intercept)`)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Year Random Effects", y = "Effect (log-scale)", x = "Year")

# VIsualize SPatial
spatial_effects <- as.data.frame(re$cond$group)
spatial_effects$obs_id <- as.integer(rownames(spatial_effects))


# Add back to original data (make sure row order matches or use an ID)
write.csv(unlist(c(as.vector(re$cond$group))),"d:/data_discharge/spatialeffect.csv")








##Resolving glmmTMB Convergence and NA/NaN Issues

# Fit glmmTMB on scaled data
model_tmb <- glmmTMB(FloodFreq ~ floodProb + scaled_logPopden + scaled_logMedInc,
                     data = Harris_mod_df, family = nbinom2)
summary(model_tmb)

# Alternative way
final_model <- glmmTMB(
  FloodFreq ~ floodProb + scaled_logPopden + scaled_logMedInc + (1|Year) + exp(pos + 0 | group),
  data = Harris_mod_df, family = nbinom2,
  control = glmmTMBControl(optimizer=optim, optArgs=list(method="BFGS"))
)
summary(final_model)

####################################################################
# Third Final Sets


summary(model_spatial)

###################################################################
library(dplyr)
load("d:/data_discharge/tbl_fmt2.rdata")

tbl_fmt2_23 <- tbl_fmt2 %>% filter(Date >= as.Date("2023-01-01") & Date <= as.Date("2023-12-31"))
summary(tbl_fmt2_23)

tbl_23_Height <- tbl_fmt2_23[,c("site_no","Date","month","Height_avg")]

tbl_23_Height<-na.omit(tbl_23_Height)
agg_tbl_23_Height <- tbl_23_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))

# Calculate Diff(Height)
tbl_fmt2_Height<- tbl_fmt2[,c("site_no","Date","year","month","Height_avg")]
tbl_fmt2_Height<- na.omit(tbl_fmt2_Height)
tbl_fmt2_Height <- tbl_fmt2_Height %>% group_by(site_no) %>% arrange(Date) %>% mutate(Height_diff = c(NA,diff(Height_avg)), Day_diff = c(NA,as.numeric(diff(Date))), RC_Height = Height_diff/Day_diff) %>% ungroup()

# Calculate annual flood series
tbl_fmt2_Height_ann_flood <- tbl_fmt2_Height %>% group_by(year,site_no) %>% summarise(Max_ann_height = max(Height_avg)) %>% ungroup()
tbl_fmt2_Height <- tbl_fmt2_Height %>% left_join(tbl_fmt2_Height_ann_flood, by=c("year","site_no"))

# Calculate Diff(Discharge)
tbl_fmt2_Discharge<- tbl_fmt2[,c("site_no","Date","year","month","Discharge_avg")]
tbl_fmt2_Discharge<- na.omit(tbl_fmt2_Discharge)
tbl_fmt2_Discharge<- tbl_fmt2_Discharge %>% group_by(site_no) %>% arrange(Date) %>% mutate(Discharge_diff = c(NA,diff(Discharge_avg)), Day_diff = c(NA,as.numeric(diff(Date))), RC_Discharge = Discharge_diff/Day_diff) %>% ungroup()

# Calculate annual flood series
tbl_fmt2_Disc_ann_flood <- tbl_fmt2_Discharge %>% group_by(year,site_no) %>% summarise(Max_ann_discharge = max(Discharge_avg)) %>% ungroup()
tbl_fmt2_Discharge <- tbl_fmt2_Discharge %>% left_join(tbl_fmt2_Disc_ann_flood, by=c("year","site_no"))

# Merge two df into one (leave records with whole information)
tbl_fmt2_flood <- tbl_fmt2_Discharge %>% inner_join(tbl_fmt2_Height, by=c("site_no","Date"))
tbl_fmt2_flood <- tbl_fmt2_flood[,c("site_no","Date","year.x","month.x","Discharge_avg","Discharge_diff","Height_avg","Height_diff","RC_Height","Max_ann_discharge","Max_ann_height")]
tbl_fmt2_flood$RC_Rating <- tbl_fmt2_flood$Discharge_diff/tbl_fmt2_flood$RC_Height

# Extract the most discharge in a year by site_no
#tbl_fmt2_ann_most_flood <- tbl_fmt2_flood %>% filter(Discharge_avg == Max_ann_discharge & Date <= as.Date("2023-12-31"))
tbl_fmt2_ann_most_flood <- tbl_fmt2_flood %>% filter(Discharge_avg == Max_ann_discharge)
tbl_fmt2_ann_most_flood <- tbl_fmt2_ann_most_flood %>% group_by(site_no) %>% arrange(site_no,desc(year.x)) %>% mutate(year_diff=c(NA,diff(as.numeric(year.x)))) %>% ungroup()

# Extract recent info available
site_no_2024_avail <- tbl_fmt2_ann_most_flood %>% filter(is.na(year_diff) & year.x=="2024")
unique(site_no_2024_avail$site_no)

tbl_fmt2_ann_most_flood_recent <- tbl_fmt2_ann_most_flood[tbl_fmt2_ann_most_flood$site_no %in%unique(site_no_2024_avail$site_no),]
tbl_fmt2_ann_most_flood_recent <- tbl_fmt2_ann_most_flood_recent %>% filter(is.na(year_diff)|(year_diff!=0&year_diff>=-3))
tbl_fmt2_ann_most_flood_recent <- tbl_fmt2_ann_most_flood_recent %>% group_by(site_no) %>% arrange(site_no,desc(Discharge_avg)) %>% mutate(Rank_ann = rank(-Discharge_avg,ties.method = "first")) %>% ungroup()

# Count how many records per site_no
site_record_cnt <- tbl_fmt2_ann_most_flood_recent %>% group_by(site_no) %>% summarise(yr_cnt = n())
tbl_fmt2_ann_most_flood_recent <- tbl_fmt2_ann_most_flood_recent %>% left_join(site_record_cnt, by=c("site_no"))

# Calculate recurrence interval
tbl_fmt2_ann_most_flood_recent <- tbl_fmt2_ann_most_flood_recent %>% arrange(site_no,year.x,)%>% mutate(Recur_Intv_all = (yr_cnt+1)/Rank_ann)

# Deprecate since decide to use 5 yrs moving average
#tbl_fmt2_ann_most_flood_recent_5yr <-tbl_fmt2_ann_most_flood_recent %>% mutate(period=cut(as.numeric(year.x),breaks=c(seq(2024,1991,by=-5),1991),include.lowest=T,right=T))
#tbl_fmt2_ann_most_flood_recent_5yr <- tbl_fmt2_ann_most_flood_recent_5yr %>% group_by(site_no,period) %>% arrange(site_no, period, desc(Discharge_avg)) %>% mutate(Rank_5yr = rank(-Discharge_avg, ties.method = "first")) %>% ungroup() # Recurrence Interval for 5 years period
#tbl_fmt2_ann_most_flood_recent_5yr <- tbl_fmt2_ann_most_flood_recent_5yr %>% group_by(site_no,period) %>% mutate(n_5yr = n(),Recur_Intv_5yr=(n_5yr+1)/Rank_5yr) %>% ungroup() # Recurrence Interval for 5 years period
#grp_mean_recur_5yrs <- tbl_fmt2_ann_most_flood_recent_5yr %>% group_by(site_no,period) %>% summarize(Recur_Intv_5yrAVG = mean(Recur_Intv_all,na.rm=T)) %>% ungroup()

# Calculate 5 years moving average
tbl_fmt2_ann_most_flood_recent_5ma <-tbl_fmt2_ann_most_flood_recent %>% group_by(site_no) %>% arrange(site_no,year.x)%>% mutate(ma5_Recur_Intv = rollmean(Recur_Intv_all,5,fill=NA,align="right")) %>% ungroup()
tbl_fmt2_ann_most_flood_recent_5ma <-tbl_fmt2_ann_most_flood_recent_5ma %>% group_by(site_no) %>% arrange(site_no,year.x)%>% mutate(ma5_discharge = rollmean(Max_ann_discharge,5,fill=NA,align="right")) %>% ungroup()
tbl_fmt2_ann_most_flood_recent_5ma <- tbl_fmt2_ann_most_flood_recent_5ma %>% group_by(site_no) %>% arrange(site_no,year.x)%>% mutate(msd5_discharge = rollapply(Max_ann_discharge,width=5,FUN=sd,fill=NA,align="right")) %>% ungroup()
tbl_fmt2_ann_most_flood_recent_5ma <- tbl_fmt2_ann_most_flood_recent_5ma %>% group_by(site_no) %>% arrange(site_no,year.x)%>% mutate(cvm5_discharge = (msd5_discharge/ma5_discharge)*100) %>% ungroup()
tbl_fmt2_ann_most_flood_recent_5ma <- tbl_fmt2_ann_most_flood_recent_5ma %>% group_by(site_no) %>% arrange(site_no,year.x)%>% mutate(mr5_discharge = rollapply(Max_ann_discharge,width=5,FUN=function(x) max(x)-min(x),fill=NA,align="right")) %>% ungroup()



### Find Peak Gage Height based on Flood history in Harris County

# 1994/10 Hurricane Rosa (Height: 2 stations, Discharge: 29 stations)
tbl_fmt2_oct94<-tbl_fmt2 %>% filter(Date >= as.Date("1994-10-01")& Date <= as.Date("1994-10-31"))
tbl_oct94_Height <- tbl_fmt2_oct94[,c("site_no","Date","month","Height_avg")]
agg_tbl_oct94_Height <- tbl_oct94_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_oct94_Height<-na.omit(agg_tbl_oct94_Height)
agg_tbl_oct94_Height$year <- "1994"

tbl_oct94_Discharge <- tbl_fmt2_oct94[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_oct94_Discharge <- tbl_oct94_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_oct94_Discharge<-na.omit(agg_tbl_oct94_Discharge)
agg_tbl_oct94_Discharge$year <- "1994"

# 1998/09~10 Tropical Storms (Height: 45 stations, Discharge: 26 stations)
tbl_fmt2_sepoct98<-tbl_fmt2 %>% filter(Date >= as.Date("1998-09-01")& Date <= as.Date("1998-10-31"))
tbl_sepoct98_Height <- tbl_fmt2_sepoct98[,c("site_no","Date","month","Height_avg")]
agg_tbl_sepoct98_Height <- tbl_sepoct98_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_sepoct98_Height<-na.omit(agg_tbl_sepoct98_Height)
agg_tbl_sepoct98_Height$year <- "1998"
agg_tbl_sepoct98_Height <- agg_tbl_sepoct98_Height %>% filter(sd == max(sd)) # Leave higher sd record(=month)

tbl_sepoct98_Discharge <- tbl_fmt2_sepoct98[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_sepoct98_Discharge <- tbl_sepoct98_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_sepoct98_Discharge<-na.omit(agg_tbl_sepoct98_Discharge)
agg_tbl_sepoct98_Discharge$year <- "1998"
agg_tbl_sepoct98_Discharge <- agg_tbl_sepoct98_Discharge %>% filter(sd == max(sd)) # Leave higher sd record(=month)

# 2001/06 Tropical Storm Allison (Height: 48 stations, Discharge: 32 stations)
tbl_fmt2_jun01<-tbl_fmt2 %>% filter(Date >= as.Date("2001-06-01")& Date <= as.Date("2001-06-30"))
tbl_jun01_Height <- tbl_fmt2_jun01[,c("site_no","Date","month","Height_avg")]
agg_tbl_jun01_Height <- tbl_jun01_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_jun01_Height<-na.omit(agg_tbl_jun01_Height)
agg_tbl_jun01_Height$year <- "2001"

tbl_jun01_Discharge <- tbl_fmt2_jun01[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_jun01_Discharge <- tbl_jun01_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_jun01_Discharge<-na.omit(agg_tbl_jun01_Discharge)
agg_tbl_jun01_Discharge$year <- "2001"

# 2002/10 (Not in history of Harris County Flood)

# 2006/06 Thunder Storm (Height: 48 stations, Discharge: 32 stations)
tbl_fmt2_jun06<-tbl_fmt2 %>% filter(Date >= as.Date("2001-06-01")& Date <= as.Date("2001-06-30"))
tbl_jun06_Height <- tbl_fmt2_jun06[,c("site_no","Date","month","Height_avg")]
agg_tbl_jun06_Height <- tbl_jun06_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_jun06_Height<-na.omit(agg_tbl_jun06_Height)
agg_tbl_jun06_Height$year <- "2006"

tbl_jun06_Discharge <- tbl_fmt2_jun06[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_jun06_Discharge <- tbl_jun06_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_jun06_Discharge<-na.omit(agg_tbl_jun06_Discharge)
agg_tbl_jun06_Discharge$year <- "2006"

# 2008/09 Hurricane Ike (Height: 57 stations, Discharge: 48 stations)
tbl_fmt2_sep08<-tbl_fmt2 %>% filter(Date >= as.Date("2008-09-01")& Date <= as.Date("2008-09-30"))
tbl_sep08_Height <- tbl_fmt2_sep08[,c("site_no","Date","month","Height_avg")]
agg_tbl_sep08_Height <- tbl_sep08_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_sep08_Height<-na.omit(agg_tbl_sep08_Height)
agg_tbl_sep08_Height$year <- "2008"

tbl_sep08_Discharge <- tbl_fmt2_sep08[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_sep08_Discharge <- tbl_sep08_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_sep08_Discharge<-na.omit(agg_tbl_sep08_Discharge)
agg_tbl_sep08_Discharge$year <- "2008"

# 2009/04 Slow moving thunderstorm (Height:58 stations, Discharge:48 stations)

tbl_fmt2_apr09<-tbl_fmt2 %>% filter(Date >= as.Date("2009-04-01")& Date <= as.Date("2009-04-30"))
tbl_apr09_Height <- tbl_fmt2_apr09[,c("site_no","Date","month","Height_avg")]
agg_tbl_apr09_Height <- tbl_apr09_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_apr09_Height<-na.omit(agg_tbl_apr09_Height)
agg_tbl_apr09_Height$year <- "2009"

tbl_apr09_Discharge <- tbl_fmt2_apr09[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_apr09_Discharge <- tbl_apr09_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_apr09_Discharge<-na.omit(agg_tbl_apr09_Discharge)
agg_tbl_apr09_Discharge$year <- "2009"

# 2012/07 Heavy rainfall (Height: 60 stations, Discharge: 49 stations)

tbl_fmt2_jul12<-tbl_fmt2 %>% filter(Date >= as.Date("2012-07-01")& Date <= as.Date("2012-07-31"))
tbl_jul12_Height <- tbl_fmt2_jul12[,c("site_no","Date","month","Height_avg")]
agg_tbl_jul12_Height <- tbl_jul12_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_jul12_Height<-na.omit(agg_tbl_jul12_Height)
agg_tbl_jul12_Height$year <- "2012"

tbl_jul12_Discharge <- tbl_fmt2_jul12[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_jul12_Discharge <- tbl_jul12_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_jul12_Discharge<-na.omit(agg_tbl_jul12_Discharge)
agg_tbl_jul12_Discharge$year <- "2012"

# 2014/08 Heavy rainfall (Height: 60 stations, Discharge: 50 stations)

tbl_fmt2_aug14<-tbl_fmt2 %>% filter(Date >= as.Date("2014-08-01")& Date <= as.Date("2014-08-31"))
tbl_aug14_Height <- tbl_fmt2_aug14[,c("site_no","Date","month","Height_avg")]
agg_tbl_aug14_Height <- tbl_aug14_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_aug14_Height<-na.omit(agg_tbl_aug14_Height)
agg_tbl_aug14_Height$year <- "2014"

tbl_aug14_Discharge <- tbl_fmt2_aug14[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_aug14_Discharge <- tbl_aug14_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_aug14_Discharge<-na.omit(agg_tbl_aug14_Discharge)
agg_tbl_aug14_Discharge$year <- "2014"

# 2015/05 Heavy rainfall (Height: 58 stations, Discharge: 51 stations)

tbl_fmt2_may15<-tbl_fmt2 %>% filter(Date >= as.Date("2015-05-01")& Date <= as.Date("2015-05-31"))
tbl_may15_Height <- tbl_fmt2_may15[,c("site_no","Date","month","Height_avg")]
agg_tbl_may15_Height <- tbl_may15_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_may15_Height<-na.omit(agg_tbl_may15_Height)
agg_tbl_may15_Height$year <- "2015"

tbl_may15_Discharge <- tbl_fmt2_may15[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_may15_Discharge <- tbl_may15_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_may15_Discharge<-na.omit(agg_tbl_may15_Discharge)
agg_tbl_may15_Discharge$year <- "2015"

# 2015/10 Heavy rainfall (Height: 61 stations, Discharge: 52 stations)

tbl_fmt2_oct15<-tbl_fmt2 %>% filter(Date >= as.Date("2015-10-01")& Date <= as.Date("2015-10-31"))
tbl_oct15_Height <- tbl_fmt2_oct15[,c("site_no","Date","month","Height_avg")]
agg_tbl_oct15_Height <- tbl_oct15_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_oct15_Height<-na.omit(agg_tbl_oct15_Height)
agg_tbl_oct15_Height$year <- "2015"

tbl_oct15_Discharge <- tbl_fmt2_oct15[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_oct15_Discharge <- tbl_oct15_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_oct15_Discharge<-na.omit(agg_tbl_oct15_Discharge)
agg_tbl_oct15_Discharge$year <- "2015"

# 2016/04 Heavy rainfall (height: 61 stations, discharge: 52 stations)

tbl_fmt2_apr16<-tbl_fmt2 %>% filter(Date >= as.Date("2016-04-01")& Date <= as.Date("2016-04-30"))
tbl_apr16_Height <- tbl_fmt2_apr16[,c("site_no","Date","month","Height_avg")]
agg_tbl_apr16_Height <- tbl_apr16_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_apr16_Height<-na.omit(agg_tbl_apr16_Height)
agg_tbl_apr16_Height$year <- "2016"

tbl_apr16_Discharge <- tbl_fmt2_apr16[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_apr16_Discharge <- tbl_apr16_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_apr16_Discharge<-na.omit(agg_tbl_apr16_Discharge)
agg_tbl_apr16_Discharge$year <- "2016"

# 2017/08 Hurricane Harvey (Height: 49 stations, Discharge: 53 stations)

tbl_fmt2_aug17<-tbl_fmt2 %>% filter(Date >= as.Date("2017-08-01")& Date <= as.Date("2017-08-31"))
tbl_aug17_Height <- tbl_fmt2_aug17[,c("site_no","Date","month","Height_avg")]
agg_tbl_aug17_Height <- tbl_aug17_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_aug17_Height<-na.omit(agg_tbl_aug17_Height)
agg_tbl_aug17_Height$year <- "2017"

tbl_aug17_Discharge <- tbl_fmt2_aug17[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_aug17_Discharge <- tbl_aug17_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_aug17_Discharge<-na.omit(agg_tbl_aug17_Discharge)
agg_tbl_aug17_Discharge$year <- "2017"

# 2019/09  Tropical storm, Imelda (Height: 58 Stations, Discharge: 56 stations)

tbl_fmt2_sep19<-tbl_fmt2 %>% filter(Date >= as.Date("2019-09-01")& Date <= as.Date("2019-09-30"))
tbl_sep19_Height <- tbl_fmt2_sep19[,c("site_no","Date","month","Height_avg")]
agg_tbl_sep19_Height <- tbl_sep19_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_sep19_Height<-na.omit(agg_tbl_sep19_Height)
agg_tbl_sep19_Height$year <- "2019"

tbl_sep19_Discharge <- tbl_fmt2_sep19[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_sep19_Discharge <- tbl_sep19_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_sep19_Discharge<-na.omit(agg_tbl_sep19_Discharge)
agg_tbl_sep19_Discharge$year <- "2019"

# 2020/09 Tropical storm, Beta (Height: 67 stations, Discharge: 56 stations)

tbl_fmt2_sep20<-tbl_fmt2 %>% filter(Date >= as.Date("2020-09-01")& Date <= as.Date("2020-09-30"))
tbl_sep20_Height <- tbl_fmt2_sep20[,c("site_no","Date","month","Height_avg")]
agg_tbl_sep20_Height <- tbl_sep20_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_sep20_Height<-na.omit(agg_tbl_sep20_Height)
agg_tbl_sep20_Height$year <- "2020"

tbl_sep20_Discharge <- tbl_fmt2_sep20[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_sep20_Discharge <- tbl_sep20_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_sep20_Discharge<-na.omit(agg_tbl_sep20_Discharge)
agg_tbl_sep20_Discharge$year <- "2020"


# 2024/07 Hurricane Beryl (Height: 86 stations, Discharge: 57 stations)

tbl_fmt2_jul24<-tbl_fmt2 %>% filter(Date >= as.Date("2024-07-01")& Date <= as.Date("2024-07-31"))
tbl_jul24_Height <- tbl_fmt2_jul24[,c("site_no","Date","month","Height_avg")]
agg_tbl_jul24_Height <- tbl_jul24_Height %>% group_by(site_no, month) %>% summarise (mean = mean(Height_avg),min=min(Height_avg),max=max(Height_avg),sd=sd(Height_avg))
agg_tbl_jul24_Height<-na.omit(agg_tbl_jul24_Height)
agg_tbl_jul24_Height$year <- "2024"

tbl_jul24_Discharge <- tbl_fmt2_jul24[,c("site_no","Date","month","Discharge_avg")]
agg_tbl_jul24_Discharge <- tbl_jul24_Discharge %>% group_by(site_no, month) %>% summarise (mean = mean(Discharge_avg),min=min(Discharge_avg),max=max(Discharge_avg),sd=sd(Discharge_avg))
agg_tbl_jul24_Discharge<-na.omit(agg_tbl_jul24_Discharge)
agg_tbl_jul24_Discharge$year <- "2024"

# 
Height_agg_list<-ls()[grepl("^agg_tbl_.*_Height$",ls())]
Height_agg_list<-Height_agg_list[2:length(Height_agg_list)]
Discharge_agg_list<-ls()[grepl("^agg_tbl_.*_Discharge$",ls())]

