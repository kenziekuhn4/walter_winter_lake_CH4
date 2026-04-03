
#Winter diffusive emissions from ice-covered lakes
#Script for scaling winter lake fluxes across the Arctic-boreal domain
#Results are presented in Walter Anthony et al. (submitted to Nature Geosci.)
#Code adapted from work by Kuhn et al. 2025 Nature Climate Change
#Adapted by McKenzie Kuhn 
#March 2026

#all required datafiles below can be found at 
# https://github.com/kenziekuhn4/bawldCH4_scaling

#loading the required packages

library(ggplot2)   # for general plotting
library(rgdal)     # R wrapper around GDAL/OGR
library(sf)        #for simple features 
library(tidyverse)
require(rgdal)
library(ggpubr)
library(maptools)
if (!require(gpclib)) install.packages("gpclib", type="source")
library(maps)


#reading in the datafile. Borea-Arctic Wetland and Laked Dataset Landcover model 
#with land cover distributions
#Datafile from Olefeldt et al. 2021 ESSD

shape = read.csv("bawld_full_lakes.csv", header = TRUE)
head(shape)



#reading in a base shape file to build upon 
#base shape file is the BAWLD-CH4 Map from Kuhh et al. 2025
#shape file can be downloaded from
#Zenodo under " Gridded product of methane emissions from
#Boreal-Arctic wetlands and lakes" by Kuhn et al (DOI 10.5281/zenodo.14991410) 

map <- read_sf("Kuhn_BAWLD_CH4_map.shp")


#calculating lake areas from the gridded product

LAL_P = shape$LAL/100
MPL_P = shape$MPL/100
MYL_P = shape$MYL/100
MGL_P = shape$MGL/100
SPL_P = shape$SPL/100
SYL_P = shape$SYL/100
SGL_P = shape$SGL/100

LAL_area= shape$Shape_Area*LAL_P
MPL_area= shape$Shape_Area*MPL_P
MYL_area= shape$Shape_Area*MYL_P
MGL_area= shape$Shape_Area*MGL_P
SPL_area= shape$Shape_Area*SPL_P
SYL_area= shape$Shape_Area*SYL_P
SGL_area= shape$Shape_Area*SGL_P

LAL_km = sum(LAL_area)/1000000/1000000
MPL_km =sum(MPL_area)/1000000/1000000
MYL_km =sum(MYL_area)/1000000/1000000
MGL_km =sum(MGL_area)/1000000/1000000
SPL_km =sum(SPL_area)/1000000/1000000
SYL_km =sum(SYL_area)/1000000/1000000
SGL_km =sum(SGL_area)/1000000/1000000

total_a = (LAL_km+MPL_km+MYL_km+MGL_km+SPL_km+SYL_km +SGL_km)
total_a # 1.44


#Winter diffusive flux estimates from ice-covered lakes
#Flux values represent the averages from chamber measurements
#from difference lake classes throughout Alaska
#Measurements were collected by Katey Walter Anthony and colleagues


df= read.csv("bawld_full_lakes.csv", header = TRUE)


#Determine the number of ice-cover days in each grid cell by subtracting
#the number of ice-free days from the number of days in a year


df$Ice_days = 365 - df$IFD

head(df)

#Below we calculate the total winter diffusive emission from lakes
#in Teragrams per year

# original chamber flux units are mg CH4 m-2 d-1 


### Central estimate winter emission
MPL_winter = (sum(0.16*MPL_P*df$Ice_days*shape$Shape_Area))*1e-15
MPL_winter 
MYL_winter = (sum(47.07*MYL_P*df$Ice_days*shape$Shape_Area))*1e-15
MYL_winter 
MGL_winter  = (sum(0.16*MGL_P*df$Ice_days*shape$Shape_Area))*1e-15
MGL_winter 
SPL_winter = (sum(36.17*SPL_P*df$Ice_days*shape$Shape_Area))*1e-15
SPL_winter 
SGL_winter  = (sum(0.93*SGL_P*df$Ice_days*shape$Shape_Area))*1e-15
SGL_winter 
SYL_winter  = (sum(122.41*SYL_P*df$Ice_days*shape$Shape_Area))*1e-15
SYL_winter 
LAL_winter  = (sum(0.04*LAL_P*df$Ice_days*shape$Shape_Area))*1e-15
LAL_winter 


total_winter = sum(MPL_winter, MYL_winter, MGL_winter, SPL_winter, SGL_winter, 
                   SYL_winter, LAL_winter)
total_winter

### low flux estimate winter emission
MPL_winter_lf = (sum((0.16-(0.16*0.4))*MPL_P*df$Ice_days*shape$Shape_Area))*1e-15
MPL_winter_lf 
MYL_winter_lf = (sum((47.07-(47.07*.4))*MYL_P*df$Ice_days*shape$Shape_Area))*1e-15
MYL_winter_lf 
MGL_winter_lf  = (sum((0.16-(1.96*0.10))*MGL_P*df$Ice_days*shape$Shape_Area))*1e-15
MGL_winter_lf 
SPL_winter_lf = (sum((36.17-(1.96*20.95))*SPL_P*df$Ice_days*shape$Shape_Area))*1e-15
SPL_winter_lf 
SGL_winter_lf  = (sum((0.93-(1.96*.65))*SGL_P*df$Ice_days*shape$Shape_Area))*1e-15
SGL_winter_lf 
SYL_winter_lf  = (sum((122.41-(1.95*50.15))*SYL_P*df$Ice_days*shape$Shape_Area))*1e-15
SYL_winter_lf 
LAL_winter_lf  = (sum((0.04-(0.04*.4))*LAL_P*df$Ice_days*shape$Shape_Area))*1e-15
LAL_winter_lf 



### High flux estimate winter emission
MPL_winter_hf = (sum((0.16+(0.16*0.4))*MPL_P*df$Ice_days*shape$Shape_Area))*1e-15
MPL_winter_hf 
MYL_winter_hf = (sum((47.07+(47.07*.4))*MYL_P*df$Ice_days*shape$Shape_Area))*1e-15
MYL_winter_hf 
MGL_winter_hf  = (sum((0.16+(1.96*0.10))*MGL_P*df$Ice_days*shape$Shape_Area))*1e-15
MGL_winter_hf 
SPL_winter_hf = (sum((36.17+(1.96*20.95))*SPL_P*df$Ice_days*shape$Shape_Area))*1e-15
SPL_winter_hf 
SGL_winter_hf  = (sum((0.93+(1.96*.65))*SGL_P*df$Ice_days*shape$Shape_Area))*1e-15
SGL_winter_hf 
SYL_winter_hf  = (sum((122.41+(1.95*50.15))*SYL_P*df$Ice_days*shape$Shape_Area))*1e-15
SYL_winter_hf 
LAL_winter_hf  = (sum((0.04+(0.04*.4))*LAL_P*df$Ice_days*shape$Shape_Area))*1e-15
LAL_winter_hf 


## low area winter emissions 

MPL_winter_L = (sum(0.16*MPL_P_L*df$Ice_days*shape$Shape_Area))*1e-15
MPL_winter_L 
MYL_winter_L = (sum(47.07*MYL_P_L*df$Ice_days*shape$Shape_Area))*1e-15
MYL_winter_L 
MGL_winter_L = (sum(0.16*MGL_P_L*df$Ice_days*shape$Shape_Area))*1e-15
MGL_winter_L 
SPL_winter_L = (sum(36.17*SPL_P_L*df$Ice_days*shape$Shape_Area))*1e-15
SPL_winter_L 
SGL_winter_L  = (sum(0.93*SGL_P_L*df$Ice_days*shape$Shape_Area))*1e-15
SGL_winter_L 
SYL_winter_L  = (sum(122.41*SYL_P_L*df$Ice_days*shape$Shape_Area))*1e-15
SYL_winter_L 
LAL_winter_L  = (sum(0.04*LAL_P_L*df$Ice_days*shape$Shape_Area))*1e-15
LAL_winter_L 


#high area winter emissions

MPL_winter_H = (sum(0.16*MPL_P_H*df$Ice_days*shape$Shape_Area))*1e-15
MPL_winter_H 
MYL_winter_H = (sum(47.07*MYL_P_H*df$Ice_days*shape$Shape_Area))*1e-15
MYL_winter_H 
MGL_winter_H  = (sum(0.16*MGL_P_H*df$Ice_days*shape$Shape_Area))*1e-15
MGL_winter_H 
SPL_winter_H = (sum(36.17*SPL_P_H*df$Ice_days*shape$Shape_Area))*1e-15
SPL_winter_H 
SGL_winter_H  = (sum(0.93*SGL_P_H*df$Ice_days*shape$Shape_Area))*1e-15
SGL_winter_H 
SYL_winter_H  = (sum(122.41*SYL_P_H*df$Ice_days*shape$Shape_Area))*1e-15
SYL_winter_H 
LAL_winter_H  = (sum(0.04*LAL_P_H*df$Ice_days*shape$Shape_Area))*1e-15
LAL_winter_H 



#MAP


#determine the total winter emissions per grid cell for each lake type 
# units are in g CH4 per m2-1 year-1


shape$MPL_w = (((0.16*MPL_P*df$Ice_days*shape$Shape_Area)))*1e-3/
  shape$Shape_Area

shape$MYL_w = 
  (((47.07*MYL_P*df$Ice_days*shape$Shape_Area)))*1e-3/
  shape$Shape_Area

shape$MGL_w  = (((0.16*MGL_P*df$Ice_days*shape$Shape_Area)))*1e-3/
  shape$Shape_Area

shape$SPL_w = (((36.17*SPL_P*df$Ice_days*shape$Shape_Area)))*1e-3/
  shape$Shape_Area


shape$SGL_w  = (((0.93*SGL_P*df$Ice_days*shape$Shape_Area)))*1e-15/
  shape$Shape_Area*1e12

shape$SYL_w  = (((122.41*SYL_P*df$Ice_days*shape$Shape_Area)))*1e-15/
  shape$Shape_Area*1e12

shape$LAL_w  = (((0.04*LAL_P*df$Ice_days*shape$Shape_Area)))*1e-15/
  shape$Shape_Area*1e12



## adding to the maps 

map$lake_w = shape$MPL_w + shape$MYL_w + shape$SYL_w + shape$SPL_w +
  shape$SGL_w + shape$SYL_w + shape$MGL_w + shape$LAL_w



#### Save map as shape file 
#### Final shape file will be available on Zenodo after peer review

st_write(map,"Walter_winter_CH4_map.shp")



#### Figure 6 

#datafile available in github folder 
#data for BAWLD lake classes comes from Kuhn et al. 2025 (Nature Clim. Change)
#winter emissions are from this study by Walter et al. 


lakes = read.csv("walter_winter_lake_emissions.csv")
head(lakes)


lakes$Class <- factor(lakes$Class, levels = c(
                                            "SPL","SYL","SGL","MPL","MYL","MGL","LAL","Winter"))

fig_6b <-ggplot(data=lakes, aes(x=Class, y=Tg_year, fill = Class)) +
  geom_bar(stat="identity", color = "black") + 
  scale_fill_manual(values = c(
    'grey40','grey40','grey40','grey40','grey40',
    'grey40','grey40','red4')) +
  theme_classic() + theme(legend.position = "none")  +
  geom_errorbar(aes(ymin=unc_low, ymax=unc_high), width=.3, size = .8, color = "black") + ylim(0,5)

fig_6b


