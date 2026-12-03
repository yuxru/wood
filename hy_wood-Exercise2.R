#Exercise in preparation for Project III
# BERN03 course
# Lund University
# Annemarie Eckes-Shephard
##########################################

# this example script assumes that you have the DH-model already installed, 
# and the climate data downloaded to a folder of your choosing

your_folder <- "C:/Users/12532/Documents/GitHub/wood/"
# load the function
source(paste0(your_folder,"DH-model/R/run_DH_model.R"))

#data and example forcing and parameters
load(paste0(your_folder,"DH-model/data/DH_model_ins.rda"))

# replace with your own forcing data path:
path.forcing <- paste0(your_folder,"ssp126.csv")
#path.forcing <- paste0(your_folder,ssp370.csv")
#path.forcing <- paste0(your_folder,your_folder/ssp585.csv")

Forcing      <- read.csv(path.forcing, head = TRUE)

##########################################

#this is how one can subset for particular conditions in the dataframe
M_idx <- which(Forcing$Location == "Malmö")
L_idx <- which(Forcing$Location == "Luleå")
H_idx <- which(Forcing$Location == "Härnösand")

#plot(Forcing[M_idx,]$Temp, type="l",ylim=c(-50,30))
#lines(Forcing[H_idx,]$Temp, type="l",col=2)
#lines(Forcing[L_idx,]$Temp, type="l",col=3)


#e.g. subset only Malmö climate forcing into a new dataframe object:
Malmö_clim <- Forcing[M_idx,]
#Luleå_clim <- 
#Härnösand_clim <- 

#general subsetting:
idx <- which(Forcing$Year >= 2090)

head(Forcing[idx,])
tail(Forcing[idx,])


##Plot the site climate over a timeperiod of your choosing (all years, first years vs last years, policy-relevant time-periods), at a resolution of your choosig (aggregated annual, monthly, daily) for your site.
# Think here already of the task Santa has given you. What would be relevant timeperiods/resolutions to explore and why?
## For the presentation/ assessment, do a quick introduction about the location, climate today, how the relevant climate variables will change in the future


# Check what parameters the model is sensitive to, and think about why:
### BASELINE RUNS:
## 6 years, 53 weeks:

idx_bl <- seq(1:(6*53)) # select indices to get 6 years (6*53 weeks) of forcing for baseline run


Malmö <-  run_DH_model(Tair = Malmö_clim$Temp[idx_bl],
                       Rw        =  Malmö_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Malmö_clim$Cpool[idx_bl],
                       params    =   DH_model_ins$Parameters$best,
                       week = Malmö_clim$Week[idx_bl],
                       year = Malmö_clim$Year[idx_bl],
                       DH_plot = TRUE)


plot(cumsum(Malmö$Incr*2), col = Malmö$years-2014,ylab= "Cumulative increment (mm)")# *2 from radius to diameter # Incr: in mm 
##########################################################################################




##########################################################################################
# OK, great,.. now we have a model that maybe runs for the baseline years 
# we want it to run. It outputs diameter, .. what now?

#Skim through publication 
#Pretzsch, H., Biber, P., Uhl, E., Dahlhausen, J., Rötzer, T., Caldentey, J.,
#Koike, T., Van Con, T., Chavanne, A., Seifert, T., Toit, B. D., Farnden, C.,
#& Pauleit, S. (2015). Crown size and growing space requirement of common
#tree species in urban centres, parks, and forests. Urban Forestry & Urban Greening, 
#14(3), 466–479. https://doi.org/10.1016/j.ufug.2015.04.006


#- find the equation and species relevant to "transforming" diameter to height.


##########################################################################################
###Malmö
#using the equation and the parameters you found, transform your Incr (cm) to height:
#parameters for a species sensible as Christmas tree.

#put the code and parameters you work out from the publication here.


#### Tree grows too much during baseline period: what parameters would be useful/sensible(!) to change, in order to obtain roughly 1.5 meter during the baseline period?
params_update<-DH_model_ins$Parameters$best
params_update[1:4] <- c(3.5, 0.6, 0.92, 0.10)

#rerun with updated parameters:
Malmö <-  run_DH_model(Tair = Malmö_clim$Temp[idx_bl],
                       Rw        =  Malmö_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Malmö_clim$Cpool[idx_bl],
                       params    =   params_update,
                       week = Malmö_clim$Week[idx_bl],
                       year = Malmö_clim$Year[idx_bl],
                       DH_plot = TRUE)

lines(cumsum(Malmö$Incr*2), col = Malmö$years-2014)# *2 from radius to diameter



#############################################
#### If the Tree still grows too much/little during baseline period. 
#change parameter more or turn to a different parameter. What else can be changed sensibly?
params_update <-   #put the updated parameter set here

Malmö <-  run_DH_model(Tair = Malmö_clim$Temp[idx_bl],
                       Rw        =  Malmö_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Malmö_clim$Cpool[idx_bl],
                       params    =   params_update,
                       week = Malmö_clim$Week[idx_bl],
                       year = Malmö_clim$Year[idx_bl],
                       DH_plot = TRUE)

plot(cumsum(Malmö$Incr*2), col = Malmö$years-2014)# *2 from radius to diameter



##########################################################################################
###Luleå
#using the equation and the parameters you found, transform your Incr (cm) to height:
#parameters for a species sensible as Christmas tree.

#put the code and parameters you work out from the publication here.



#### Tree grows too much or little during baseline period: what parameters would be useful/sensible(!) to change, in order to obtain roughly 1.5 meter during the baseline period?
params_update <-  #put the updated parameter set here

#rerun with updated parameters:
Luleå <-  run_DH_model(Tair = Luleå_clim$Temp[idx_bl],
                       Rw        =  Luleå_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Luleå_clim$Cpool[idx_bl],
                       params    =   params_update,
                       week = Luleå_clim$Week[idx_bl],
                       year = Luleå_clim$Year[idx_bl],
                       DH_plot = TRUE)

# add to your reference parameter graph to see the difference:
lines(cumsum(Luleå$Incr*2), col = Luleå$years-2014)# *2 from radius to diameter



#############################################
#### If the Tree still grows too much/little during baseline period. 
#change parameter more or turn to a different parameter. What else can be changed sensibly?
  
Luleå <-  run_DH_model(Tair = Luleå_clim$Temp[idx_bl],
                       Rw        =  Luleå_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Luleå_clim$Cpool[idx_bl],
                       params    =   params_update,
                       week = Luleå_clim$Week[idx_bl],
                       year = Luleå_clim$Year[idx_bl],
                       DH_plot = TRUE)

plot(cumsum(Luleå$Incr*2), col = Luleå$years-2014)# *2 from radius to diameter




##########################################################################################
###Härnösand
#using the equation and the parameters you found, transform your Incr (cm) to height:
#parameters for a species sensible as Christmas tree.

#put the code and parameters you work out from the publication here.



#### Tree grows too much or little during baseline period: what parameters would be useful/sensible(!) to change, in order to obtain roughly 1.5 meter during the baseline period?
params_update <-  #put the updated parameter set here
  

#rerun with updated parameters:
Härnösand <-  run_DH_model(Tair = Härnösand_clim$Temp[idx_bl],
                       Rw        =  Härnösand_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Härnösand_clim$Cpool[idx_bl],
                       params    =   params_update,
                       week = Härnösand_clim$Week[idx_bl],
                       year = Härnösand_clim$Year[idx_bl],
                       DH_plot = TRUE)

lines(cumsum(Härnösand$Incr*2), col = Härnösand$years-2014)# *2 from radius to diameter




#############################################
#### If the Tree still grows too much/little during baseline period. 
#change parameter more or turn to a different parameter. What else can be changed sensibly?

Härnösand <-  run_DH_model(Tair = Härnösand_clim$Temp[idx_bl],
                       Rw        =  Härnösand_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Härnösand_clim$Cpool[idx_bl],
                       params    =   params_update,
                       week = Härnösand_clim$Week[idx_bl],
                       year = Härnösand_clim$Year[idx_bl],
                       DH_plot = TRUE)

plot(cumsum(Härnösand$Incr*2), col = Härnösand$years-2014)# *2 from radius to diameter



##some quick questions you could answer -- they. may not be relevant to the impact assessment, but they get you an understanding of what may be possible with the data


#What does this baseline parameter set lead to at the end of the century for the different ssps?
idx_bl <- sort(4558-(0:(6*53))) # these are the last years in the timeseries

Härnösand <-  run_DH_model(Tair = Härnösand_clim$Temp[idx_bl],
                       Rw        =  Härnösand_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Härnösand_clim$Cpool[idx_bl],
                       params    =   params_update,
                       week = Härnösand_clim$Week[idx_bl],
                       year = Härnösand_clim$Year[idx_bl],
                       DH_plot = FALSE)

lines(cumsum(Härnösand$Incr*2), col = Härnösand$years-2014)# *2 from radius to diameter




#Ok, now that the baseline trees are set up, you can start with your project..








############################################################################################################
# graph used in lecture:

par(mfrow=c(3,1))
path.forcing <- "your_folder/ssp370.csv"
#path.forcing <- "your_folder/ssp585.csv"
Forcing      <- read.csv(path.forcing, head = TRUE)
ssp370agg_Year <- Forcing %>% group_by(Location,Year) %>%summarise(avTemp = mean(Temp))


#load another forcing data:
path.forcing <- "your_folder/ssp126.csv"
Forcing      <- read.csv(path.forcing, head = TRUE)
ssp126agg_Year <- Forcing %>% group_by(Location,Year) %>%summarise(avTemp = mean(Temp))


path.forcing <- "your_folder/ssp585.csv"
Forcing      <- read.csv(path.forcing, head = TRUE)
ssp585agg_Year <- Forcing %>% group_by(Location,Year) %>%summarise(avTemp = mean(Temp))


path.forcing <- "your_folder/ssp245.csv"
Forcing      <- read.csv(path.forcing, head = TRUE)
ssp245agg_Year <- Forcing %>% group_by(Location,Year) %>%summarise(avTemp = mean(Temp))



par(mfrow=c(3,1))

site="Luleå"
plot(ssp370agg_Year[which(ssp370agg_Year$Location==site),]$Year,ssp370agg_Year[which(ssp370agg_Year$Location==site),]$avTemp,type="l",col="red",ylim=c(0,15))
lines(ssp126agg_Year[which(ssp126agg_Year$Location==site),]$Year,ssp126agg_Year[which(ssp126agg_Year$Location==site),]$avTemp,type="l",col="green")
lines(ssp585agg_Year[which(ssp585agg_Year$Location==site),]$Year,ssp585agg_Year[which(ssp585agg_Year$Location==site),]$avTemp,type="l",col="purple")
lines(ssp245agg_Year[which(ssp245agg_Year$Location==site),]$Year,ssp245agg_Year[which(ssp245agg_Year$Location==site),]$avTemp,type="l",col="orange")

site="Härnösand"
plot(ssp370agg_Year[which(ssp370agg_Year$Location==site),]$Year,ssp370agg_Year[which(ssp370agg_Year$Location==site),]$avTemp,type="l",col="red",ylim=c(0,15))
lines(ssp126agg_Year[which(ssp126agg_Year$Location==site),]$Year,ssp126agg_Year[which(ssp126agg_Year$Location==site),]$avTemp,type="l",col="green")
lines(ssp585agg_Year[which(ssp585agg_Year$Location==site),]$Year,ssp585agg_Year[which(ssp585agg_Year$Location==site),]$avTemp,type="l",col="purple")
lines(ssp245agg_Year[which(ssp245agg_Year$Location==site),]$Year,ssp245agg_Year[which(ssp245agg_Year$Location==site),]$avTemp,type="l",col="orange")


site="Malmö"
plot(ssp370agg_Year[which(ssp370agg_Year$Location==site),]$Year,ssp370agg_Year[which(ssp370agg_Year$Location==site),]$avTemp,type="l",col="red",ylim=c(0,15),xlim=c(2015,2050))
lines(ssp126agg_Year[which(ssp126agg_Year$Location==site),]$Year,ssp126agg_Year[which(ssp126agg_Year$Location==site),]$avTemp,type="l",col="green")
lines(ssp585agg_Year[which(ssp585agg_Year$Location==site),]$Year,ssp585agg_Year[which(ssp585agg_Year$Location==site),]$avTemp,type="l",col="purple")
lines(ssp245agg_Year[which(ssp245agg_Year$Location==site),]$Year,ssp245agg_Year[which(ssp245agg_Year$Location==site),]$avTemp,type="l",col="orange")


legend(legend=c("ssp126/rcp2.6","ssp245/rcp4.5","ssp370/rcp7","ssp595/rcp8.5"),fill=c("green","orange","red","purple"),"bottomleft")

