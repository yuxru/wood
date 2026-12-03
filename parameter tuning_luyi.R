# Fixed Tmin=5 and do other parameters' sensitivity test




# Modify Tmin
DH_model_ins$Parameters["Tmin","best"] <- 5
DH_model_ins$Parameters["Tmin","lower"] <- 2.5
DH_model_ins$Parameters["Tmin","upper"] <- 7.5

DH_model_ins$Parameters

#run this function, to load it into your work environment
plotOATSensitivity_DH <- function(n,refPars,steps = 100, ...){
  dimensions <- data.frame(min=c(0,0,0,0,0),max=c(85,1.9,3.5,40,14))   ## data frame with upper and lower dimensions for plotting on the same plot
  
  # refPars (3 columns (best, upper, lower), one row for each parameter) and parSel(numbers of parameters as sequence) previously defined
  lowS = refPars$lower[parSel] 
  upS = refPars$upper[parSel]
  parSen <- seq(lowS[n], upS[n], length.out=steps) ## sequence of values covering range between lower and upper parameter values
  refPar <- refPars$best[parSel]
  
  # prepare dataframe to collect the results in:
  result <- data.frame(parameter = parSen, cells = rep(NA,steps), max_dens = rep(NA,steps),ring_with = rep(NA,steps))
  
  # run sensitivity analysis:
  for (i in 1:steps){
    parS <- refPar # the best estimate parameter set
    parS[n] = parSen[i] # change the one parameter in the selected parameters
    # keep all 'best' parameters beside the one that shall be alterated and assessed through this function
    x = refPars$best
    x[parSel]= parS
    
    out <- run_DH_model(Tair      = DH_model_ins$Inputs_ABR_4years$Tair,
                        Rw        =  DH_model_ins$Inputs_ABR_4years$SW,
                        Rw_vol    = FALSE,
                        Cpool     =  DH_model_ins$Inputs_ABR_4years$Cpool,
                        params    =   x,
                        week = DH_model_ins$Inputs_ABR_4years$week,
                        year = DH_model_ins$Inputs_ABR_4years$year.datetime.,
                        dayl = NULL,
                        DH_plot = FALSE)
    
    
    #only extract output for year 2007:
    result[i,2]<- sum(out$Nr[1:53]) # cells
    result[i,3]<- max(na.omit(out$Dens[1:53])) #maximum density
    result[i,4]<- max(na.omit(out$Incr[1:53])) # ring_width
  }
  
  #plot result data frame
  
  for (j in 2:4) {
    
    plot(x = parSen , y = t(result[j]), type="l", col="red", ylab = colnames(result)[j])#, ylim = c(dimensions$min[j-1],dimensions$max[j-1]))#, ...) #, ylim = c(-7500, -7000)
    mtext(side = 3, rownames(refPars)[parSel][n],line=-2)
  }
}


# select the parameters you want to test. Here I am only selecting the parameters:

parSel  <- c(10)
refPars <- DH_model_ins$Parameters
par(mfrow=c(2,3))
for (i in 1:length(parSel)) plotOATSensitivity_DH(i,refPars,steps=100)  #parSel = c(1,3,9:12)

# Tune the parameters to calibrate tree height and radial density profile


your_folder <- "D:/SwedenStudy/BERN03/Project/Project_2/DH-model-main"
# replace with your own forcing data path:
path.forcing <- paste0(your_folder,"/ssp126.csv")
#path.forcing <- paste0(your_folder,"/ssp370.csv")
#path.forcing <- paste0(your_folder,your_folder/"ssp585.csv")

Forcing      <- read.csv(path.forcing, head = TRUE)

##########################################

#this is how one can subset for particular conditions in the dataframe
M_idx <- which(Forcing$Location == "Malmö")
#e.g. subset only Malmö climate forcing into a new dataframe object:
Malmö_clim <- Forcing[M_idx,]

#general subsetting:
idx <- which(Malmö_clim$Year >= 2015 & Malmö_clim$Year <=2020)

head(Malmö_clim[idx,])
tail(Malmö_clim[idx,])

idx_bl <- seq(1:(6*53)) # select indices to get 6 years (6*53 weeks) of forcing for baseline run

params_update <-   DH_model_ins$Parameters# Copy the original best parameters 

# Modify Tmin
params_update["D_n_max","best"] <- 0.73
params_update["b","best"] <- 0.1
params_update["D_m_max","best"] <- 0.45
params_update["delta","best"] <- 0.001
params_update

Malmö <-  run_DH_model(Tair = Malmö_clim$Temp[idx_bl],
                       Rw        =  Malmö_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Malmö_clim$Cpool[idx_bl],
                       params    =   params_update$best,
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
a=-0.1753
alpha=0.9113
h_log=a+alpha*log((max(cumsum(Malmö$Incr)*2)/10))
h=exp(h_log)
h

# Plot the radial density curve
# Check data structure
str(Malmö)

# Check simulated years
unique(Malmö$years)

# Check number of observations per year
table(Malmö$years)

# Check the first 20 observations
head(Malmö, 20)

# Summary of increment and density
summary(Malmö$Incr)
summary(Malmö$Dens)

# Number of zero increments
sum(Malmö$Incr == 0, na.rm = TRUE)

# Number of missing densities
sum(is.na(Malmö$Dens))

# Check observations where wood was formed
head(
  Malmö[Malmö$Incr > 0, ],
  20
)

# Calculate the relative position of the small increment
library(dplyr)

Malmö_profile <- Malmö %>%
  filter(Incr > 0, is.finite(Dens)) %>%
  arrange(years, weeks) %>%
  group_by(years) %>%
  mutate(
    ring_width = sum(Incr),
    relative_pos = (cumsum(Incr) - Incr / 2) / ring_width
  ) %>%
  ungroup()

# plot the radial density profile result
library(ggplot2)

ggplot(
  Malmö_profile %>% filter(years == 2015),
  aes(x = relative_pos, y = Dens)
) +
  geom_line(color = "red", linewidth = 0.8) +
  geom_point(color = "red", size = 1.5) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(
    title = "Simulated radial wood density profile (2015)",
    x = "Relative location within growth ring",
    y = "Wood density"
  ) +
  theme_classic()

