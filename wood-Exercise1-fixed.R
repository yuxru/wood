# Exercise I: learn more about the drivers of wood formation
# BERN03 course
# Lund University
# Annemarie Eckes-Shephard

#############################################################
#load model and parameters, as well as example data:
# Aim: get familiar with the mechanics of the model (should have watched a movie about this already, so you should be familiar with this)

library(dplyr) # install the package if necessary, it is used later for easier data handling

# change this folder to your own local folder:
your_folder <- "/Users/cookcook/Documents/LundUniversity/BERN03/wood/DH-model/"

# load the function
source(paste0(your_folder,"/R/run_DH_model.R"))

#data and example forcing and parameters
load(paste0(your_folder,"/data/DH_model_ins.rda"))

#let's look at the default parameters and upper and lower range, eg useful for sensitivity analysis
DH_model_ins$Parameters

#forcing data example
head(DH_model_ins$Inputs_ABR_4years)

#show forcing dynamics for the first year:
par(mfrow=c(3,1))
plot(DH_model_ins$Inputs_ABR_4years$week[1:52],DH_model_ins$Inputs_ABR_4years$Tair[1:52],ylab="Temperature [*C]",xlab="Weeks of year 2007",type="l")
#abline(h = DH_model_ins$Parameters$best[1],col="grey") # Tmin
plot(DH_model_ins$Inputs_ABR_4years$week[1:52],DH_model_ins$Inputs_ABR_4years$SW[1:52],ylab="Relative soil moisture [-]",xlab="Weeks of year 2007",type="l",ylim=c(0,1))
#abline(h = DH_model_ins$Parameters$best[2],col="grey") #Rwmin
#available non-structural carbohydrates that can be incorporated into woody biomass at any given week:
plot(DH_model_ins$Inputs_ABR_4years$week[1:52],DH_model_ins$Inputs_ABR_4years$Cpool[1:52],ylab="Available carbon [KgC]",xlab="Weeks of year 2007",type="l")


#run the model:
DH_out <-  run_DH_model(Tair  = DH_model_ins$Inputs_ABR_4years$Tair,
                        Rw        =  DH_model_ins$Inputs_ABR_4years$SW,
                        Rw_vol    = FALSE,
                        Cpool     =  DH_model_ins$Inputs_ABR_4years$Cpool,
                        params    =   DH_model_ins$Parameters$best,
                        week = DH_model_ins$Inputs_ABR_4years$week,
                        year = DH_model_ins$Inputs_ABR_4years$year.datetime.,
                        DH_plot = TRUE)

##################################################################
#Input- uncertainty analysis:
#Aim: how the model responds to changes in forcing input, also in concert with parameters of the model.

# Check what input variables the model is sensitive to and think about why:

# I have prepared an example on changing input temperature:

#prepare collection of model output:
i=1
for(tm in c(0,0.1,0.2,2,5,9,20,100)){# try temperature modifiers. I am adding this to every day corresponds to mean annual increase of tm. 
# Normally this increase in mean temp would probably be distributed a bit differntly in a year, but just to exemplify.
  
  
  DH_out <-  run_DH_model(Tair  = DH_model_ins$Inputs_ABR_4years$Tair+tm,
                             Rw        =  DH_model_ins$Inputs_ABR_4years$SW,
                             Rw_vol    = FALSE,
                             Cpool     =  DH_model_ins$Inputs_ABR_4years$Cpool,
                             params    =   DH_model_ins$Parameters$best,
                             week = DH_model_ins$Inputs_ABR_4years$week,
                             year = DH_model_ins$Inputs_ABR_4years$year.datetime.,
                             DH_plot = FALSE) # set true if you want the model output plotted
 
  
  #some post-processing to get TRW, MeanWD and maxWD:
  tmp <- DH_out %>% group_by(years) %>% summarise(TRW = sum(Incr),meanWD=mean(Dens,na.rm = TRUE),maxWD=max(Dens,na.rm = TRUE),Ncells = sum(Nr))
  tmp$tm <- tm
  if(i==1){
    final <- tmp 
  }else{
    final <- rbind(final,tmp)
  }
    
  # next index
  i=i+1
}


#prepare plot:
par(mfrow=c(1,1))
plot(1:8,rep(50,8),col="white",ylim=c(0,20),ylab="TRW")

i=1
for(tm in c(0,0.1,0.2,2,5,9,20,100)){
  points(rep(i,length(final[which(final$tm ==tm),]$TRW)),final[which(final$tm ==tm),]$TRW,col=i)
  i=i+1
}

# [Q] Why is there no TRW-response for our temperature modifier tm = 100?
#############################################################



#############################################################
# In the above example, I increased temperature. 
# Now, step-wise decrease water content
# [Q] What impact does this have on the variables MXD and TRW?







#############################################################



#############################################################
#parameter - sensitivity analysis:
# OAT = one at a time sensitivity analysis
# Aim: Learn how different model outputs are sensitive to the parameters used. 
# get a better understanding of the interplay between these parameters and
# climate-reconstruction -relevant tree observations such as maximum density or tree ring width.

# Can be helpful to know which way the model responds to a given parameter's increase or decrease,
# in case one needs to calibrate the model output to fit the 1.5m 6 year criterion during the
# baseline period run for Project III.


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
DH_model_ins$Parameters[1:2,]
parSel  <- c(1:2)
refPars <- DH_model_ins$Parameters
par(mfrow=c(2,3))
for (i in 1:length(parSel)) plotOATSensitivity_DH(i,refPars,steps=100)  #parSel = c(1,3,9:12)

# [Q] why is maximum density insensitive to Tmin?
# [Q] why is maximum density insensitive to values of Rwmin below 0.5?

#############################################################


















