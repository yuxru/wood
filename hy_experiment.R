your_folder <- "C:/Users/12532/Documents/GitHub/wood"
# replace with your own forcing data path:
path.forcing <- paste0(your_folder,"/ssp126.csv")
source(paste0(your_folder,"/DH-model/R/run_DH_model.R"))
load(paste0(your_folder,"/DH-model/data/DH_model_ins.rda"))
Forcing      <- read.csv(path.forcing, head = TRUE)

M_idx <- which(Forcing$Location == "Malmö")
#plot(Forcing[M_idx,]$Temp, type="l",ylim=c(-50,30))
Malmö_clim <- Forcing[M_idx,]

idx <- which(Forcing$Year >= 2090)

head(Forcing[idx,])
tail(Forcing[idx,])


##Plot the site climate over a timeperiod of your choosing (all years, first years vs last years, policy-relevant time-periods), at a resolution of your choosig (aggregated annual, monthly, daily) for your site.
# Think here already of the task Santa has given you. What would be relevant timeperiods/resolutions to explore and why?
## For the presentation/ assessment, do a quick introduction about the location, climate today, how the relevant climate variables will change in the future


# Check what parameters the model is sensitive to, and think about why:
### BASELINE RUNS:
idx_bl <- 1:(6*53)                  # 2015-2020 baseline

a     <- -0.1753                    # Pretzsch et al. 2015, Picea abies (d in cm, h in m)
alpha <-  0.9113




Malmö <-  run_DH_model(Tair = Malmö_clim$Temp[idx_bl],
                       Rw        =  Malmö_clim$W[idx_bl],
                       Rw_vol    = FALSE,
                       Cpool     =  Malmö_clim$Cpool[idx_bl],
                       params    =   DH_model_ins$Parameters$best,
                       week = Malmö_clim$Week[idx_bl],
                       year = Malmö_clim$Year[idx_bl],
                       DH_plot = TRUE)


plot(cumsum(Malmö$Incr*2), col = Malmö$years-2014,ylab= "Cumulative increment (mm)")# *2 from radius to diameter # Incr: in mm 





params_update<-DH_model_ins$Parameters$best
params_update[1:4] <- c(5, 0.4, 0.73, 0.10)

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
plot(cumsum(Malmö$Incr*2), col = Malmö$years-2014,ylab= "Cumulative increment (mm)")# *2 from radius to diameter # Incr: in mm 



a     <- -0.1753
alpha <-  0.9113

calc_height <- function(incr_mm) {
  cum_diam_mm <- cumsum(incr_mm * 2)      
  cum_diam_cm <- cum_diam_mm / 10
  height_m    <- exp(a) * (cum_diam_cm ^ alpha) 
  return(height_m)
}


H_baseline <- calc_height(Malmö$Incr)
cat("2015-2020 tree hieght baseline:", tail(H_baseline, 1), "m\n")



run_period <- function(clim_data, start_year, duration_years = 6, params) {
  end_year <- start_year + duration_years - 1
  idx <- which(clim_data$Year >= start_year & clim_data$Year <= end_year)
  
  out <- run_DH_model(
    Tair    = clim_data$Temp[idx],
    Rw      = clim_data$W[idx],
    Rw_vol  = FALSE,
    Cpool   = clim_data$Cpool[idx],
    params  = params,
    week    = clim_data$Week[idx],
    year    = clim_data$Year[idx],
    DH_plot = FALSE 
  )
  
  out$Height_m <- calc_height(out$Incr)
  out$Cum_Diam_mm <- cumsum(out$Incr * 2)
  return(out)
}


# 3.  (baseline vs 2050s vs 2090s)
res_2015 <- run_period(Malmö_clim, 2015, 6, params_update)
res_2050 <- run_period(Malmö_clim, 2050, 6, params_update)
res_2090 <- run_period(Malmö_clim, 2090, 6, params_update)
par(mfrow = c(1, 1), mar = c(5.1, 4.1, 4.1, 2.1))
# Curves showing the tree growth
plot(res_2015$Height_m, type = "l", lwd = 2, col = "black",
     ylim = c(0, 2.5), xlab = "Weeks (6 years)", ylab = "Tree Height (m)",
     main = "Malmö Christmas Tree Growth under SSP1-2.6")
lines(res_2050$Height_m, lwd = 2, col = "blue")
lines(res_2090$Height_m, lwd = 2, col = "red")
abline(h = 1.5, lty = 2, col = "darkgreen") 
legend("topleft", legend = c("2015-2020 (Baseline)", "2050-2055", "2090-2095", "Target (1.5m)"),
       col = c("black", "blue", "red", "darkgreen"), lwd = 2, lty = c(1, 1, 1, 2))


# 4. calculate the time spent to reach 1.5m each years
start_years <- 2015:2094
years_to_target <- numeric(length(start_years))
final_height_6yr <- numeric(length(start_years))

for (i in seq_along(start_years)) {
  yr <- start_years[i]
  sim <- run_period(Malmö_clim, yr, 6, params_update)
  final_height_6yr[i] <- tail(sim$Height_m, 1)
  
  # find the week that tree height reach 1.5m
  reach_idx <- which(sim$Height_m >= 1.5)[1]
  years_to_target[i] <- ifelse(is.na(reach_idx), NA, reach_idx / 52)
}

# Plot tree height change in 6 years
par(mfrow = c(2, 1), mar = c(4, 4, 2, 1))
plot(start_years, final_height_6yr, type = "l", col = "forestgreen", lwd = 2,
     xlab = "Planting Year", ylab = "Height after 6 yrs (m)",
     main = "6-Year Tree Height Trend (2015-2094)")
abline(h = 1.5, lty = 2, col = "red")

plot(start_years, years_to_target, type = "l", col = "darkorange", lwd = 2,
     xlab = "Planting Year", ylab = "Years to reach 1.5m",
     main = "Rotation Length needed to reach 1.5m")
abline(h = 6, lty = 2, col = "red")
par(mfrow = c(1, 1))








