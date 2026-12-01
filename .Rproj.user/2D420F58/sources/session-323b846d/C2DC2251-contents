your_folder <- "/Users/cookcook/Documents/LundUniversity/BERN03/wood/DH-model/"
# replace with your own forcing data path:
path.forcing <- paste0(your_folder,"ssp370.csv")
source(paste0(your_folder,"/R/run_DH_model.R"))
load(paste0(your_folder,"/data/DH_model_ins.rda"))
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
list_T <- c(1.5, 2, 2.5, 3, 3.5)

a     <- -0.1753                    # Pretzsch et al. 2015, Picea abies (d in cm, h in m)
alpha <-  0.9113

results <- data.frame()
heights <- list()

for (Tm in list_T) {
  params    <- DH_model_ins$Parameters$best   # fresh copy of the default parameters
  params[1] <- Tm                              # Tmin is parameter no. 1
  
  out <- run_DH_model(Tair    = Malmö_clim$Temp[idx_bl],
                      Rw      = Malmö_clim$W[idx_bl],
                      Rw_vol  = FALSE,
                      Cpool   = Malmö_clim$Cpool[idx_bl],
                      params  = params,
                      week    = Malmö_clim$Week[idx_bl],
                      year    = Malmö_clim$Year[idx_bl],
                      DH_plot = FALSE)
  
  d_cm <- cumsum(out$Incr * 2) / 10            # radius (mm) -> diameter (cm)
  h_m  <- exp(a + alpha * log(d_cm))           # diameter -> height (m)
  heights[[as.character(Tm)]] <- h_m
  
  results <- rbind(results, data.frame(
    Tmin        = Tm,
    diameter_cm = round(tail(d_cm, 1), 2),
    height_m    = round(tail(h_m, 1), 2),
    year_1.5m   = out$years[which(h_m >= 1.5)[1]]
  ))
}
results

# height curves, one line per Tmin
plot(NULL, xlim = c(1, length(idx_bl)), ylim = c(0, max(unlist(heights))),
     xlab = "Weeks since planting (2015-2020)", ylab = "Tree height (m)")
for (k in seq_along(heights)) lines(heights[[k]], col = k, lwd = 2)
abline(h = 1.5, lty = 2)
legend("topleft", legend = paste("Tmin =", list_T), col = seq_along(list_T), lwd = 2)









