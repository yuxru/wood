# ==============================================================
# Tune the DH-model so a spruce reaches ~1.5 m after 6 years
# BERN03 Project III - Malmö baseline (2015-2020)
#
# How to use:
#   1. Set my_folder (STEP 1).
#   2. Fill in the values you want to try (STEP 2).
#   3. Run the whole script (Cmd+Shift+S in VS Code, or source it).
#   4. Read the table at the end: the best combinations are at the top.
# ==============================================================


# ---- STEP 1: your folder (the one that contains DH-model/ and the ssp csv files)
my_folder <- "/Users/cookcook/Documents/LundUniversity/BERN03/wood/"


# ---- Load the model, the default parameters and the Malmö climate (no need to change)
source(paste0(my_folder, "DH-model/R/run_DH_model.R"))
load(paste0(my_folder, "DH-model/data/DH_model_ins.rda"))

forcing  <- read.csv(paste0(my_folder, "ssp126.csv"))   # 2015-2020 is the same in every SSP file
malmo    <- forcing[forcing$Location == "Malmö", ]
baseline <- 1:(6*53)                                     # first 6 years = 2015-2020 (53 weeks/year)

# The realistic range for each parameter: stay between 'lower' and 'upper'
print(DH_model_ins$Parameters[1:5, ])


# ---- STEP 2: FILL IN the values to try for each parameter
# Put one value to keep a parameter fixed, or several to test them.
# Only these five parameters change height. The others only change wood density
# (delta, D_m_max) or are not used in our setup (chi, R_w_crit, dayl).

Tmin_values    <- c(3, 3.5, 4, 4.5)        # °C - colder weeks: no growth            (default 3)
Rwmin_values   <- c(0.4, 0.5, 0.6, 0.7)    # soil moisture - drier weeks: no growth   (default 0.4)
D_n_max_values <- c(0.92)                  # max new cells per week                   (default 0.92)
b_values       <- c(0.1, 0.15, 0.2)        # how fast cell production rises with temp (default 0.2)
D_v_max_values <- c(0.005)                 # max cell volume growth per week          (default 0.005)


# ---- Warn if any value is outside the realistic range (no need to change)
limits <- DH_model_ins$Parameters
check  <- function(values, name) {
  if (any(values < limits[name, "lower"] | values > limits[name, "upper"])) {
    cat("WARNING:", name, "has values outside the realistic range",
        limits[name, "lower"], "-", limits[name, "upper"], "\n")
  }
}
check(Tmin_values, "Tmin")
check(Rwmin_values, "Rwmin")
check(D_n_max_values, "D_n_max")
check(b_values, "b")
check(D_v_max_values, "D_v_max")


# ---- STEP 3: run the model for every combination (no need to change)
# Height from diameter: Pretzsch et al. (2015), Eq. 4, Picea abies
#   ln(h) = a + alpha * ln(d),  d = stem diameter in cm,  h = height in m
a     <- -0.1753
alpha <-  0.9113

combos <- expand.grid(Tmin    = Tmin_values,
                      Rwmin   = Rwmin_values,
                      D_n_max = D_n_max_values,
                      b       = b_values,
                      D_v_max = D_v_max_values)
combos$diameter_mm  <- NA
combos$height_m     <- NA
combos$mean_density <- NA

for (i in 1:nrow(combos)) {

  params    <- DH_model_ins$Parameters$best   # start from the default parameters
  params[1] <- combos$Tmin[i]
  params[2] <- combos$Rwmin[i]
  params[3] <- combos$D_n_max[i]
  params[4] <- combos$b[i]
  params[5] <- combos$D_v_max[i]

  out <- run_DH_model(Tair    = malmo$Temp[baseline],
                      Rw      = malmo$W[baseline],
                      Rw_vol  = FALSE,
                      Cpool   = malmo$Cpool[baseline],
                      params  = params,
                      week    = malmo$Week[baseline],
                      year    = malmo$Year[baseline],
                      DH_plot = FALSE)

  diameter_mm <- sum(out$Incr * 2)            # Incr is ring growth (radius); x2 = stem diameter

  combos$diameter_mm[i]  <- diameter_mm
  combos$height_m[i]     <- exp(a + alpha * log(diameter_mm / 10))   # mm -> cm, then height
  combos$mean_density[i] <- mean(out$Dens, na.rm = TRUE)
}


# ---- STEP 4: results - closest to 1.5 m at the top
combos$off_target_m <- abs(combos$height_m - 1.5)
combos <- combos[order(combos$off_target_m), ]

cat("\nDefault parameters give: diameter 43.3 mm, height 3.19 m, mean density 0.92\n\n")
print(head(combos, 10), digits = 3, row.names = FALSE)
