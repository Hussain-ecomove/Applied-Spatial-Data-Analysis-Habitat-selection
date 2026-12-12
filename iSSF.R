# Load packages
library(amt)
library(terra)
library(sf)
library(lubridate)
library(ggplot2)
library(sjPlot)
library(viridis)
library(RColorBrewer)

## ENST689Q-0101: Spatial Ecology Class, ENST, University of Maryland, 2025
## Instructor: Zehidul Hussain

#Set working directory
setwd("C:/Users/student/Desktop/working folder/UMD/Teaching/Habitat Selection/SSF")

# Load  deer data 
deer <- read.csv("Movement characteristics_Deer.csv")
head(deer)


# date and time 
deer$datetime <- as.POSIXct(lubridate::mdy(deer$Date) + lubridate::hms(deer$GMT_TimeStamp))
deer$datetime<-as.POSIXct(deer$datetime, format="%Y-%m-%d %H:%M:%0S", tz = "UTC")

# Now, we plot all individuals in single plot
ggplot(deer, 
       aes(location_long, location_lat, color = individual_local_identifier, 
           group = individual_local_identifier))+
  geom_point() + coord_equal() +
  theme(legend.position = "bottom")

# select the required columns if running rsf for entire popultion
deer <- deer[, c(23,6,7,16,17)] #timestamp,lon,lat,x,y


## Creating a track in amt
# Before we can use the `amt` package to calculate step lengths, turn angles and oher movement menterics
# we need to add a class (track) to the data. Then, we can summarize the data by individual, month, etc.
#If we have a data set with  projected coordinates (UTM), we can use:
#trk <- make_track(deer, .x=utm.easting, .y=utm.northing, .t=timestamp, id = individual_local.identifier) 

# When using lat and lon
trk <- make_track(deer, 
                  .x = location_long, 
                  .y = location_lat, 
                  #date_local = date_local,
                  #study_local_timestamp = study_local_timestamp,
                  .t = datetime, 
                  #id = individual_local_identifier, 
                  crs = 4326)  # WGS 84 Lat/Lon

# Transform to Projected Coordinated System UTM Zone 18N (EPSG: 32618)
trk <- transform_coords(trk, 32618)


###
trk.class<-class(trk)

##Check the format of our dataframe
class(trk)


# Regularize and generate steps with random controls
steps <- trk %>%
  track_resample(rate = hours(1), tolerance = minutes(15)) %>%
  filter_min_n_burst(min_n = 3) %>%
  steps_by_burst() %>%
  random_steps(n_control = 10)

# Load stack raster habitat data, this a stacked raster having two raster (land use and distance to road)
raster_stack <- rast("habitat_covariates.tif") #same resolution and extent

# Quick look
plot(raster_stack, legend = FALSE)

# Or, on top of our raster:
plot(raster_stack[[1]])


# Extract covariates
steps <- steps %>%
  extract_covariates(raster_stack[["landuse"]]) %>%                      # landuse at end point
  extract_covariates(raster_stack[["dist_road"]], where = "both") %>%     # dist_road at start and end point
  time_of_day(where = "both")                                             # time of day at start and end point



## making log_sl and cos_ta
steps <- steps %>%
  mutate(log_sl = log(sl_),
         cos_ta = cos(ta_))



#define categorical variables as factors
steps <- steps %>%
  mutate(
    tod_start_ = factor(tod_start_),
    tod_end_ = factor(tod_end_),
    landuse = factor(landuse))



##remove na from dataframe
steps  <- na.omit(steps)


##check
str(steps)


## make dummy variables for land use classes
step1 <- steps %>%
  mutate(
    Water = ifelse(landuse == "Water", 1, 0),
    Settlements = ifelse(landuse == "Urban/Barren", 1, 0),
    Forest = ifelse(landuse == "Forest", 1, 0),
    Shrub_Grass_Agri = ifelse(landuse == "Shrub/Grass/Agri", 1, 0),
    Wetlands = ifelse(landuse == "Woody/Emergent Wetlands", 1, 0)
  )



##To account behavioural phase that may coincide with time of the day and habitat selection
m1 <- fit_issf(steps,
               # Response
               case_ ~
               #movement
               cos_ta + log_sl*tod_end_ + 
               #Environmental variables
               landuse + 
               # Stratum
               strata(step_id_),
               # Need this later for model predictions
               model = TRUE)


##Roads (Influence of road - avoidance/preference) + movement with respect to road proximity
m2 <- fit_issf(steps,
               # Response
               case_ ~
               #movement
               cos_ta + log_sl*tod_end_ +
               #Road proximity and movement
               scale(dist_road_start)*log_sl + 
               #Environmental variables
               landuse + 
               #Roads
               scale(dist_road_end) + 
               # Stratum
               strata(step_id_),
               # Need this later for model predictions
               model = TRUE)

##or
m3 <- fit_issf(step1,
               # Response
               case_ ~
                 #movement
                 cos_ta + log_sl*tod_end_ +
                 #Road proximity and movement
                 scale(dist_road_start)*log_sl + 
                 #Environmental variables
                 Water + Settlements + Forest +  
                 #Roads
                 scale(dist_road_end) + 
                 # Stratum
                 strata(step_id_),
                # Need this later for model predictions
                model = TRUE)


# Check AIC value 
AIC(m1$model, m2$model, m3$model)

# Best model
summary(m2$model)



############# Relative Selection Strength (RSS) ########################
#Distance to road
min(steps$dist_road_end)
max(steps$dist_road_end)
length(steps$dist_road_end)
mean(steps$dist_road_end)
names(steps)

colnames(steps)

x1 <- data.frame(Water = 1,Settlements = 1,Forest = 1, 
                 dist_road_start = 1,
                 dist_road_end = seq(0,9818,length = 50000),
                 tod_start_ = factor("day", levels = c("day", "night")),
                 tod_end_ = factor("day", levels = c("day", "night")),
                 log_sl = log(100),
                 cos_ta = 1)

# data.frame for s2
x2 <- data.frame(Water = 1,Settlements = 1,Forest = 1, 
                 dist_road_start = 1,
                 dist_road_end = 718,
                 tod_start_ = factor("day", levels = c("day", "night")),
                 tod_end_ = factor("day", levels = c("day", "night")),
                 log_sl = log(100),
                 cos_ta = 1)


# Calculate log-RSS
logRSS <- log_rss(m3,x1 = x1, x2= x2, ci = "se", ci_level=0.95)


# Plot
ggplot(logRSS$df, aes(x = dist_road_end_x1, y = exp(log_rss),
                      ymin = exp(lwr), ymax = exp(upr))) +
  # Confidence interval with ColorBrewer palette (YlGnBu) and a fixed fill color scale
  geom_ribbon(aes(ymin = exp(lwr), ymax = exp(upr)), fill = "#1f77b4", alpha = 0.4) +  #1f77b4, 56B4E9, #E69F00,009E73
  geom_line(aes(color = log_rss)) +  # Color the line based on log_rss values
  geom_hline(yintercept = 1, color = "black", linetype = "dashed") +
  xlab("Distance to road (m)") +
  ylab("Log (relative selection strength)") +
  theme_bw() + 
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        text = element_text(size = 8),
        axis.line = element_line(colour = "black")) +
  scale_color_viridis(option = "F") +  # Apply Viridis color scale to the line
  scale_fill_gradientn(colors = brewer.pal(9, "RdBu")) + 
  guides(color = "none")


ggsave("Distance_road.tiff", width = 7, height = 4, device='tiff', dpi=300)




#### Step length across landuse
ggplot(steps, aes(x = sl_, color = landuse)) +
  geom_density(size = 1) +
  scale_x_continuous(limits = c(0, 15000)) +
  labs(title = "Step Length Density by Land Use",
       x = "Step Length (meters)",
       y = "Probability density") +
  theme_minimal() +
  theme(legend.position = "bottom",
        plot.title = element_text(hjust = 0.5)) +
  scale_color_brewer(palette = "Dark2")


## between day and night
ggplot(steps, aes(x = sl_, color = landuse)) +
  geom_density(size = 1) +
  scale_x_continuous(limits = c(0, 5000)) +
  labs(title = "Step Length Density by Land Use and Time of Day",
       x = "Step Length (meters)",
       y = "Probability density") +
  facet_wrap(~ tod_end_) +
  theme_minimal() +
  theme(legend.position = "bottom",
        plot.title = element_text(hjust = 0.5)) +
  scale_color_brewer(palette = "Dark2")


# Turn Angle Density across landuse 
ggplot(steps, aes(x = ta_, color = landuse)) +
  geom_density(size = 1, show.legend = TRUE) +
  labs(title = "Turn Angle Density by Land Use",
       x = "Turn Angle (radians)",
       y = "Probability density",
       color = "Land Use") +
  theme_minimal() +
  theme(legend.position = "bottom",
        plot.title = element_text(hjust = 0.5)) +
  scale_color_brewer(palette = "Dark2")


## between day and night
ggplot(steps, aes(x = ta_, color = landuse)) +
  geom_density(size = 1, show.legend = TRUE) +
  labs(title = "Turn Angle Density by Land Use",
       x = "Turn Angle (radians)",
       y = "Probability density",
       color = "Land Use") +
  facet_wrap(~ tod_end_) +
  theme_minimal() +
  theme(legend.position = "bottom",
        plot.title = element_text(hjust = 0.5)) +
  scale_color_brewer(palette = "Dark2")

