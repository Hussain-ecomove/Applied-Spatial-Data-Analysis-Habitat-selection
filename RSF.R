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
setwd("C:/Users/student/Desktop/working folder/UMD/Teaching/Habitat Selection/RSF")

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


# Filter the individual required for individual rsf
# deer <- deer %>%
#   filter(individual_local_identifier == "31")

# select the required columns
#deer <- deer[, c(23,6,7,16,17)] #timestamp,lon,lat,x,y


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


# we have default plotting methods:
plot(trk)
lines(trk)

##Projection details
has_crs(trk)
get_crs(trk)

##Generate random points 
# Define number of random points (random points from a track_xyt in 1:10 ratio)
# rp <- random_points(trk, n = nrow(trk) * 10)  # n = 500 (n can be defined)
# plot(rp)


#Creating random point within a home range with a buffer
hr <- hr_mcp(trk) %>% 
hr_isopleths(level = 1) %>% 
   sf::st_buffer(dist =5000)  # add a 5km buffer or average weekly movement

rp1 <- random_points(hr, n = nrow(trk) * 10, #generate random points
                    type = "random", presence = trk) 

# visualize
plot(rp1)
class(rp1)

#load single raster data
# raster_file <- raster("file.tif")
# names(raster_file) <- "name"

# Load stack raster habitat data, this a stacked raster having two raster (land use and distance to road)
raster_stack <- rast("habitat_covariates.tif") #same resolution and extent

# Quick look
plot(raster_stack, legend = FALSE)

# Or, on top of our raster:
plot(raster_stack[[1]])
points(trk)


##Extract covariates
rsf <- extract_covariates(rp1, raster_stack)


#Landuse is a categorical raster layer with five level factors,
str(rsf)

# or converting each class to dummy variable
rsf1 <- rsf
rsf1$Water <- ifelse(rsf1$landuse=="Water",1,0)
rsf1$Settlements <- ifelse(rsf1$landuse=="Urban/Barren",1,0)
rsf1$Forest <- ifelse(rsf1$landuse=="Forest",1,0)
rsf1$Shrub_Grass_Agri <- ifelse(rsf1$landuse=="Shrub/Grass/Agri",1,0)
rsf1$Wetlands <- ifelse(rsf1$landuse=="Woody/Emergent Wetlands",1,0)



## Run the models
#null model
null <- fit_rsf(rsf,
                # Response
                case_ ~ 1,
                model = TRUE)




m1 <- fit_rsf(rsf, 
              # Response
              case_ ~ 
                # Habitat variable 
                landuse +                
                # Anthropogenic variable
                dist_road,  
                # Need this later for model predictions
                model = TRUE)

## or
m2 <- fit_rsf(rsf1, 
             # Response
             case_ ~ 
             # Habitat variable 
               Water + Settlements + Forest +  + Shrub_Grass_Agri + Wetlands +
             # Anthropogenic variable
             scale(dist_road),  
             # Need this later for model predictions
             model = TRUE)



#Check AIC value 
AIC(null$model, m1$model, m2$model)

##summary of the best model
summary(m2)


#Plot the RSF model coefficients with customization
plot_model(m2$model, vline.color = "grey" , vline_intercept = 0,sort.est = TRUE,
           transform = NULL, show.values = TRUE, se = FALSE, value.offset = .3,
           #rm.terms = c(" "," "),#rm terms removes terms you don't want in graph
           type = "est", title = "RSF Coefficients")


ggsave("coef.tiff", width = 10, height = 5, device='tiff', dpi=300)

#### Relative Selection Strength (RSS) ############
###Distance to Drainage
min(rsf$dist_road)
max(rsf$dist_road)
mean(rsf$dist_road)
length(rsf$dist_road)
names(m2$model)


colnames(rsf)

x1 <- data.frame(Water = 1, Settlements = 1, Forest = 1, Shrub_Grass_Agri = 1, 
                 dist_road = seq(0,3877,length = 40000))

# data.frame for s2
x2 <- data.frame(Water = 1, Settlements = 1, Forest = 1, Shrub_Grass_Agri = 1, 
                 dist_road = 769)


# Calculate log-RSS
logRSS <- log_rss(object = m2$model, x1 = x1, x2 = x2, ci = "se", ci_level=0.95)

#Plot
ggplot(logRSS$df, aes(x = dist_road_x1, y = exp(log_rss),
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



ggsave("Distance_Road.tiff", width = 7, height = 4, device='tiff', dpi=300)


################################## End ###########################################

##################### Habitat Suitability model ###############
# Check landuse raster categories
unique(values(raster_stack$landuse))  # or: levels(raster_stack$landuse)

# Create dummy rasters for each landcover type
Water <- raster_stack$landuse == "Water"
Settlements <- raster_stack$landuse == "Urban/Barren"
Forest <- raster_stack$landuse == "Forest"
Shrub_Grass_Agri <- raster_stack$landuse == "Shrub/Grass/Agri"
Wetlands <- raster_stack$landuse == "Woody/Emergent Wetlands"

###
plot(Wetlands)


# Convert logical layers to numeric (0/1)
Water <- as.numeric(raster_stack$landuse == "Water")
Settlements <- as.numeric(raster_stack$landuse == "Urban/Barren")
Forest <- as.numeric(raster_stack$landuse == "Forest")
Shrub_Grass_Agri <- as.numeric(raster_stack$landuse == "Shrub/Grass/Agri")
Wetlands <- as.numeric(raster_stack$landuse == "Woody/Emergent Wetlands")

# Assign names explicitly to each SpatRaster
names(Water) <- "Water"
names(Settlements) <- "Settlements"
names(Forest) <- "Forest"
names(Shrub_Grass_Agri) <- "Shrub_Grass_Agri"
names(Wetlands) <- "Wetlands"
names(raster_stack$dist_road) <- "dist_road"

# Combine into final raster stack
raster_final <- c(Water, Settlements, Forest, Shrub_Grass_Agri, Wetlands, raster_stack$dist_road)

##verify the layer names
names(raster_final)

##
plot(raster_final)

# Predict habitat suitability
habitat_suitability <- predict(raster_final, m2$model, type = "response") #predict using terra package

# Use terra::global to get the max value 
max_val <- global(habitat_suitability, fun = "max", na.rm = TRUE)[1,1]

# Scaling the habitat suitability raster from 0-1
habitat_suitability_norm <- habitat_suitability / max_val

# Plot the normalized raster
plot(habitat_suitability_norm, main = "Normalized Habitat Suitability")


###save the habitat suitability raster
writeRaster(habitat_suitability_norm, 
            filename = "habitat_suitability.tif", 
            overwrite = TRUE)

################################## End ###########################################



