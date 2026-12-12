library(terra)


##
setwd("C:/Users/student/Desktop/working folder/UMD/Teaching/Resource Selection Function/Raster")

# Load the NLCD raster
nlcd <- rast("landuse_reclassify.tif")

# # Define class names
# nlcd_classes <- data.frame(ID = c(11, 12, 21, 22, 23, 24, 31, 41, 42, 43, 52, 71, 81, 82, 90, 95),
#                            Class = c("Open Water", "Perennial Snow","Developed Open Space", "Developed Low Intensity",
#                                      "Developed Medium Intensity", "Developed High Intensity", "Barren Land",
#                                      "Deciduous Forest", "Evergreen Forest", "Mixed Forest", "Shrub/Scrub",
#                                      "Grassland/Herbaceous", "Pasture/Hay", "Cultivated Crops", "Woody Wetlands",
#                                      "Emergent Herbaceous Wetlands"))




nlcd_classes <- data.frame(ID = c(1, 2, 3, 4, 5),
                           Class = c("Water", "Urban/Barren", "Forest", "Shrub/Grass/Agri", "Woody/Emergent Wetlands"))


# Assign class names to raster levels
levels(nlcd) <- nlcd_classes



# Plot the raster with a color legend
plot(nlcd, main = "NLCD landuse")

# Get resolution
res(nlcd)


# Save as GeoTIFF with attribute table
writeRaster(nlcd, "landuse_classified.tif", datatype = "INT1U", overwrite = TRUE)


# Load the distance to road raster (needs resampling)
dist_road <- rast("dist_road.tif")

# Plot the raster with a color legend
plot(dist_road, main = "Distance to Road")

# Get resolution
res(dist_road)

#Ensure Matching Extents
#ext(dist_road) <- ext(nlcd)
dist_road <- crop(dist_road, nlcd)  # Crop to match nlcd extent
dist_road <- extend(dist_road, nlcd)  # Extend to match if needed



#check the extent
ext(dist_road)
ext(nlcd1)

# Check the CRS
crs(nlcd)
crs(dist_road)


# Resample r2 to match r1
nlcd1 <- resample(nlcd, dist_road , method = "near")  # Use "near" for categorical, "bilinear" for continuous

# Check dimensions (rows, columns, layers)
dim(dist_road) 
dim(nlcd1) 

# Stack the rasters
raster_stack <- c(nlcd1, dist_road)  

# Assign names to raster layers
names(raster_stack) <- c("landuse", "dist_road")

# Visual check of raster layers
plot(raster_stack, legend = FALSE)
plot(raster_stack[[1]], main = "Land Use")
plot(raster_stack[[2]], main = "Distance to Road")


##Save the covariate stack raster layer
writeRaster(raster_stack, "habitat_covariates.tif", overwrite=TRUE)



