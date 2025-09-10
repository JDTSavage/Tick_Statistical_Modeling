# Author: Joseph Savage
# Date: Nov, 11, 2024
# Last edited: August 21, 2025
# File description: Processes NLCD .tif files to
# Extract landscape metrics from it, county by county
# for as many years as wanted

# credit to https://stackoverflow.com/questions/67704002/county-area-calculated-from-nlcd-landcover-data-rasters-is-too-large
# Formula for opening netcdf into stars datatype for using landscapemetrics

# Load Libraries
library(terra)
library(landscapemetrics)
library(sf)

# try loading this manualy, because FedData package not updated for either Annual NLCD, or for 
# this version of R. But doing manual rasters should work fine, since FedData just does easy subsets. 
# args = commandArgs(trailingOnly=TRUE)
# year = as.numeric(args[1])

# loop over each year you want to run over
for (year in 2010:2010) {
  print(year)
  
  # load files by year by naming pattern
  nlcd_file <- paste0("/media/jdtsavage22/Research/NLCD/Annual_NLCD_LndCov_", year, "_CU_C1V0.tif")
  # load with rast() from terra package
  nlcd_data <- rast(nlcd_file)
  
  # load county shapefile for US
  counties = read_sf("cb_2016_us_county_20m_WithCDLArea.shp")
  
  
  # get subset of counties to process by state fips codes
  tick_counties = subset(counties, 
                         # counties$STATEFP == "09" | 
                         #   counties$STATEFP == "23" | 
                         #   counties$STATEFP == "33" |
                         #   counties$STATEFP == "36" | 
                         #   counties$STATEFP == "50"
                         counties$STATEFP == "25" | # MA
                           counties$STATEFP == "44" # RI
                         )
  
  # loop over all of the counties 
  for (i in 1:dim(tick_counties)[1]) {
    
    # print county name
    print(tick_counties[i, ]$NAME)
    
    # extract and vectorize the county before terra operations will work
    county <- vect(tick_counties[i, ])
    
    # project county to the same crs as the nlcd data
    # crs() detects the coordinate reference system of the raster data
    county_projected <- project(county, crs(nlcd_data)) 
    # crop the county out of the whole raster.
    county_cropped <- crop(nlcd_data, county_projected)
    # mask county so that values outside county do not show up in the landscape
    county_masked <- mask(county_cropped, county_projected)
    
    # Just renaming for legibility
    landscape <- county_masked
    
    print(check_landscape(landscape)) # confirm proper landscape
    
    # the list of landscape metrics is here: https://r-spatialecology.github.io/landscapemetrics/reference/
    # calling lsm_abbreviations_names will also print all metrics and abbreviations
    metrics <- calculate_lsm(landscape, what = c("lsm_l_ta", "lsm_p_area", "lsm_c_ed", "lsm_c_tca"))
    
    # "lsm_l_ta": Total area of the county
    # "lsm_p_area": area of each patch in the landscape
    # "lsm_c_ed": edge density of county for each landscape class
    # "lsm_c_tca()": total non-edge area of each class in the county
    
    metrics <- metrics[, 2:6] # remove unnecessary columns
    # rename columns for consistency with other data
    metrics$COUNTY_NAME <- county$NAME
    metrics$STATEFP <- county$STATEFP
    metrics$COUNTYFP <- county$COUNTYFP
    
    metrics$YEAR <- year
    
    # write metrics to file, append each county as it is processed. 
    if (i == 1) {
      write.table(metrics, "/media/jdtsavage22/Research/Landscape_Metrics/2010_landscape_metrics_RIMA.csv", 
                  append = T, row.names=F, 
                  col.names=T, sep = ",")
    } else {
      write.table(metrics, "/media/jdtsavage22/Research/Landscape_Metrics/2010_landscape_metrics_RIMA.csv", 
                  append = T, row.names=F, 
                  col.names=F, sep = ",")
    }
    
  }
}

### Process the landscape variables into individual files and aggregate to county. 

# load landscape data processed from NLCD_Landscape_Metrics.r
landscape_dat <- read.csv(file = "/media/jdtsavage22/Research/Landscape_Metrics/2010_landscape_metrics_RIMA.csv")

# "lsm_l_ta": Total area of the county
# "lsm_p_area": area of each patch in the landscape
# "lsm_c_ed": edge density of county for each landscape class
# "lsm_c_tca()": total non-edge area of each class in the county

# need to calculate:

# % deciduous forest
# Calculated as:
# Sum of areas of deciduous patches / total area of the county

# patch_areas <- landscape_dat[landscape_dat$metric == "area",]
# need to filter the above to class = 41 (deciduous forest)
# deciduous_forest <- patch_areas[patch_areas$class == 41, ]

# or, do we want total core area?? This is area of a class minus edges.
class_areas <- landscape_dat[landscape_dat$metric == "tca",]
deciduous_core <- class_areas[class_areas$class == 41, ]

# Total area of forest
forest_combined <- class_areas
forest_combined <- forest_combined[!duplicated(forest_combined), ]
forest_combined$class[forest_combined$class == 42] <- 41
forest_combined$class[forest_combined$class == 43] <- 41

# select only forest 
forest_combined <- forest_combined[forest_combined$class == 41,]

total_forest_area <- forest_combined %>%
  aggregate(value ~ COUNTY_NAME + STATEFP, FUN = sum)

# total area of each county
total_county_area <- landscape_dat[landscape_dat$metric == "ta",]
# remove duplicates
total_county_area <- total_county_area[!duplicated(total_county_area), ]

# edge density at class level should already be good to go by county. 
edge_density <- landscape_dat[landscape_dat$metric == "ed",] 
deciduous_edge <- edge_density[edge_density$class == 41, ]
# remove duplicates
deciduous_edge <- deciduous_edge[!duplicated(deciduous_edge), ]


# Patch size of forest
decid_patch_size <- landscape_dat[landscape_dat$metric == "area" & landscape_dat$class == 41,]

# somehow calculate the average patch size. (aggregate by county?)
decid_mean_patch_size <- decid_patch_size %>%
  aggregate(value ~ COUNTY_NAME + STATEFP, FUN = mean)


# merge total_county_area and deciduous_core

# first, rename data columns
colnames(deciduous_core)[colnames(deciduous_core) == 'value'] <- 'deciduous_core'
colnames(total_county_area)[colnames(total_county_area) == 'value'] <- 'total_county_area'
colnames(decid_mean_patch_size)[colnames(decid_mean_patch_size) == 'value'] <- 'avg_patch_size_ha'
colnames(total_forest_area)[colnames(total_forest_area) == 'value'] <- 'total_forest_area'


# set back to numeric for some reason. 
deciduous_core$deciduous_core <- as.numeric(deciduous_core$deciduous_core)
total_county_area$total_county_area <- as.numeric(total_county_area$total_county_area)
total_forest_area$total_forest_area <- as.numeric(total_forest_area$total_forest_area)

# merge
pct_deciduous <- merge(deciduous_core, total_county_area, 
                       by=c("COUNTY_NAME", "STATEFP", "COUNTYFP"))
pct_forest <- merge(total_forest_area, total_county_area, 
                    by = c("COUNTY_NAME", "STATEFP"))

# drop unneeded columns
pct_deciduous <- subset(pct_deciduous, select = -c(level.y, class.y, id.y, metric.y, id.x, metric.x))
pct_forest <- subset(pct_forest, select = -c(level, class, id, metric, COUNTYFP))


# create new column that is dc/tca
pct_deciduous$pct_deciduous <- pct_deciduous$deciduous_core/pct_deciduous$total_county_area
pct_forest$pct_forest <- pct_forest$total_forest_area/pct_forest$total_county_area


# save output
write.table(pct_deciduous, "/media/jdtsavage22/Research/Landscape_Metrics/pct_deciduous_RIMA.csv", 
            append = F, row.names=F, 
            col.names=T, sep = ",")

write.table(pct_forest, "/media/jdtsavage22/Research/Landscape_Metrics/pct_forest_RIMA.csv", 
            append = F, row.names=F, 
            col.names=T, sep = ",")

# save deciduous edge as the total edge density in each county. 

# rename column to something more readable
colnames(deciduous_edge)[colnames(deciduous_edge) == 'value'] <- 'edge_density'
deciduous_edge$edge_density <- as.numeric(deciduous_edge$edge_density)

# save output
write.table(deciduous_edge, "/media/jdtsavage22/Research/Landscape_Metrics/edge_density_RIMA.csv", 
            append = F, row.names=F, 
            col.names=T, sep = ",")

# save deciduous patch size
write.table(decid_mean_patch_size, "/media/jdtsavage22/Research/Landscape_Metrics/decid_mean_patch_size_RIMA.csv", 
            append = F, row.names=F, 
            col.names=T, sep = ",")


percent_deciduous <- read.csv("/media/jdtsavage22/Research/Landscape_Metrics/pct_deciduous.csv")

edge_density <- read.csv("/media/jdtsavage22/Research/Landscape_Metrics/edge_density.csv")
