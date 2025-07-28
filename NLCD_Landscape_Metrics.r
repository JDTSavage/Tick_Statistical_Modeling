# Author: Joseph Savage
# Date: Nov, 11, 2024
# Last edited: Nov 25, 2024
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
                         counties$STATEFP == "09" | 
                           counties$STATEFP == "23" | 
                           counties$STATEFP == "33" |
                           counties$STATEFP == "36" | 
                           counties$STATEFP == "50" )
  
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
      write.table(metrics, "/media/jdtsavage22/Research/Landscape_Metrics/2010_landscape_metrics.csv", 
                  append = T, row.names=F, 
                  col.names=T, sep = ",")
    } else {
      write.table(metrics, "/media/jdtsavage22/Research/Landscape_Metrics/2010_landscape_metrics.csv", 
                  append = T, row.names=F, 
                  col.names=F, sep = ",")
    }
    
  }
}
