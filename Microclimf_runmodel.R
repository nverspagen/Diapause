#Script to run the microclimate modeling with microclimf, Nadja Verspagen, summer 2025
#Data was collected with Microclimf_modeling_datacollection.R script

# 0. Setup -----------------------

rm(list=ls())

#setting the working directory
setwd("D:\\Diapause\\Final_files")
getwd()

#require(devtools)
#devtools::install_github("ilyamaclean/microclimf")

#load packages
library(microclimf) #microclimate modeling
library(microclimdata) #download and process data needed for the modeling
library(terra) #deal with raster files
library(mcera5)
library(dplyr)

#Coordinates for locations in EPSG:3067
Coordinates_EPSG3067 <- list(
  #Rural
  "Tanskarla" =     c(x = 364714.033,
                      y = 6666404.963),
  "Vols" =          c(x = 355794.401,
                      y = 6673692.157),
  "Haapajarvi" =    c(x = 357950.127,
                      y = 6683066.952),
  #Urban
  "Tali" =          c(x = 380763.564,
                      y = 6677482.240),
  "Keskuspuisto" =  c(x = 384852.347,
                      y = 6674995.625),
  "Arabia" =        c(x = 387768.392,
                      y = 6675684.613)
)

#Definte sites and winters
Sites <- c("Tanskarla", "Haapajarvi", "Vols", "Tali", "Keskuspuisto", "Arabia")
Winters <- c("Winter5", "Winter7", "Winter9")

#Set the distance from the site for which we want to make the model
n <- 50

# 1. Loading and formatting the data --------------------

  #1.1 Era5 data --------------------

  #Create an empty list to store the data
  Era5_Data <- list()  

  #Create a for loop to cycle through the sites and winters
  for(Site in Sites) {
    for(Winter in Winters) {
    
      #Load the data
      Era5_Data[[paste(Site)]][[paste(Winter)]] = read.csv(paste0(".\\", Site, "\\", Site, "_", Winter, "_Era5_Data.csv"))
      
      #Set date and time in the right format
      Era5_Data[[paste(Site)]][[paste(Winter)]]$obs_time <- as.POSIXlt(Era5_Data[[paste(Site)]][[paste(Winter)]]$obs_time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      
      Era5_Data[[paste(Site)]][[paste(Winter)]] <- Era5_Data[[paste(Site)]][[paste(Winter)]][, -which(names(Era5_Data[[paste(Site)]][[paste(Winter)]]) == "timezone")]
        
    }
  }

  #1.2 Elevation -------------------

  #Create an empty list to store the data
  Elevation_Data <- list()

  #Create a for loop to cycle through the sites
  for(Site in Sites) {
    
    #Load the data
    Elevation_Data[[paste(Site)]] = rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif"))
    
    #Set the extent to n meters north, west, south and east of the site
    e <- ext((Coordinates_EPSG3067[[paste(Site)]][["x"]] - n),
             (Coordinates_EPSG3067[[paste(Site)]][["x"]] + n),
             (Coordinates_EPSG3067[[paste(Site)]][["y"]] - n),
             (Coordinates_EPSG3067[[paste(Site)]][["y"]] + n))
    
    #Crop
    Elevation_Data[[paste(Site)]] <- crop(Elevation_Data[[paste(Site)]], e)
    
  }

  #1.3 Vegetation ------------------

  #Create an empty list to store the data
  Vegetation_Data <- list()

  #Create a for loop to cycle through the sites and winters
  for(Site in Sites) {
    for(Winter in Winters) {
      
      #Load the data
      pai   <- rast(paste0(".\\", Site, "\\", Site, "_LAI_", Winter, "_Data.tif"))
      hgt   <- rast(paste0(".\\", Site, "\\", Site, "_CanopyHeight_Data.tif"))
      x     <- rast(paste0(".\\", Site, "\\", Site, "_X.tif"))
      gsmax <- rast(paste0(".\\", Site, "\\", Site, "_Gsmax.tif"))
      leafr <- rast(paste0(".\\", Site, "\\", Site, "_LeafReflectance_Data.tif"))
      clump <- rast(paste0(".\\", Site, "\\", Site, "_Clump.tif"))
      leafd <- rast(paste0(".\\", Site, "\\", Site, "_Leafd.tif"))
      leaft <- rast(paste0(".\\", Site, "\\", Site, "_Leaft.tif"))
      
      #Resample
      pai <-   resample(pai, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      hgt <-   resample(hgt, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      x <-     resample(x, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      gsmax <- resample(gsmax, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      leafr <- resample(leafr, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      clump <- resample(clump, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      leafd <- resample(leafd, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      leaft <- resample(leaft, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
      
      #Set the extent to n meters north, west, south and east of the site
      e <- ext((Coordinates_EPSG3067[[paste(Site)]][["x"]] - n),
               (Coordinates_EPSG3067[[paste(Site)]][["x"]] + n),
               (Coordinates_EPSG3067[[paste(Site)]][["y"]] - n),
               (Coordinates_EPSG3067[[paste(Site)]][["y"]] + n))
      
      #Crop
      pai   <- crop(pai, e)
      hgt   <- crop(hgt, e)
      x     <- crop (x, e)
      gsmax <- crop(gsmax, e)
      leafr <- crop(leafr, e)
      clump <- crop(clump, e)
      leafd <- crop(leafd, e)
      leaft <- crop(leaft, e)
      
      #Combine into the final vegetation data list. We resample to make sure all extents are the same
      Vegetation_Data[[paste(Site)]][[paste(Winter)]] = list(pai   = wrap(pai),
                                                             hgt   = wrap(hgt),
                                                             x     = wrap(x),
                                                             gsmax = wrap(gsmax),
                                                             leafr = wrap(leafr),
                                                             clump = wrap(clump),
                                                             leafd = wrap(leafd),
                                                             leaft = wrap(leaft))
      
    }
  }

  #Remove unnecessary objects
  rm(pai)
  rm(hgt)
  rm(x)
  rm(gsmax)
  rm(leafr)
  rm(clump)
  rm(leafd)
  rm(leaft)

  #1.4 Soil ------------------------

  #Create an empty list to store the data
  Soil_Data <- list()

  #Create a loop to cycle through the sites
  for(Site in Sites) {
  
    #Load the data
    soiltype <- rast(paste0(".\\", Site, "\\", Site, "_SoilType_Data.tif"))
    groundr  <- rast(paste0(".\\", Site, "\\", Site, "_GroundReflectance_Data.tif"))
    
    #Resample
    soiltype <- resample(soiltype, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
    groundr <-  resample(groundr, rast(paste0(".\\", Site, "\\", Site, "_Elevation_Data.tif")))
    
    #The soil type is stored as numerical instead of categorical. Make a dataframe with landcover levels
    Soiltype_Levels <- data.frame(ID = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11),
                                   category = c("Sand",
                                                "Loamy sand",
                                                "Sandy loam",
                                                "Loam",
                                                "Silt loam",
                                                "Sandy clay loam",
                                                "Clay loam",
                                                "Silty clay loam",
                                                "Sandy clay",
                                                "Silty clay",
                                                "Clay"))
    
    #Set the categories and check
    levels(soiltype) <- Soiltype_Levels
    levels(soiltype)
    
    #Set the extent to n meters north, west, south and east of the site
    e <- ext((Coordinates_EPSG3067[[paste(Site)]][["x"]] - n),
             (Coordinates_EPSG3067[[paste(Site)]][["x"]] + n),
             (Coordinates_EPSG3067[[paste(Site)]][["y"]] - n),
             (Coordinates_EPSG3067[[paste(Site)]][["y"]] + n))
    
    #Crop
    soiltype <- crop(soiltype, e)
    groundr  <- crop(groundr, e)
    
    #Combine into the final soil data list. We resample to make sure all extents are the same
    Soil_Data[[paste(Site)]] = list(soiltype = wrap(soiltype),
                                    groundr = wrap(groundr))
      
  }
  
  #Remove unnecessary objects
  rm(Soiltype_Levels)
  rm(soiltype)
  rm(groundr)
  
# 2. Running the model ------
  
#Make an empty list for the model results
Gridmodel <- list()

#Run the point model for all sites and winters
for(Site in Sites) {
  for(Winter in Winters) {
    micropoint <- runpointmodel(weather = Era5_Data[[paste(Site)]][[paste(Winter)]],
                                                                dtm = Elevation_Data[[paste(Site)]],
                                                                vegp = Vegetation_Data[[paste(Site)]][[paste(Winter)]],
                                                                soilc = Soil_Data[[paste(Site)]])
    
    #Run the snow model for all sites and winters
    snowmod <- runsnowmodel(weather = Era5_Data[[paste(Site)]][[paste(Winter)]],
                            micropoint = micropoint,
                            dtm = Elevation_Data[[paste(Site)]],
                            vegp = Vegetation_Data[[paste(Site)]][[paste(Winter)]],
                            soilc = Soil_Data[[paste(Site)]],
                            method = "slow")
    
    #Check if the results make sense by plotting snow depth
    sdepth1 <- apply(snowmod$groundsnowdepth, 3, mean, na.rm = TRUE)
    plot(sdepth1, type = "l")
    title(paste0(Site, "_", Winter))
    
    #Run the grid model for all sites and winters
    Gridmodel[[paste(Site)]][[paste(Winter)]] <- runmicro(micropoint = micropoint,
                                                          reqhgt = 0.15,
                                                          dtm = Elevation_Data[[paste(Site)]],
                                                          vegp = Vegetation_Data[[paste(Site)]][[paste(Winter)]],
                                                          soilc = Soil_Data[[paste(Site)]],
                                                          snow = TRUE,
                                                          snowmod = snowmod)
    
    #Add timepoints
    Gridmodel[[paste(Site)]][[paste(Winter)]]$tme <- as.POSIXlt(micropoint$tmeorig, tz = "UTC")
    
    #Save the model output
    writetonc(Gridmodel[[paste(Site)]][[paste(Winter)]], paste(Site, "_", Winter, "_Gridmodel.nc"), Elevation_Data[[paste(Site)]], reqhgt = 0.15)
    
  }
}

# 5. Extracting data ------------

#Create a dataframe to store data
Modeled_Data <- data.frame()

#For all sites and winters
for(Site in Sites) {
  for(Winter in Winters) {
    
    # Build a temporary dataframe for this site and winter with background info
    df <- data.frame(
      DateTime   = Era5_Data[[paste(Site)]][[paste(Winter)]][["obs_time"]],
      Site       = paste(Site),
      Winter     = paste(Winter),
      Latitude   = Coordinates_EPSG3067[[paste(Site)]][["y"]],
      Longitude  = Coordinates_EPSG3067[[paste(Site)]][["x"]]
    )
    
    #Load temperature as raster
    Tz <- rast(paste(Site, "_", Winter, "_Gridmodel.nc"), "Tz")
    
    #Define the coordinates
    coordinates <- data.frame(x = Coordinates_EPSG3067[[paste(Site)]][["x"]],
                              y = Coordinates_EPSG3067[[paste(Site)]][["y"]])
    
    #Extract temperature data from the grid model. We need to divide by 100 because the data is stored as integers multiplied by 100
    Temperature <- as.data.frame(t(terra::extract(Tz, coordinates)))
    Temperature <- as.data.frame(Temperature[-1, ])
    colnames(Temperature) <- "Temperature"
    Temperature$Temperature <- Temperature$Temperature/100
    
    #Add to the dataframe
    df$Temperature <- Temperature$Temperature
    
    #Bind to main dataframe
    Modeled_Data <- bind_rows(Modeled_Data, df)
    
    #Plot
    plot(df$DateTime, df$Temperature, type = "l")
    title(paste0(Site, "_", Winter))
  }
}
  
#Remove unnecessary files
rm(df)
rm(Temperature)
rm(Tz)  
rm(coordinates)  

#Save the modeled temperature data
data.table::fwrite(Modeled_Data, "C:\\Users\\verspage\\R projects\\Diapause\\Modeled_Temperature_Data.csv", row.names=FALSE)
