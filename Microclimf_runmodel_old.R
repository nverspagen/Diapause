#Script to run the microclimate modeling with microclimf, Nadja Verspagen, summer 2025
#Data was collected with Microclimf_modeling_datacollection.R script

# 0. Setup -----------------------

rm(list=ls())

#setting the working directory
setwd("E:\\Diapause_old\\Final_files")
getwd()

#require(devtools)
#devtools::install_github("ilyamaclean/microclimf")

#load packages
library(microclimf) #microclimate modeling
library(microclimdata) #download and process data needed for the modeling
library(terra) #deal with raster files
library(mcera5)

# 1. Loading and formatting the data --------------------

#Load the weather files
Tanskarla <- read.csv("Tanskarla.csv")
Vols <- read.csv("Vols.csv")
Haapajarvi <- read.csv("Haapajarvi.csv")

#Check structure of files
str(Tanskarla)
str(Vols)
str(Haapajarvi)

#SetHaapajarvi#Set date and time in the right format
Tanskarla$obs_time <- as.POSIXlt(Tanskarla$obs_time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
Vols$obs_time <- as.POSIXlt(Vols$obs_time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
Haapajarvi$obs_time <- as.POSIXlt(Haapajarvi$obs_time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

#Load elevation data
elev <- rast("elevation.tif")

#Soil data
soiltype <- rast("soil.tif")
groundr <- rast("gref.tif")

#Vegetation data
pai <- rast("pai.tif")
hgt <- rast("hgt.tif")
x <- rast("x.tif")
gsmax <- rast("gsmax.tif")
leafr <- rast("leafr.tif")
clump <- rast("clump.tif")
leafd <- rast("leafd.tif")
leaft <- rast("leaft.tif")

#Cut into smaller pieces around the 3 locations

#Tanskarla
xc_Tanskarla <- 364714.03331144917
yc_Tanskarla <- 6666404.9627304

#Set the extent to 10 meters east/west/north/south of the location
e <- ext((xc_Tanskarla - 10), (xc_Tanskarla + 10), (yc_Tanskarla - 10), (yc_Tanskarla + 10))

#Crop all the data
elev_Tanskarla <- crop(elev, e)

soiltype_Tanskarla <- crop(soiltype, e)
groundr_Tanskarla <- crop(groundr, e)

pai_Tanskarla <- crop(pai, e)
hgt_Tanskarla <- crop(hgt, e)
x_Tanskarla <- crop(x, e)
gsmax_Tanskarla <- crop(gsmax, e)
leafr_Tanskarla <- crop(leafr, e)
clump_Tanskarla <- crop(clump, e)
leafd_Tanskarla <- crop(leafd, e)
leaft_Tanskarla <- crop(leaft, e)

#Plot to see if everything is OK
plot(elev_Tanskarla)

plot(soiltype_Tanskarla)
plot(groundr_Tanskarla)

plot(pai_Tanskarla, range = c(0, 5))
plot(hgt_Tanskarla)
plot(x_Tanskarla)
plot(gsmax_Tanskarla)
plot(leafr_Tanskarla)
plot(clump_Tanskarla)
plot(leafd_Tanskarla)
plot(leaft_Tanskarla)

#Combine into the soil dataset
soil_data_Tanskarla <- list(soiltype = wrap(soiltype_Tanskarla),
                            groundr = wrap(groundr_Tanskarla))

#Combine into the vegetation dataset
veg_data_Tanskarla <- list(pai = wrap(pai_Tanskarla),
                           hgt = wrap(hgt_Tanskarla),
                           x = wrap(x_Tanskarla),
                           gsmax = wrap(gsmax_Tanskarla),
                           leafr = wrap(leafr_Tanskarla),
                           clump = wrap(clump_Tanskarla),
                           leafd = wrap(leafd_Tanskarla),
                           leaft = wrap(leaft_Tanskarla))

#Vols
xc_Vols <- 355794.40114626713
yc_Vols <- 6673692.156533404

#Set the extent to 10 meters east/west/north/south of the location
e <- ext((xc_Vols - 10), (xc_Vols + 10), (yc_Vols - 10), (yc_Vols + 10))

#Crop all the data
elev_Vols <- crop(elev, e)

soiltype_Vols <- crop(soiltype, e)
groundr_Vols <- crop(groundr, e)

pai_Vols <- crop(pai, e)
hgt_Vols <- crop(hgt, e)
x_Vols <- crop(x, e)
gsmax_Vols <- crop(gsmax, e)
leafr_Vols <- crop(leafr, e)
clump_Vols <- crop(clump, e)
leafd_Vols <- crop(leafd, e)
leaft_Vols <- crop(leaft, e)

#Plot to see if everything is OK
plot(elev_Vols)

plot(soiltype_Vols)
plot(groundr_Vols)

plot(pai_Vols, range = c(0, 5))
plot(hgt_Vols)
plot(x_Vols)
plot(gsmax_Vols)
plot(leafr_Vols)
plot(clump_Vols)
plot(leafd_Vols)
plot(leaft_Vols)

#The soiltype is unknown. From the map it seems like it is in an area with silty clay loam, so we replace the NA with that value
soiltype_Vols[is.na(soiltype_Vols)] <- 8

#Combine into the soil dataset
soil_data_Vols <- list(soiltype = wrap(soiltype_Vols),
                            groundr = wrap(groundr_Vols))

#Combine into the vegetation dataset
veg_data_Vols <- list(pai = wrap(pai_Vols),
                           hgt = wrap(hgt_Vols),
                           x = wrap(x_Vols),
                           gsmax = wrap(gsmax_Vols),
                           leafr = wrap(leafr_Vols),
                           clump = wrap(clump_Vols),
                           leafd = wrap(leafd_Vols),
                           leaft = wrap(leaft_Vols))

#Haapajarvi
xc_Haapajarvi <- 357950.1265928312
yc_Haapajarvi <- 6683066.952494226

#Set the extent to 10 meters east/west/north/south of the location
e <- ext((xc_Haapajarvi - 10), (xc_Haapajarvi + 10), (yc_Haapajarvi - 10), (yc_Haapajarvi + 10))

#Crop all the data
elev_Haapajarvi <- crop(elev, e)

soiltype_Haapajarvi <- crop(soiltype, e)
groundr_Haapajarvi <- crop(groundr, e)

pai_Haapajarvi <- crop(pai, e)
hgt_Haapajarvi <- crop(hgt, e)
x_Haapajarvi <- crop(x, e)
gsmax_Haapajarvi <- crop(gsmax, e)
leafr_Haapajarvi <- crop(leafr, e)
clump_Haapajarvi <- crop(clump, e)
leafd_Haapajarvi <- crop(leafd, e)
leaft_Haapajarvi <- crop(leaft, e)

#Plot to see if everything is OK
plot(elev_Haapajarvi)

plot(soiltype_Haapajarvi)
plot(groundr_Haapajarvi)

plot(pai_Haapajarvi, range = c(0, 5))
plot(hgt_Haapajarvi)
plot(x_Haapajarvi)
plot(gsmax_Haapajarvi)
plot(leafr_Haapajarvi)
plot(clump_Haapajarvi)
plot(leafd_Haapajarvi)
plot(leaft_Haapajarvi)

#The soiltype is unknown. From the map it seems like it is in an area with silt loam, so we replace the NA with that value
soiltype_Haapajarvi[is.na(soiltype_Haapajarvi)] <- 5

#Combine into the soil dataset
soil_data_Haapajarvi <- list(soiltype = wrap(soiltype_Haapajarvi),
                            groundr = wrap(groundr_Haapajarvi))

#Combine into the vegetation dataset
veg_data_Haapajarvi <- list(pai = wrap(pai_Haapajarvi),
                           hgt = wrap(hgt_Haapajarvi),
                           x = wrap(x_Haapajarvi),
                           gsmax = wrap(gsmax_Haapajarvi),
                           leafr = wrap(leafr_Haapajarvi),
                           clump = wrap(clump_Haapajarvi),
                           leafd = wrap(leafd_Haapajarvi),
                           leaft = wrap(leaft_Haapajarvi))

#Remove all objects except the necessary ones
rm(list=setdiff(ls(), c("Tanskarla",
                        "Vols",
                        "Haapajarvi",
                        "elev_Tanskarla",
                        "elev_Vols",
                        "elev_Haapajarvi",
                        "soil_data_Tanskarla",
                        "soil_data_Vols",
                        "soil_data_Haapajarvi",
                        "veg_data_Tanskarla",
                        "veg_data_Vols",
                        "veg_data_Haapajarvi",
                        "xc_Tanskarla",
                        "yc_Tanskarla",
                        "xc_Vols",
                        "yc_Vols",
                        "xc_Haapajarvi",
                        "yc_Haapajarvi")))

#Clear memory
gc()

#Remove all plots
dev.off()

# 2. Running the models -----------------

#Model Tanskarla
micropoint <- runpointmodel(weather = Tanskarla,
                                      reqhgt = 0.15,
                                      dtm = elev_Tanskarla,
                                      vegp = veg_data_Tanskarla,
                                      soilc = soil_data_Tanskarla)

#Save the results into a dataframe and add time
results_Tanskarla <- micropoint$dfo
results_Tanskarla$tme <- as.POSIXct(micropoint$tmeorig)

#Run the snow model
snowmodel_Tanskarla <- runsnowmodel(weather = Tanskarla,
                                    micropoint = micropoint,
                                    dtm = elev_Tanskarla,
                                    vegp = veg_data_Tanskarla,
                                    soilc = soil_data_Tanskarla,
                                    method = "slow")

#Check snow depth - good snow cover in winter, results make sense
sdepth1 <- apply(snowmodel_Tanskarla$groundsnowdepth, 3, mean, na.rm = TRUE)
plot(sdepth1, type = "l", ylim = c(0, 0.2))

#Run the grid model
gridmodel_Tanskarla <- runmicro(micropoint = micropoint,
                                reqhgt = 0.15,
                                dtm = elev_Tanskarla,
                                vegp = veg_data_Tanskarla,
                                soilc = soil_data_Tanskarla,
                                snow = TRUE,
                                snowmod = snowmodel_Tanskarla)

#Add timepoints
gridmodel_Tanskarla$tme <- as.POSIXlt(micropoint$tmeorig, tz = "UTC")

#Save model output
writetonc(gridmodel_Tanskarla, "E:\\Diapause\\Model_outputs\\gridmodel_Tanskarla.nc", elev_Tanskarla, reqhgt = 0.15)

#Load temperature as raster
Tz_Tanskarla <- rast("E:\\Diapause\\Model_outputs\\gridmodel_Tanskarla.nc", "Tz")

#Put coordinates to extract in a dataframe
Coordinates_Tanskarla <- data.frame(x = xc_Tanskarla, y = yc_Tanskarla)

#Extract point data from grid model
Tz <- as.data.frame(t(terra::extract(Tz_Tanskarla, Coordinates_Tanskarla)))
Tz <- as.data.frame(Tz[-1, ])
colnames(Tz) <- "Tanskarla"
Tz$Tanskarla <- Tz$Tanskarla/100

#Add timepoints
Tz$tme <- as.POSIXct(micropoint$tmeorig, tz = "UTC")

plot(Tz$tme, Tz$Tanskarla, type = "l")

#Model Vols
micropoint <- runpointmodel(weather = Vols,
                            reqhgt = 0.15,
                            dtm = elev_Vols,
                            vegp = veg_data_Vols,
                            soilc = soil_data_Vols)

#Save the results into a dataframe and add time
results_Vols <- micropoint$dfo
results_Vols$tme <- as.POSIXct(micropoint$tmeorig)

#Run the snow model
snowmodel_Vols <- runsnowmodel(weather = Vols,
                                    micropoint = micropoint,
                                    dtm = elev_Vols,
                                    vegp = veg_data_Vols,
                                    soilc = soil_data_Vols,
                                    method = "slow")

#Check snow depth - good snow cover in winter, results make sense
sdepth1 <- apply(snowmodel_Vols$groundsnowdepth, 3, mean, na.rm = TRUE)
plot(sdepth1, type = "l", ylim = c(0, 0.2))

#Run the grid model
gridmodel_Vols <- runmicro(micropoint = micropoint,
                                reqhgt = 0.15,
                                dtm = elev_Vols,
                                vegp = veg_data_Vols,
                                soilc = soil_data_Vols,
                                snow = TRUE,
                                snowmod = snowmodel_Vols)

#Add timepoints
gridmodel_Vols$tme <- as.POSIXlt(micropoint$tmeorig, tz = "UTC")

#Save model output
writetonc(gridmodel_Vols, "E:\\Diapause\\Model_outputs\\gridmodel_Vols.nc", elev_Vols, reqhgt = 0.15)

#Load temperature as raster
Tz_Vols <- rast("E:\\Diapause\\Model_outputs\\gridmodel_Vols.nc", "Tz")

#Put coordinates to extract in a dataframe
Coordinates_Vols <- data.frame(x = xc_Vols, y = yc_Vols)

#Extract point data from grid model
Tz_Vols <- as.data.frame(t(terra::extract(Tz_Vols, Coordinates_Vols)))
Tz_Vols <- as.data.frame(Tz_Vols[-1, ])
colnames(Tz_Vols) <- "Vols"
Tz_Vols$Vols <- Tz_Vols$Vols/100

Tz <- cbind(Tz_Vols, Tz)

plot(Tz$tme, Tz$Vols, type = "l")

#Model Haapajarvi
micropoint <- runpointmodel(weather = Haapajarvi,
                            reqhgt = 0.15,
                            dtm = elev_Haapajarvi,
                            vegp = veg_data_Haapajarvi,
                            soilc = soil_data_Haapajarvi)

#Save the results into a dataframe and add time
results_Haapajarvi <- micropoint$dfo
results_Haapajarvi$tme <- as.POSIXct(micropoint$tmeorig)

#Run the snow model
snowmodel_Haapajarvi <- runsnowmodel(weather = Haapajarvi,
                               micropoint = micropoint,
                               dtm = elev_Haapajarvi,
                               vegp = veg_data_Haapajarvi,
                               soilc = soil_data_Haapajarvi,
                               method = "slow")

#Check snow depth - good snow cover in winter, results make sense
sdepth1 <- apply(snowmodel_Haapajarvi$groundsnowdepth, 3, mean, na.rm = TRUE)
plot(sdepth1, type = "l", ylim = c(0, 0.2))

#Run the grid model
gridmodel_Haapajarvi <- runmicro(micropoint = micropoint,
                           reqhgt = 0.15,
                           dtm = elev_Haapajarvi,
                           vegp = veg_data_Haapajarvi,
                           soilc = soil_data_Haapajarvi,
                           snow = TRUE,
                           snowmod = snowmodel_Haapajarvi)

#Add timepoints
gridmodel_Haapajarvi$tme <- as.POSIXlt(micropoint$tmeorig, tz = "UTC")

#Save model output
writetonc(gridmodel_Haapajarvi, "E:\\Diapause\\Model_outputs\\gridmodel_Haapajarvi.nc", elev_Haapajarvi, reqhgt = 0.15)

#Load temperature as raster
Tz_Haapajarvi <- rast("E:\\Diapause\\Model_outputs\\gridmodel_Haapajarvi.nc", "Tz")

#Put coordinates to extract in a dataframe
Coordinates_Haapajarvi <- data.frame(x = xc_Haapajarvi, y = yc_Haapajarvi)

#Extract point data from grid model
Tz_Haapajarvi <- as.data.frame(t(terra::extract(Tz_Haapajarvi, Coordinates_Haapajarvi)))
Tz_Haapajarvi <- as.data.frame(Tz_Haapajarvi[-1, ])
colnames(Tz_Haapajarvi) <- "Haapajarvi"
Tz_Haapajarvi$Haapajarvi <- Tz_Haapajarvi$Haapajarvi/100

Tz <- cbind(Tz_Haapajarvi, Tz)

plot(Tz$tme, Tz$Haapajarvi, type = "l")

#Convert time to character so that it is written correctly
Tz$tme <- as.character(format(Tz$tme))

#Write the file
write.csv(Tz, "C:\\Users\\verspage\\R projects\\Diapause\\Microclimf_Temperatures.csv", row.names = FALSE)

