# Microclimate modeling data collection, Summer 2025, Nadja Verspagen

# In this script, I download data for microclimate models with microclimf and process it to the right shape. The script is divided into different sections reflecting the data types needed for the models.
#All data are extracted for three rural locations (Tanskarla, Vols and Haapajarvi) and three urban locations (Tali, Keskuspuisto and Arabia). The coordinates are defined in the setup. When raster files are needed, they are bounded as a square 100m east, west, north and south around the coordinate.

# 1. Climate data. The model needs hourly climate data (air temperature, humidity, pressure, short- and long-wave radiation, wind speed & direction and precipitation) data is needed. Data is downloaded from Era5
# Era5 data is modeled by the Copernicus Climate Data Centre and can be downloaded and formatted in the correct way through the mcera5 package. Spatial resolution is 0.1° x 0.1° (~9km) and temporal resolution is hourly.
# FMI gridded data exists at a 1x1 km spatial and 3hourly temporal resolution, but is not publicly available. This is why we went for the Era5 data.

# 2. Vegetation data. The vegetation data consists of three input sets:
  # 2.1. Land cover data downloaded manually from Syke (https://sykedata.ymparisto.fi/gisdata-1/maanpeite/scalgomaanpeite/). The data was compiled in 2022 and has a spatial resolution of 2m
  # 2.2. Vegetation height data downloaded from Google Earth Engine (https://nlang.users.earthengine.app/view/global-canopy-height-2020) at a resolution of 10m. The data was recorded in 2020.
  # 2.3. LAI data. 10m resolution LAI data from the Copernicus institute Wekeo vegetation indices dataset (https://wekeo.copernicus.eu/data?view=dataset&dataset=EO%3AEEA%3ADAT%3ACLMS_HRVPP_VI) exists, but it is unavailable for most timepoints and locations needed here. Therefore, we download 500m resolution Modis data (LPDAAC_ECS). Both datasets are available at a roughly daily temporal resolution but contain missing values due to cloud cover. They are mosaiced and averaged monthly. The 500m resolution data is downscaled using orthophotos (RGB and colour-infrared) from the National Land Survey Finland (https://asiointi.maanmittauslaitos.fi/karttapaikka/tiedostopalvelu?lang=en) at a resolution of 0.5m. The picture has been taken between 1-3 years ago.
  # 2.4. Some other input data is needed but these are less important and can be derived from previously downloaded and processed data (landcover and vegetation height). Data are: leaf angle distribution, max stomatal conductance, canopy clumping factor, leaf reflectance (calculated together with soil reflectance in step 5), mean leaf diameter and leaf transmittance. 

# 3.Elevation data downloaded manually from the National land survey Finland (https://asiointi.maanmittauslaitos.fi/karttapaikka/tiedostopalvelu/korkeusmalli?lang=en) at a resolution of 2m 

# 4. Soil data downloaded from soilgrids.org at ~200m resolution and then downscaled

# 5. Reflectance (ground and leaf) data is calculated with albedo data. 500m spatial resolution data is downloaded in script from modis (https://modis.gsfc.nasa.gov/data/dataprod/mod43.php). This data is coarse, but it can be downscaled using the RGB and CIR images also used in 2.3 (LAI data).

# 0. Setup ------------------------

rm(list=ls())

#setting the working directory
setwd("D:\\Diapause")
getwd()

#load packages
library(microclimf) #microclimate modeling
library(microclimdata) #download and process data needed for the modeling
library(mcera5) #download climate data from global mcera database
library(terra) #deal with raster files
library(rgee) #to authorize access to google earth engine
library(sf) #to convert between coordinate systems

#Setting the credentials
#Open credentials file
data(credentials)
credentials

#Change Era5 credentials
credentials[3, 2] = "c8f05ccf-c7f9-4daf-8eab-8d98759bdf2e"
credentials[3, 3] = "794d7006-1264-4772-acc0-82798278e534"

#Change WEkEO credentials
credentials[2, 2] = "nadjajump"
credentials[2, 3] = "TgcxqAjxGKNGkkecHT5Q"

#Change Earthdata credentials
credentials[1, 2] = "nadjajump"
credentials[1, 3] = "1FIF2y1iGtXpiWlbe7lO&"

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

#Bounding coordinates in EPSG:3067 for each location: 100m east, west, north and south of the coordinate
Coordinates_EPSG3067_Bounding <- list(
  #Rural
  "Tanskarla" =    c(xmin = Coordinates_EPSG3067[["Tanskarla"]][["x"]] - 100,
                     xmax = Coordinates_EPSG3067[["Tanskarla"]][["x"]] + 100,
                     ymin = Coordinates_EPSG3067[["Tanskarla"]][["y"]] - 100,
                     ymax = Coordinates_EPSG3067[["Tanskarla"]][["y"]] + 100),
  "Vols" =         c(xmin = Coordinates_EPSG3067[["Vols"]][["x"]] - 100,
                     xmax = Coordinates_EPSG3067[["Vols"]][["x"]] + 100,
                     ymin = Coordinates_EPSG3067[["Vols"]][["y"]] - 100,
                     ymax = Coordinates_EPSG3067[["Vols"]][["y"]] + 100),
  "Haapajarvi" =   c(xmin = Coordinates_EPSG3067[["Haapajarvi"]][["x"]] - 100,
                     xmax = Coordinates_EPSG3067[["Haapajarvi"]][["x"]] + 100,
                     ymin = Coordinates_EPSG3067[["Haapajarvi"]][["y"]] - 100,
                     ymax = Coordinates_EPSG3067[["Haapajarvi"]][["y"]] + 100),
  #Urban
  "Tali" =         c(xmin = Coordinates_EPSG3067[["Tali"]][["x"]] - 100,
                     xmax = Coordinates_EPSG3067[["Tali"]][["x"]] + 100,
                     ymin = Coordinates_EPSG3067[["Tali"]][["y"]] - 100,
                     ymax = Coordinates_EPSG3067[["Tali"]][["y"]] + 100),
  "Keskuspuisto" = c(xmin = Coordinates_EPSG3067[["Keskuspuisto"]][["x"]] - 100,
                     xmax = Coordinates_EPSG3067[["Keskuspuisto"]][["x"]] + 100,
                     ymin = Coordinates_EPSG3067[["Keskuspuisto"]][["y"]] - 100,
                     ymax = Coordinates_EPSG3067[["Keskuspuisto"]][["y"]] + 100),
  "Arabia" =       c(xmin = Coordinates_EPSG3067[["Arabia"]][["x"]] - 100,
                     xmax = Coordinates_EPSG3067[["Arabia"]][["x"]] + 100,
                     ymin = Coordinates_EPSG3067[["Arabia"]][["y"]] - 100,
                     ymax = Coordinates_EPSG3067[["Arabia"]][["y"]] + 100)
)

#Some systems uses the EPSG:4326 coordinate system, so convert the list of coordinates
#First convert the list to a dataframe
coords <- as.data.frame(do.call(rbind, Coordinates_EPSG3067))
coords$Site <- rownames(coords)
rownames(coords) <- NULL

#Create an sf object with the original CRS (EPSG3067)
coords <- st_as_sf(coords, coords = c("x", "y"), crs = 3067)

#Transform
coords <- st_transform(coords, crs = 4326)

#Back into list
Coordinates_EPSG4326 <- setNames(
  asplit(st_coordinates(coords), 1),
  coords$Site
)

#Remove the intermediate object
rm(coords)

#Do the same for the bounding box
#First set the bounding box coordinates to a polygon
bbox_to_polygon <- function(bbox, crs) {
  
  # Extract coordinates
  xmin <- bbox[1]; xmax <- bbox[2]; ymin <- bbox[3]; ymax <- bbox[4]
  
  # Define corners in clockwise order
  coords <- matrix(c(
    xmin, ymin,
    xmax, ymin,
    xmax, ymax,
    xmin, ymax,
    xmin, ymin
  ), ncol = 2, byrow = TRUE)
  
  # Create polygon
  st_polygon(list(coords)) |> 
    st_sfc(crs = crs)
}

# Apply to all sites and create sf object
bbox_sf <- do.call(rbind, lapply(names(Coordinates_EPSG3067_Bounding), function(name) {
  poly <- bbox_to_polygon(Coordinates_EPSG3067_Bounding[[name]], crs = 3067)
  st_sf(site = name, geometry = poly)
}))

#Do the transformation
bbox_sf <- st_transform(bbox_sf, crs = 4326)

#Convert back to a list
Coordinates_EPSG4326_Bounding <- lapply(1:nrow(bbox_sf), function(i) {
  bb <- st_bbox(bbox_sf[i, ])
  setNames(as.vector(bb), names(bb))
})
names(Coordinates_EPSG4326_Bounding) <- bbox_sf$site

rm(bbox_sf)
rm(bbox_to_polygon)

#Set the time periods. We compensate for leap years by setting the end date to 1 day earlier in the year
Time <- list(
  "Winter1" =  c(st_time = as.POSIXlt("2015-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2016-05-22 23:00", tz = "UTC")),
  "Winter2" =  c(st_time = as.POSIXlt("2016-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2017-05-23 23:00", tz = "UTC")),
  "Winter3" =  c(st_time = as.POSIXlt("2017-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2018-05-23 23:00", tz = "UTC")),
  "Winter4" =  c(st_time = as.POSIXlt("2018-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2019-05-23 23:00", tz = "UTC")),
  "Winter5" =  c(st_time = as.POSIXlt("2019-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2020-05-22 23:00", tz = "UTC")),
  "Winter6" =  c(st_time = as.POSIXlt("2020-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2021-05-23 23:00", tz = "UTC")),
  "Winter7" =  c(st_time = as.POSIXlt("2021-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2022-05-23 23:00", tz = "UTC")),
  "Winter8" =  c(st_time = as.POSIXlt("2022-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2023-05-23 23:00", tz = "UTC")),
  "Winter9" =  c(st_time = as.POSIXlt("2023-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2024-05-22 23:00", tz = "UTC")),
  "Winter10" = c(st_time = as.POSIXlt("2024-09-04 00:00", tz = "UTC"),
                 en_time = as.POSIXlt("2025-05-23 23:00", tz = "UTC"))
)

#Load functions
#Function to build the request
Era5_Request_Function <- function(Site, Winter) {
  build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                     xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                     ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                     ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                     start_time = Time[[paste(Winter)]][["st_time"]],
                     end_time = Time[[paste(Winter)]][["en_time"]],
                     outfile_name = paste(Site, Winter, sep = "_"))
}

#Get the soil type from downloaded data
getsoiltypeR <- function(bulkden, clay, sand, silt) {
  bdensd <- 0.08835813
  claysd <- 0.1378817
  sandsd <- 0.237984
  siltsd <- 0.192472
  
  bulkv <- c(1.597779, 1.587082, 1.578984, 1.513506,
             1.358636, 1.617506, 1.529643, 1.472509,
             1.642237, 1.670682, 1.604273)
  clayv <- c(0, 0.075, 0.15, 0.25, 0.175, 0.275,
             0.325, 0.275, 0.3, 0.35, 0.5)
  sandv <- c(0.5, 0.8, 0.7, 0.5, 0.35, 0.5, 0.75,
             0.3, 0.55, 0.1, 0.1)
  siltv <- c(0, 0.15, 0.2, 0.3, 0.65, 0.2, 0.3,
             0.5, 0.1, 0.1, 0.1)
  
  rows <- nrow(bulkden)
  cols <- ncol(bulkden)
  soiltype <- matrix(NA_integer_, rows, cols)
  
  for (i in seq_len(rows)) {
    for (j in seq_len(cols)) {
      if (is.na(bulkden[i, j]) || is.na(clay[i, j]) || 
          is.na(sand[i, j]) || is.na(silt[i, j])) {
        soiltype[i, j] <- NA_integer_
      } else {
        difs <- Inf
        bestk <- NA_integer_
        for (k in seq_along(bulkv)) {
          difn <- abs(bulkden[i, j] - bulkv[k]) / bdensd +
            abs(clay[i, j]    - clayv[k]) / claysd +
            abs(sand[i, j]    - sandv[k]) / sandsd +
            abs(silt[i, j]    - siltv[k]) / siltsd
          if (difn < difs) {
            difs <- difn
            bestk <- k
          }
        }
        soiltype[i, j] <- bestk
      }
    }
  }
  soiltype
}

soildata_gettype <- function(soildata) {
  bden <- soildata[[1]] / 100
  clay <- soildata[[2]] / 1000
  sand <- soildata[[3]] / 1000
  silt <- soildata[[4]] / 1000
  
  # compute soil type classification matrix
  soil_matrix <- getsoiltypeR(as.matrix(bden, wide = TRUE),
                              as.matrix(clay, wide = TRUE),
                              as.matrix(sand, wide = TRUE),
                              as.matrix(silt, wide = TRUE))
  
  # create raster with same geometry as bden
  soiltype <- rast(bden)
  values(soiltype) <- as.vector(soil_matrix)
  
  return(soiltype)
}

# 1. Era5 Temperature data ------------------------
  #1.1 Downloading data for our period of interest in the 10 past years to look for cold and warm winters -------------------------------

  #Set the credentials
  ecmwfr::wf_set_key(user = credentials[3, 2], key = credentials[3, 3])
  uid <- "c8f05ccf-c7f9-4daf-8eab-8d98759bdf2e"

  #Set the destination path
  file_path <- "D:\\Diapause\\Era5_ClimateData"

  #Initialize a list to store the Era5 requests
  Era5_Request <- list()

  #Run through all the sites and winters and make the request for each combination
  for (Site in names(Coordinates_EPSG4326_Bounding)) {
    for (Winter in names(Time)) {
      Era5_Request[[paste0(Site, "_", Winter)]] <- Era5_Request_Function(Site, Winter)
    }
  }

  #download the data
  #Rural
  #request_era5(request = Era5_Request[["Tanskarla_Winter1"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter2"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter3"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter4"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter5"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter6"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter7"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter8"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter9"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla_Winter10"]], uid = uid, out_path = file_path, combine = TRUE)

  #request_era5(request = Era5_Request[["Vols_Winter1"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter2"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter3"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter4"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter5"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter6"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter7"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter8"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter9"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Vols_Winter10"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)

  #request_era5(request = Era5_Request[["Haapajarvi_Winter1"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter2"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter3"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter4"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter5"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter6"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter7"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter8"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter9"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi_Winter10"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)

  #Urban
  #request_era5(request = Era5_Request[["Tali_Winter1"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter2"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter3"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter4"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter5"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter6"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter7"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter8"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter9"]], uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali_Winter10"]], uid = uid, out_path = file_path, combine = TRUE)

  #request_era5(request = Era5_Request[["Keskuspuisto_Winter1"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter2"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter3"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter4"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter5"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter6"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter7"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter8"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter9"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto_Winter10"]], uid = uid, out_path = file_path, combine = TRUE)

  #request_era5(request = Era5_Request[["Arabia_Winter1"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter2"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter3"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter4"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter5"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter6"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter7"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter8"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter9"]], uid = uid, out_path = file_path, combine = TRUE)
  #request_era5(request = Era5_Request[["Arabia_Winter10"]], uid = uid, out_path = file_path, combine = TRUE)

  #Make a list for the temperature data
  Era5_Data <- list()

  #Extract temperature data for all sites and winters from the downloaded files
  for (Site in names(Coordinates_EPSG4326)) {
   for (Winter in names(Time)[1:4]) {
    
      #Extract the data
      Era5_Data[[paste0(Site, "_", Winter)]] <- extract_clim(nc = paste0(file_path, "\\", Site, "_", Winter, "_201.nc"),
                                                            long = Coordinates_EPSG4326[[paste(Site)]][["X"]],
                                                             lat = Coordinates_EPSG4326[[paste(Site)]][["Y"]],
                                                             start_time = Time[[paste(Winter)]][["st_time"]],
                                                             end_time = Time[[paste(Winter)]][["en_time"]],
                                                             format = "microclimf")
    
      #Some radiation values are below 0. We set them to 0.
      Era5_Data[[paste0(Site, "_", Winter)]]$swdown[Era5_Data[[paste0(Site, "_", Winter)]]$swdown < 0] <- 0
      Era5_Data[[paste0(Site, "_", Winter)]]$difrad[Era5_Data[[paste0(Site, "_", Winter)]]$difrad < 0] <- 0
    
    }
  }
  
  #Extract temperature data for all sites and winters from the downloaded files
  for (Site in names(Coordinates_EPSG4326)) {
    for (Winter in names(Time)[6]) {
      
      #Extract the data
      Era5_Data[[paste0(Site, "_", Winter)]] <- extract_clim(nc = paste0(file_path, "\\", Site, "_", Winter, "_20.nc"),
                                                             long = Coordinates_EPSG4326[[paste(Site)]][["X"]],
                                                             lat = Coordinates_EPSG4326[[paste(Site)]][["Y"]],
                                                             start_time = Time[[paste(Winter)]][["st_time"]],
                                                             end_time = Time[[paste(Winter)]][["en_time"]],
                                                             format = "microclimf")
      
      #Some radiation values are below 0. We set them to 0.
      Era5_Data[[paste0(Site, "_", Winter)]]$swdown[Era5_Data[[paste0(Site, "_", Winter)]]$swdown < 0] <- 0
      Era5_Data[[paste0(Site, "_", Winter)]]$difrad[Era5_Data[[paste0(Site, "_", Winter)]]$difrad < 0] <- 0
      
    }
  }

  #Extract temperature data for all sites and winters from the downloaded files
  for (Site in names(Coordinates_EPSG4326)) {
    for (Winter in names(Time)[6:10]) {
    
      #Extract the data
      Era5_Data[[paste0(Site, "_", Winter)]] <- extract_clim(nc = paste0(file_path, "\\", Site, "_", Winter, "_202.nc"),
                                                             long = Coordinates_EPSG4326[[paste(Site)]][["X"]],
                                                             lat = Coordinates_EPSG4326[[paste(Site)]][["Y"]],
                                                             start_time = Time[[paste(Winter)]][["st_time"]],
                                                             end_time = Time[[paste(Winter)]][["en_time"]],
                                                             format = "microclimf")
    
      #Some radiation values are below 0. We set them to 0.
      Era5_Data[[paste0(Site, "_", Winter)]]$swdown[Era5_Data[[paste0(Site, "_", Winter)]]$swdown < 0] <- 0
      Era5_Data[[paste0(Site, "_", Winter)]]$difrad[Era5_Data[[paste0(Site, "_", Winter)]]$difrad < 0] <- 0
    
    }
  }

  #Create an empty dataframe for the mean temperatures
  Mean_Temperatures <- data.frame(matrix(ncol = 6, nrow = 0))
  colnames(Mean_Temperatures) <- c("Mean", "Min", "Max", "Site", "Winter")

  #Create a loop to calculate the mean temperatures
  for(SiteWinter in names(Era5_Data)) {
  
    #Mean temperature for each site and winter
    Means <- Era5_Data[[paste0(SiteWinter)]] %>% summarise(Mean = mean(temp),
                                                           Min = min(temp),
                                                           Max = max(temp))
  
    #Add the site column
    Means$Site <- strsplit(paste0(SiteWinter), '_', fixed=TRUE)[[1]][[1]]
  
    #Add the winter column
    Means$Winter <- strsplit(paste0(SiteWinter), '_', fixed=TRUE)[[1]][[2]]
  
    #Add to the final dataframe
    Mean_Temperatures <- rbind(Mean_Temperatures, Means)

  }

  #Add Population
  Mean_Temperatures$Population <- NA

  for (i in 1:nrow(Mean_Temperatures)) {
    Mean_Temperatures$Population[[i]] <- if (Mean_Temperatures$Site[[i]] == "Tanskarla") {"Rural"} else if (Mean_Temperatures$Site[[i]] == "Vols") {"Rural"} else if (Mean_Temperatures$Site[[i]] == "Haapajarvi") {"Rural"} else {"Urban"}
  }

  #Take the mean per population
  Mean_Temperatures <- Mean_Temperatures %>% group_by(Population, Winter) %>% summarise(Mean = mean(Mean),
                                                                                            Min = min(Min),
                                                                                            Max = max(Max))

  #We will model the 2 coldest (by mean temperature) and 2 warmest winters of the past 10 winters.
  #Warmest are winters 5 (2019-2020) and 10 (2024-2025)
  #Coldest are winters 7 (2021-2022) and 9 (2023-2024)
  
  Time <- Time[c("Winter5", "Winter7", "Winter9", "Winter10")]

  #1.2 Save only selected winters and increase the timeframe ------------------------------
  #Microclimf only works for full months, so we have to model between September - May for the selected winters.
  #This means that for the selected winters, we have to re-download the September and May data.
  
  Time_Model <- list(
    "Winter5" =  c(st_time = as.POSIXlt("2019-09-01 00:00", tz = "UTC"),
                   en_time = as.POSIXlt("2020-05-31 23:00", tz = "UTC")),
    "Winter7" =  c(st_time = as.POSIXlt("2021-09-01 00:00", tz = "UTC"),
                   en_time = as.POSIXlt("2022-05-31 23:00", tz = "UTC")),
    "Winter9" =  c(st_time = as.POSIXlt("2023-09-01 00:00", tz = "UTC"),
                   en_time = as.POSIXlt("2024-05-31 23:00", tz = "UTC")),
    "Winter10" = c(st_time = as.POSIXlt("2024-09-01 00:00", tz = "UTC"),
                   en_time = as.POSIXlt("2025-05-31 23:00", tz = "UTC"))
  )
  
  
  #Initialize a list to store the Era5 requests
  Era5_Request <- list()
  
  #Run through all the sites and winters and make the request for each combination
  for (Site in names(Coordinates_EPSG4326_Bounding)) {
    Era5_Request[[paste0(Site)]][["Winter5"]]$September = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2019-09-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2019-09-30 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
    Era5_Request[[paste0(Site)]][["Winter5"]]$May = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2020-05-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2020-05-31 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
    Era5_Request[[paste0(Site)]][["Winter7"]]$September = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2021-09-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2021-09-30 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
    Era5_Request[[paste0(Site)]][["Winter7"]]$May = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2022-05-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2022-05-31 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
    Era5_Request[[paste0(Site)]][["Winter9"]]$September = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2023-09-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2023-09-30 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
    Era5_Request[[paste0(Site)]][["Winter9"]]$May = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2024-05-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2024-05-31 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
    Era5_Request[[paste0(Site)]][["Winter10"]]$September = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2024-09-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2024-09-30 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
    Era5_Request[[paste0(Site)]][["Winter10"]]$May = build_era5_request(xmin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmin"]],
                                                                             xmax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["xmax"]],
                                                                             ymin = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymin"]],
                                                                             ymax = Coordinates_EPSG4326_Bounding[[paste(Site)]][["ymax"]],
                                                                             start_time = as.POSIXlt("2025-05-01 00:00", tz = "UTC"),
                                                                             end_time = as.POSIXlt("2025-05-31 23:00", tz = "UTC"),
                                                                             outfile_name = paste(Site, "Winter5", sep = "_"))
  }
  
  #download the data
  #Rural
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter5"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter5"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter7"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter7"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter9"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter9"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter10"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tanskarla"]][["Winter10"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  
  #request_era5(request = Era5_Request[["Vols"]][["Winter5"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols"]][["Winter5"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols"]][["Winter7"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols"]][["Winter7"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols"]][["Winter9"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols"]][["Winter9"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols"]][["Winter10"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Vols"]][["Winter10"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter5"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter5"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter7"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter7"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter9"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter9"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter10"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Haapajarvi"]][["Winter10"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  
  #Urban
  #request_era5(request = Era5_Request[["Tali"]][["Winter5"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali"]][["Winter5"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali"]][["Winter7"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali"]][["Winter7"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali"]][["Winter9"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali"]][["Winter9"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali"]][["Winter10"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Tali"]][["Winter10"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter5"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter5"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter7"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter7"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter9"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter9"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter10"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Keskuspuisto"]][["Winter10"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  
  #request_era5(request = Era5_Request[["Arabia"]][["Winter5"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Arabia"]][["Winter5"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Arabia"]][["Winter7"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Arabia"]][["Winter7"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Arabia"]][["Winter9"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Arabia"]][["Winter9"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Arabia"]][["Winter10"]]$September, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  #request_era5(request = Era5_Request[["Arabia"]][["Winter10"]]$May, uid = uid, out_path = file_path, combine = TRUE, overwrite = TRUE)
  
  #Make a list for the temperature data
  Era5_Data <- list()
  
  #Extract temperature data for all sites and winters from the downloaded files
  for (Site in names(Coordinates_EPSG4326)) {
    for (Winter in names(Time_Model)[1]) {
      
      #Extract the data
      Era5_Data[[paste0(Site, "_", Winter)]] <- extract_clim(nc = paste0(file_path, "\\", Site, "_", Winter, "_20.nc"),
                                                             long = Coordinates_EPSG4326[[paste(Site)]][["X"]],
                                                             lat = Coordinates_EPSG4326[[paste(Site)]][["Y"]],
                                                             start_time = Time_Model[[paste(Winter)]][["st_time"]],
                                                             end_time = Time_Model[[paste(Winter)]][["en_time"]],
                                                             format = "microclimf")
      
      #Some radiation values are below 0. We set them to 0.
      Era5_Data[[paste0(Site, "_", Winter)]]$swdown[Era5_Data[[paste0(Site, "_", Winter)]]$swdown < 0] <- 0
      Era5_Data[[paste0(Site, "_", Winter)]]$difrad[Era5_Data[[paste0(Site, "_", Winter)]]$difrad < 0] <- 0
      
    }
  }
  
  #Extract temperature data for all sites and winters from the downloaded files
  for (Site in names(Coordinates_EPSG4326)) {
    for (Winter in names(Time_Model)[2:4]) {
      
      #Extract the data
      Era5_Data[[paste0(Site, "_", Winter)]] <- extract_clim(nc = paste0(file_path, "\\", Site, "_", Winter, "_202.nc"),
                                                             long = Coordinates_EPSG4326[[paste(Site)]][["X"]],
                                                             lat = Coordinates_EPSG4326[[paste(Site)]][["Y"]],
                                                             start_time = Time_Model[[paste(Winter)]][["st_time"]],
                                                             end_time = Time_Model[[paste(Winter)]][["en_time"]],
                                                             format = "microclimf")
      
      #Some radiation values are below 0. We set them to 0.
      Era5_Data[[paste0(Site, "_", Winter)]]$swdown[Era5_Data[[paste0(Site, "_", Winter)]]$swdown < 0] <- 0
      Era5_Data[[paste0(Site, "_", Winter)]]$difrad[Era5_Data[[paste0(Site, "_", Winter)]]$difrad < 0] <- 0
      
    }
  }
  
#Save the temperature data files. When loading the files
data.table::fwrite(Era5_Data[["Tanskarla_Winter5"]], "D:\\Diapause\\Final_Files\\Tanskarla\\Tanskarla_Winter5_Era5_Data.csv", row.names=FALSE)
data.table::fwrite(Era5_Data[["Vols_Winter5"]], "D:\\Diapause\\Final_Files\\Vols\\Vols_Winter5_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Haapajarvi_Winter5"]], "D:\\Diapause\\Final_Files\\Haapajarvi\\Haapajarvi_Winter5_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Tali_Winter5"]], "D:\\Diapause\\Final_Files\\Tali\\Tali_Winter5_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Keskuspuisto_Winter5"]], "D:\\Diapause\\Final_Files\\Keskuspuisto\\Keskuspuisto_Winter5_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Arabia_Winter5"]], "D:\\Diapause\\Final_Files\\Arabia\\Arabia_Winter5_Era5_Data.csv", row.names=FALSE, )

data.table::fwrite(Era5_Data[["Tanskarla_Winter7"]], "D:\\Diapause\\Final_Files\\Tanskarla\\Tanskarla_Winter7_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Vols_Winter7"]], "D:\\Diapause\\Final_Files\\Vols\\Vols_Winter7_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Haapajarvi_Winter7"]], "D:\\Diapause\\Final_Files\\Haapajarvi\\Haapajarvi_Winter7_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Tali_Winter7"]], "D:\\Diapause\\Final_Files\\Tali\\Tali_Winter7_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Keskuspuisto_Winter7"]], "D:\\Diapause\\Final_Files\\Keskuspuisto\\Keskuspuisto_Winter7_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Arabia_Winter7"]], "D:\\Diapause\\Final_Files\\Arabia\\Arabia_Winter7_Era5_Data.csv", row.names=FALSE, )

data.table::fwrite(Era5_Data[["Tanskarla_Winter9"]], "D:\\Diapause\\Final_Files\\Tanskarla\\Tanskarla_Winter9_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Vols_Winter9"]], "D:\\Diapause\\Final_Files\\Vols\\Vols_Winter9_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Haapajarvi_Winter9"]], "D:\\Diapause\\Final_Files\\Haapajarvi\\Haapajarvi_Winter9_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Tali_Winter9"]], "D:\\Diapause\\Final_Files\\Tali\\Tali_Winter9_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Keskuspuisto_Winter9"]], "D:\\Diapause\\Final_Files\\Keskuspuisto\\Keskuspuisto_Winter9_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Arabia_Winter9"]], "D:\\Diapause\\Final_Files\\Arabia\\Arabia_Winter9_Era5_Data.csv", row.names=FALSE, )

data.table::fwrite(Era5_Data[["Tanskarla_Winter10"]], "D:\\Diapause\\Final_Files\\Tanskarla\\Tanskarla_Winter10_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Vols_Winter10"]], "D:\\Diapause\\Final_Files\\Vols\\Vols_Winter10_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Haapajarvi_Winter10"]], "D:\\Diapause\\Final_Files\\Haapajarvi\\Haapajarvi_Winter10_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Tali_Winter10"]], "D:\\Diapause\\Final_Files\\Tali\\Tali_Winter10_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Keskuspuisto_Winter10"]], "D:\\Diapause\\Final_Files\\Keskuspuisto\\Keskuspuisto_Winter10_Era5_Data.csv", row.names=FALSE, )
data.table::fwrite(Era5_Data[["Arabia_Winter10"]], "D:\\Diapause\\Final_Files\\Arabia\\Arabia_Winter10_Era5_Data.csv", row.names=FALSE, )

#Remove objects that we don't need anymore from the working environment
rm(file_path)
rm(uid)
rm(Era5_Request_Function)
rm(Era5_Request)
rm(Site)
rm(Winter)
rm(Mean_Temperatures)
rm(Means)
rm(i)
rm(SiteWinter)

# 2. Vegetation parameters ---------------------------------
  # 2.1 Land cover data from Syke -------------

  #Load the raster
  Landcover_Finland <- rast("D:\\Diapause\\Syke_LandcoverData\\landcover_scalgo_2022.tif")
  
  #The dataframe is stored as numerical instead of categorical. Make a dataframe with landcover levels
  Landcover_Levels <- data.frame(ID = c(111, 112, 120, 130, 211, 212, 220, 310, 410, 510),
                              category = c("paved road",
                                           "unpaved road",
                                           "building",
                                           "other impervious land",
                                           "field",
                                           "shallow vegetation",
                                           "dense vegetation",
                                           "bare rock",
                                           "bare land",
                                           "permanent water bodies"))
  
  #Set the categories and check
  levels(Landcover_Finland) <- Landcover_Levels
  levels(Landcover_Finland)
  
  #We set all water bodies to NA
  Landcover_Finland[Landcover_Finland == 510] <- NA  # set permanent water bodies to NA'
  
  #Plot. It looks good now
  plot(Landcover_Finland, col=rev(map.pal("viridis", 100)))
  
  #Write the raster
  writeRaster(Landcover_Finland, "D:\\Diapause\\Syke_LandcoverData\\landcover_scalgo_2022_processed.tif", overwrite = TRUE)
  
  #Remove intermediate dataframe
  rm(Landcover_Levels)
  
  Landcover <- list()
  
  #We need landcover files for the bounding boxes
  for (Site in names(Coordinates_EPSG3067_Bounding)) {
    
    #Set extent
    e <- ext(Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmin"]],
             Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmax"]],
             Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymin"]],
             Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymax"]])
    
    #Create an empty raster to serve as a mask
    r <- rast(e)
    crs(r) <- "EPSG:3067"
    
    #Crop the Finland landcover raster to the right extent
    Landcover[[paste(Site)]] <- crop(Landcover_Finland, e)
    
    #Save
    writeRaster(Landcover[[paste(Site)]],
                paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Landcover_Data.tif"),
                overwrite = TRUE)
    
    #Remove intermediate objects
    rm(e)
    rm(r)
    
  }
  
  #Plot some to check that everything is okay
  plot(Landcover[["Vols"]])
  plot(Landcover[["Keskuspuisto"]])

  # 2.2 Vegetation height --------------------
  
  #Python and the necessary packages had to be installed beforehand following the microclimdata vignette
  
  #Set the path to python
  pathtopython<-"C:/Python3115/"
  
  #Install google earth engine
  #rgee::ee_install()
  
  #Connect to google earth engine
  ee_Authenticate()
  
  #Set the google drive folder to use
  GoogleDrivefolder <- "MicroclimateModeling"
  
  #Set the earth engine project
  projectname<-'microclimatenadja'

  #Download the files to google drive. Then manually copy to folder E:\\Diapause\\EE_VegetationHeightData\\ and to the final files folder
  for (Site in names(Coordinates_EPSG3067_Bounding)) {
    
    #Set extent
    e <- ext(Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmin"]],
             Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmax"]],
             Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymin"]],
             Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymax"]])
    
    #Create an empty raster to serve as a mask
    r <- rast(e)
    crs(r) <- "EPSG:3067"
    
    #Run the download function
    vegheight_download(r, GoogleDrivefolder, pathtopython, projectname)
    
  }
  
  #Load the files and plot them to see if everything is correct
  VegetationHeight <- list()
  
  for(Site in names(Coordinates_EPSG3067)) {
  VegetationHeight[[paste(Site)]] = rast(paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_canopyHeight_Data.tif"))
  plot(VegetationHeight[[paste(Site)]])
  }
  
  #Remove objects we don't need anymore
  rm(e)
  rm(r)
  rm(GoogleDrivefolder)
  rm(projectname)
  rm(Site)
  
  # 2.3 Leaf area index (LAI) -------------
  
  #LAI data changes over time, so we compile it for a 30-31 day interval
  Time_Extended <- list(
    "Winter5_Period1" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2019-09-01", tz = "UTC"),
    "Winter5_Period2" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2019-10-01", tz = "UTC"),
    "Winter5_Period3" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2019-11-01", tz = "UTC"),
    "Winter5_Period4" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2019-12-01", tz = "UTC"),
    "Winter5_Period5" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2020-01-01", tz = "UTC"),
    "Winter5_Period6" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2020-01-31", tz = "UTC"),
    "Winter5_Period7" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2020-03-02", tz = "UTC"),
    "Winter5_Period8" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2020-04-01", tz = "UTC"),
    "Winter5_Period9" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2020-05-02", tz = "UTC"),
    
    "Winter7_Period1" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2021-09-01", tz = "UTC"),
    "Winter7_Period2" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2021-10-01", tz = "UTC"),
    "Winter7_Period3" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2021-10-31", tz = "UTC"),
    "Winter7_Period4" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2021-12-01", tz = "UTC"),
    "Winter7_Period5" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2021-12-31", tz = "UTC"),
    "Winter7_Period6" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2022-01-30", tz = "UTC"),
    "Winter7_Period7" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2022-03-02", tz = "UTC"),
    "Winter7_Period8" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2022-04-01", tz = "UTC"),
    "Winter7_Period9" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2022-05-01", tz = "UTC"),
    
    "Winter9_Period1" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2023-09-01", tz = "UTC"),
    "Winter9_Period2" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2023-10-01", tz = "UTC"),
    "Winter9_Period3" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2023-11-01", tz = "UTC"),
    "Winter9_Period4" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2023-12-01", tz = "UTC"),
    "Winter9_Period5" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2023-01-01", tz = "UTC"),
    "Winter9_Period6" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2024-01-31", tz = "UTC"),
    "Winter9_Period7" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2024-03-02", tz = "UTC"),
    "Winter9_Period8" = as.POSIXlt(c(0:30) * 3600 * 24, origin = "2024-04-01", tz = "UTC"),
    "Winter9_Period9" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2024-05-02", tz = "UTC"),
    
    "Winter10_Period1" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2024-09-01", tz = "UTC"),
    "Winter10_Period2" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2024-10-01", tz = "UTC"),
    "Winter10_Period3" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2024-10-31", tz = "UTC"),
    "Winter10_Period4" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2024-12-01", tz = "UTC"),
    "Winter10_Period5" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2024-12-31", tz = "UTC"),
    "Winter10_Period6" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2025-01-30", tz = "UTC"),
    "Winter10_Period7" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2025-03-02", tz = "UTC"),
    "Winter10_Period8" = as.POSIXlt(c(0:28) * 3600 * 24, origin = "2025-04-01", tz = "UTC"),
    "Winter10_Period9" = as.POSIXlt(c(0:29) * 3600 * 24, origin = "2025-05-01", tz = "UTC")
  )
  
  #The resolution for the LAI data is higher than the area of the sites, so we download the data for an area large enough to cover all sites (urban and rural separately) and crop to the sites later.
  
  #Rural
  #Set the extent to cover all sites
  e <- ext(Coordinates_EPSG3067_Bounding[["Vols"]][["xmin"]],
           Coordinates_EPSG3067_Bounding[["Tanskarla"]][["xmax"]],
           Coordinates_EPSG3067_Bounding[["Tanskarla"]][["ymin"]],
           Coordinates_EPSG3067_Bounding[["Haapajarvi"]][["ymax"]])
  
  #Make a raster out of it
  r <- rast(e)
  crs(r) <- "EPSG:3067"
  
  #Download modis data for the right area and timeperiod
  for(time in names(Time_Extended)) {
      
    #Set the path to save the files
    pathout <- (paste0("D:\\Diapause\\Modis_LAIData\\Rural\\", time, "\\"))
    
    #Make the folder
    dir.create(pathout)
    
    #Set the timeperiods
    tme <- Time_Extended[[paste(time)]]
    
    lai_download(r, tme, reso = 500, pathout, credentials, pathtopython)
    
  }
  
  #Crop the landcover data to the right size
  Landcover_Rural <- crop(Landcover_Finland, r)
  plot(Landcover_Rural)
  
  #Use the landcover data as a mask to mosaic all files per month into 1 layer. This helps to cover up missing data.
  LAI_Rural <- list()
  for(time in names(Time_Extended)) {
    LAI_Rural[[paste0(time)]] <- lai_mosaic(Landcover_Rural, paste0("D:\\Diapause\\Modis_LAIData\\Rural\\", time, "\\"), reso = 500, msk = TRUE)
  }
  
  #Make a multi-layered raster for each location and winter
  for(Winter in names(Time_Model)) {
    
    #Make into a multi-layered raster for each winter
    obj <- c(LAI_Rural[[paste0(Winter,"_Period1")]],
             LAI_Rural[[paste0(Winter,"_Period2")]],
             LAI_Rural[[paste0(Winter,"_Period3")]],
             LAI_Rural[[paste0(Winter,"_Period4")]],
             LAI_Rural[[paste0(Winter,"_Period5")]],
             LAI_Rural[[paste0(Winter,"_Period6")]],
             LAI_Rural[[paste0(Winter,"_Period7")]],
             LAI_Rural[[paste0(Winter,"_Period8")]],
             LAI_Rural[[paste0(Winter,"_Period9")]])
    
    #Give names (period 1 to 9)
    names(obj) <- sprintf("Period%01d", 1:9)
    
    #fill missing values temporally
    obj <- lai_seasonadj(obj)
    
    #Plot to check if everything looks ok
    plot(obj)
    
    #Assign back to the correct name
    assign(paste0("LAI_Rural_", Winter), obj)
  
  }
  
  #Remove intermediate object
  rm(obj)
  
  #We can fill missing values and downscale the LAI layers by using orthophotos downloaded from the National Land Survey Finland
  
  #Load the pictures
  CIR_Rural <- merge(rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4113G.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4113H.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4114G.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4131A.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4131B.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4131C.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4131D.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4132A.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\CIR\\L4132C.jp2"))
  RGB_Rural <- merge(rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4113G.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4113H.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4114G.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4131A.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4131B.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4131C.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4131D.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4132A.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Rural\\RGB\\L4132C.jp2"))
  
  #Crop
  #CIR_Rural <- crop(CIR_Rural, Landcover_Rural)
  #RGB_Rural <- crop(RGB_Rural, Landcover_Rural)
  CIR_Rural <- rast("CIR_Rural.tif")
  RGB_Rural <- rast("RGB_Rural.tif")
  
  #Set the temporary directory to save files
  tmpdir <- "D:\\Temporary"
  Sys.setenv(TMPDIR = tmpdir)
  terraOptions(tempdir = tmpdir)
  
  Sys.getenv("TMPDIR")
  terraOptions()$tempdir
  
  gc()
  
  for(Winter in names(Time_Model)) {
    
    #Fill and rescale the LAI data based on the CIR and RGB images
    lai <- get(paste0("LAI_Rural_", Winter))
    obj <- lai_fromndvi(RGB_Rural, CIR_Rural, lai)
  
    #Crop and write the final files
    for(Site in names(Coordinates_EPSG3067_Bounding[c(1:3)])) {
    
      #Set the extent
      e <- ext(Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmin"]],
               Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmax"]],
               Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymin"]],
               Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymax"]])
    
      #Make a raster out of it
      r <- rast(e)
      crs(r) <- "EPSG:3067"
    
      #Write the raster
      writeRaster(crop(obj, r), paste0(Site, "_LAI_", Winter, "_Data.tif"), overwrite = TRUE)
      
      #Assign back to the correct name
      assign(paste0("LAI_Rural_", Winter), obj)
      
      gc()
    
    }
    
  }
  
  
  #Urban
  
  #Set the extent to cover all sites
  e <- ext(Coordinates_EPSG3067_Bounding[["Tali"]][["xmin"]],
           Coordinates_EPSG3067_Bounding[["Arabia"]][["xmax"]],
           Coordinates_EPSG3067_Bounding[["Keskuspuisto"]][["ymin"]],
           Coordinates_EPSG3067_Bounding[["Tali"]][["ymax"]])
  
  #Make a raster out of it
  r <- rast(e)
  crs(r) <- "EPSG:3067"
  
  #Download modis data for the right area and timeperiod
  for(Time in names(Time_Extended)) {
    
    #Set the path to save the files
    pathout <- (paste0("D:\\Diapause\\Modis_LAIData\\Urban\\", Time, "\\"))
    
    #Make the folder
    dir.create(pathout)
    
    #Set the timeperiods
    tme <- Time_Extended[[paste(Time)]]
    
    lai_download(r, tme, reso = 500, pathout, credentials, pathtopython)
    
  }
  
  #Crop the landcover data to the right size
  Landcover_Urban <- crop(Landcover_Finland, r)
  
  #Use the landcover data as a mask to mosaic all files per month into 1 layer. This helps to cover up missing data.
  LAI_Urban <- list()
  for(time in names(Time_Extended)) {
    LAI_Urban[[paste0(time)]] <- lai_mosaic(Landcover_Urban, paste0("D:\\Diapause\\Modis_LAIData\\Urban\\", time, "\\"), reso = 500, msk = TRUE)
  }
  
  #Make a multi-layered raster for each location and winter
  for(Winter in names(Time_Model)) {
    
    #Give the object a temporary name
    obj <- paste0("LAI_Urban_", Winter)
    
    #Make into a multi-layered raster for each winter
    obj <- c(LAI_Urban[[paste0(Winter,"_Period1")]],
             LAI_Urban[[paste0(Winter,"_Period2")]],
             LAI_Urban[[paste0(Winter,"_Period3")]],
             LAI_Urban[[paste0(Winter,"_Period4")]],
             LAI_Urban[[paste0(Winter,"_Period5")]],
             LAI_Urban[[paste0(Winter,"_Period6")]],
             LAI_Urban[[paste0(Winter,"_Period7")]],
             LAI_Urban[[paste0(Winter,"_Period8")]],
             LAI_Urban[[paste0(Winter,"_Period9")]])
    
    #Give names (period 1 to 9)
    names(obj) <- sprintf("Period%01d", 1:9)
    
    #fill missing values temporally
    obj <- lai_seasonadj(obj)
    
    #Plot to check if everything looks ok
    plot(obj)
    
    #Assign back to the correct name
    assign(paste0("LAI_Urban_", Winter), obj)
    
  }
  
  #Remove intermediate object
  rm(obj)
  
  #We can fill missing values and downscale the LAI layers by using orthophotos downloaded from the National Land Survey Finland
  
  #Load the pictures
  CIR_Urban <- merge(rast("D:\\Diapause\\NLS_AerialPhotos\\Urban\\CIR\\L4133B.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Urban\\CIR\\L4133D.jp2"))
  RGB_Urban <- merge(rast("D:\\Diapause\\NLS_AerialPhotos\\Urban\\RGB\\L4133B.jp2"),
                     rast("D:\\Diapause\\NLS_AerialPhotos\\Urban\\RGB\\L4133D.jp2"))
  
  #Crop
  #CIR_Urban <- crop(CIR_Urban, Landcover_Urban)
  #RGB_Urban <- crop(RGB_Urban, Landcover_Urban)
  CIR_Urban <- rast("CIR_Urban.tif")
  RGB_Urban <- rast("RGB_Urban.tif")
  
  plot(CIR_Urban)
  plot(RGB_Urban)
  
  #Set the temporary directory to save files
  tmpdir <- "D:\\Temporary"
  Sys.setenv(TMPDIR = tmpdir)
  terraOptions(tempdir = tmpdir)
  
  Sys.getenv("TMPDIR")
  terraOptions()$tempdir
  
  gc()
  
  for(Winter in names(Time_Model)) {
    
    #Fill and rescale the LAI data based on the CIR and RGB images
    lai <- get(paste0("LAI_Urban_", Winter))
    obj <- lai_fromndvi(RGB_Urban, CIR_Urban, lai)
    
    #Crop and write the final files
    for(Site in names(Coordinates_EPSG3067_Bounding[c(4:6)])) {
      
      #Set the extent
      e <- ext(Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmin"]],
               Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmax"]],
               Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymin"]],
               Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymax"]])
      
      #Make a raster out of it
      r <- rast(e)
      crs(r) <- "EPSG:3067"
      
      #Write the raster
      writeRaster(crop(obj, r), paste0(Site, "_LAI_", Winter, "_Data.tif"), overwrite = TRUE)
      
      #Assign back to the correct name
      assign(paste0("LAI_Urban_", Winter), obj)
      
      gc()
      
    }
    
  }
  
  #Load the LAI data
  LAIData <- list()
  for(Site in names(Coordinates_EPSG3067)) {
    for(Winter in names(Time_Model)) {
      LAIData[[paste(Site)]][[paste(Winter)]] = rast(paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_LAI_", Winter, "_Data.tif"))
    }
    
  }

  #Check some
  plot(LAIData[["Tanskarla"]][["Winter10"]])
  plot(LAIData[["Tali"]][["Winter7"]])
  
  # 2.4 Other vegetation data --------------------------

  #We don't have some variables, so they need to be approximated through the vegpfromhab function using the landcover and vegetation height rasters
  
  #We use the landcover and vegetation height rasters for that. We first need to recode the levels of the landcover raster to match with those needed for the vegfromhab function
  
  #Set up a list to store the data
  VegetationData <- list()
  
  #Run for each site
  for(Site in names(Landcover)) {
    
    #First we need to convert the levels of the landcover data to match that of the vegpfromhab function
    #Change to numeric
    Landcover[[paste(Site)]] = as.numeric(Landcover[[paste(Site)]])
    
    #substitute old values with new values
    Landcover[[paste(Site)]] <- subst(Landcover[[paste(Site)]], from = c(111, 112, 120, 130, 211, 212, 220, 310, 410, 510),
                                                                to = c(14, 14, 14, 14, 13, 7, 5, 16, 16, 12))
    #Change back to factor
    Landcover[[paste(Site)]] <- as.factor(Landcover[[paste(Site)]])
    
    # set permanent water bodies to NA
    Landcover[[paste(Site)]][Landcover[[paste(Site)]] == 12] <- NA
    
    #Plot to check if it worked
    plot(Landcover[[paste(Site)]])
    
    #Run the vegpfromhab function
    VegetationData[[paste(Site)]] <- vegpfromhab(habitats = Landcover[[paste(Site)]],
                                           hgts = VegetationHeight[[paste(Site)]])
    
    #Save the relevant files
    writeRaster(unwrap(VegetationData[[paste(Site)]]$x), paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_X.tif"), overwrite = TRUE)
    writeRaster(unwrap(VegetationData[[paste(Site)]]$gsmax), paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Gsmax.tif"), overwrite = TRUE)
    writeRaster(unwrap(VegetationData[[paste(Site)]]$clump), paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Clump.tif"), overwrite = TRUE)
    writeRaster(unwrap(VegetationData[[paste(Site)]]$leafd), paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Leafd.tif"), overwrite = TRUE)
    writeRaster(unwrap(VegetationData[[paste(Site)]]$leaft), paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Leaft.tif"), overwrite = TRUE)
    
  }
  
# 3. Elevation data ---------------------------------------

#Load the rural elevation files
Elevation_Rural <- merge(rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4113G.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4113H.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4114G.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4131A.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4131B.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4131C.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4131D.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4132A.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Rural\\L4132C.tif"))

#Load the urban elevation files
Elevation_Urban <- merge(rast("E:\\Diapause\\NLS_ElevationData\\Urban\\L4133B.tif"),
                         rast("E:\\Diapause\\NLS_ElevationData\\Urban\\L4133D.tif"))

#crop to the right size and save the files
Elevation <- list()

#Urban
for(Site in names(Coordinates_EPSG3067_Bounding)[4:6]) {
  
  #Set the extent to cover all sites
  e <- ext(Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmin"]],
           Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmax"]],
           Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymin"]],
           Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymax"]])
  
  #Make a raster out of it
  r <- rast(e)
  crs(r) <- "EPSG:3067"
  
  #Crop the file
  Elevation[[paste(Site)]] = crop(Elevation_Urban, r)
  
  #Plot to check if it looks good
  plot(Elevation[[paste(Site)]])
  
  #Save
  writeRaster(Elevation[[paste(Site)]], paste0("E:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Elevation_Data.tif"))
  
}

#Rural
for(Site in names(Coordinates_EPSG3067_Bounding)[1:3]) {
  
  #Set the extent to cover all sites
  e <- ext(Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmin"]],
           Coordinates_EPSG3067_Bounding[[paste(Site)]][["xmax"]],
           Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymin"]],
           Coordinates_EPSG3067_Bounding[[paste(Site)]][["ymax"]])
  
  #Make a raster out of it
  r <- rast(e)
  crs(r) <- "EPSG:3067"
  
  #Crop the file
  Elevation[[paste(Site)]] = crop(Elevation_Rural, r)
  
  #Plot to check if it looks good
  plot(Elevation[[paste(Site)]])
  
  #Save
  writeRaster(Elevation[[paste(Site)]], paste0("E:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Elevation_Data.tif"))
  
}

#Remove unnecessary files
rm(Elevation_Rural)
rm(Elevation_Urban)
rm(e)
rm(r)
rm(Site)

# 4. Soil data --------------------------------------

#Download soil data. Since the resolution is too low, we have to download them for the areas encompassing all urban and rural sites and downscale later.
SoilData_Rural <- soildata_download(Landcover_Rural, pathdir = "E:\\Diapause\\SG_SoilData\\", deletefiles = TRUE)
SoilData_Urban <- soildata_download(Landcover_Urban, pathdir = "E:\\Diapause\\SG_SoilData\\", deletefiles = TRUE)

#Plot
plot(SoilData_Rural)
plot(SoilData_Urban)

#Increase resolution
SoilData_Rural <- soildata_downscale(SoilData_Rural, Landcover_Rural, water = 510)
SoilData_Urban <- soildata_downscale(SoilData_Urban, Landcover_Urban, water = 510)

#Plot
plot(SoilData_Rural)
plot(SoilData_Urban)

#Save
writeRaster(SoilData_Rural, "E:\\Diapause\\SG_SoilData\\Rural_Soil_Data.tif", overwrite = TRUE)
writeRaster(SoilData_Urban, "E:\\Diapause\\SG_SoilData\\Urban_Soil_Data.tif", overwrite = TRUE)

#Convert into a list of files per site
SoilData <- list()
SoilData[["Tanskarla"]] = crop(SoilData_Rural, Landcover[["Tanskarla"]])
SoilData[["Vols"]] = crop(SoilData_Rural, Landcover[["Vols"]])
SoilData[["Haapajarvi"]] = crop(SoilData_Rural, Landcover[["Haapajarvi"]])
SoilData[["Tali"]] = crop(SoilData_Urban, Landcover[["Tali"]])
SoilData[["Keskuspuisto"]] = crop(SoilData_Urban, Landcover[["Keskuspuisto"]])
SoilData[["Arabia"]] = crop(SoilData_Urban, Landcover[["Arabia"]])

#Save
for(Site in names(SoilData)) {
  writeRaster(SoilData[[paste(Site)]], paste0("E:\\Diapause\\Final_Files\\", Site, "\\", Site, "_Soil_Data.tif"))
}

#We also need the soiltype in a single raster
SoilType <- list()
for(Site in names(SoilData)) {
  
  #Get the soiltype
  SoilType[[paste(Site)]] = soildata_gettype(SoilData[[paste(Site)]])
  
  #Plot
  plot(SoilType[[paste(Site)]])
  
  #Write
  writeRaster(SoilType[[paste(Site)]], paste0("E:\\Diapause\\Final_Files\\", Site, "\\", Site, "_SoilType_Data.tif"), overwrite = TRUE)
}

#There are some NAs for keskuspuisto, replace them with 5 (the surrounding soiltype)
SoilType[["Keskuspuisto"]] <- subst(SoilType[["Keskuspuisto"]], NA, 5)
writeRaster(SoilType[["Keskuspuisto"]], "E:\\Diapause\\Final_Files\\Keskuspuisto\\Keskuspuisto_SoilType_Data.tif", overwrite = TRUE)

# 5. Soil and leaf reflectance-------------------------

#To calculate soil reflectance, we download albedo data from Modis and downscale it using CIR and RGB orthophotos in a similar way as done previously for the LAI data.

#Set the timeperiod to download albedo data. In the microclimate model, reflectance does not change over time so we choose 1 period. Orthophotos were taken in 2023-2024, so we take that winter for albedo data as well.
tme <- as.POSIXlt(c(0:5831) * 3600, origin = "2023-09-01 00:00", tz = "UTC")

#Download
albedo_download(Landcover_Rural, tme, "D:\\Diapause\\ED_AlbedoData\\Rural\\", credentials)
albedo_download(Landcover_Urban, tme, "D:\\Diapause\\ED_AlbedoData\\Urban\\", credentials)

#Mosaic into 1 picture
Albedo_Rural <- albedo_process(Landcover_Rural, "D:\\Diapause\\ED_AlbedoData\\Rural\\")
Albedo_Urban <- albedo_process(Landcover_Urban, "D:\\Diapause\\ED_AlbedoData\\Urban\\")

#Plot
plot(Albedo_Rural, col = gray.colors(255), range = c(0, 1))
plot(Albedo_Urban, col = gray.colors(255), range = c(0, 1))

#Calculate albedo from aerial images
AlbedoPhoto_Rural <- albedo_fromaerial(RGB_Rural, CIR_Rural)
AlbedoPhoto_Urban <- albedo_fromaerial(RGB_Urban, CIR_Urban)

#Plot
plot(AlbedoPhoto_Rural, col=gray.colors(255), range = c(0, 1))
plot(AlbedoPhoto_Urban, col=gray.colors(255), range = c(0, 1))

#The adjust albedo function doesn't work with values of 1, so we replace all of those with 0.99999999
AlbedoPhoto_Rural <- subst(AlbedoPhoto_Rural, 1, 0.9999999)
AlbedoPhoto_Urban <- subst(AlbedoPhoto_Urban, 1, 0.9999999)

#Adjust albedo based on aerial images
AlbedoAdjusted_Rural <- albedo_adjust(AlbedoPhoto_Rural, Albedo_Rural)
AlbedoAdjusted_Urban <- albedo_adjust(AlbedoPhoto_Urban, Albedo_Urban)

plot(AlbedoAdjusted_Rural, col=gray.colors(255), range = c(0, 1))
plot(AlbedoAdjusted_Urban, col=gray.colors(255), range = c(0, 1))

#Crop to the area around the sites
AlbedoData <- list()
AlbedoData[["Tanskarla"]] = crop(AlbedoAdjusted_Rural, Landcover[["Tanskarla"]])
AlbedoData[["Vols"]] = crop(AlbedoAdjusted_Rural, Landcover[["Vols"]])
AlbedoData[["Haapajarvi"]] = crop(AlbedoAdjusted_Rural, Landcover[["Haapajarvi"]])
AlbedoData[["Tali"]] = crop(AlbedoAdjusted_Urban, Landcover[["Tali"]])
AlbedoData[["Keskuspuisto"]] = crop(AlbedoAdjusted_Urban, Landcover[["Keskuspuisto"]])
AlbedoData[["Arabia"]] = crop(AlbedoAdjusted_Urban, Landcover[["Arabia"]])

#Remove unnecessary objects
rm(Albedo_Rural)
rm(Albedo_Urban)
rm(AlbedoPhoto_Rural)
rm(AlbedoPhoto_Urban)
rm(tme)

#To calculate ground and leaf reflectance, we also need LAI data. Because it is a static variable with no change over time, we take the average LAI values 
LAIMean <- list()
for(Site in names(LAIData)) {
  
  #First average the four winters
  LAIMean[[paste(Site)]] = app(c(LAIData[[paste(Site)]][["Winter5"]],
                                 LAIData[[paste(Site)]][["Winter7"]],
                                 LAIData[[paste(Site)]][["Winter9"]],
                                 LAIData[[paste(Site)]][["Winter10"]]), mean)
  
  #Then average the months in each winter
  LAIMean[[paste(Site)]] = mean(LAIMean[[paste(Site)]])
  
}

#Finally, we need the values for x that were calculated using the vegpfromhab function
LeafAngle <- list()
for(Site in names(Coordinates_EPSG3067)) {
  
  #Load the file
  LeafAngle[[paste(Site)]] = rast(paste0("D:\\Diapause\\Final_Files\\", Site, "\\", Site, "_X.tif"))
  
  #Match resolution
  LeafAngle[[paste(Site)]] = resample(LeafAngle[[paste(Site)]], LAIMean[[Site]])
}

#Calculate the reflectance
GroundReflectance <- list()
LeafReflectance <- list()

for(Site in names(Coordinates_EPSG3067)) {
  
  # Derive leaf and ground reflectance
  refldata <- reflectance_calc(alb = AlbedoData[[paste(Site)]], lai = LAIMean[[paste(Site)]], x = LeafAngle[[paste(Site)]])
  
  #Ground reflectance
  GroundReflectance[[paste(Site)]] = refldata$gref
  
  #Plot
  plot(GroundReflectance[[paste(Site)]])
  
  #Save
  writeRaster(GroundReflectance[[paste(Site)]], paste0("D:\\Diapause\\Final_Files\\", Site, "GroundReflectance.tif"), overwrite = TRUE)
  
  #Leaf reflectance
  LeafReflectance[[paste(Site)]] = refldata$lref
  
  #Plot
  plot(LeafReflectance[[paste(Site)]])
  
  #Save
  writeRaster(LeafReflectance[[paste(Site)]], paste0("D:\\Diapause\\Final_Files\\", Site, "LeafReflectance.tif"), overwrite = TRUE)
  
}