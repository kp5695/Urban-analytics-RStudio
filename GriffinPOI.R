library(tidycensus)
library(sf)
library(tmap)
library(jsonlite)
library(tidyverse)
library(httr)
library(jsonlite)
library(reshape2)
library(here)
library(knitr)

tidycensus::census_api_key(Sys.getenv('CENSUS_API'))

# Get block groups
bg <- suppressMessages(
  tidycensus::get_acs(geography = "block group", # or "block", "tract", "county", "state" etc.
                      state = "GA",
                      county = c("Spalding"),
                      variables = c(hhincome = 'B19013_001'),
                      year = 2023,
                      survey = "acs5", # we typically use American Community Survey 5-year estimates
                      geometry = TRUE, # we need an sf object
                      output = "wide") # wide vs. long
)

# City of Griffin boundary
griffin <- tigris::places('GA') %>% filter(NAME == 'Griffin')

# Get BGs intersecting with the city of Griffin boundary
bg_griffin <- bg[griffin,]

# View the data
bg_griffin %>% head() %>% knitr::kable()

tmap_mode("view")

tm_shape(bg_griffin) + tm_borders(lwd = 1) +
  tm_shape(griffin) + tm_polygons(col = 'red', alpha = 0.5)

# Define EPSG codes for GCS (WGS 84) and PCS (WGS 84 / UTM zone 16N)
# Function: Get XY coordinates and radius
# Pre-allocate a data frame

gcs_id <- 4326
pcs_id <- 32616

getXYRadius <- function(polygon, gcs_id, pcs_id){
  if (st_crs(polygon) != st_crs(pcs_id)){
    polygon <- polygon %>% st_transform(pcs_id)
  }
  
  bb <- st_bbox(polygon)
  bb_corner <- st_point(c(bb[1], bb[2])) %>% st_sfc(crs = pcs_id)
  bb_center <- bb %>% st_as_sfc() %>% st_centroid()
  r <- st_distance(bb_corner, bb_center)
  bb_center <- bb_center %>% st_transform(gcs_id)
  xy <- bb_center %>% st_coordinates() %>% as.vector()
  lon_lat_radius <- data.frame(x = xy[1],
                               y = xy[2],
                               r = r)
  return(lon_lat_radius)
}


bg_griffin_xyr <- data.frame(x = numeric(nrow(bg_griffin)),
                             y = NA,
                             r = NA)

for (i in 1:nrow(bg_griffin)){
  bg_griffin_xyr[i,] <- bg_griffin[i, ] %>%
    getXYRadius(gcs_id = gcs_id,
                pcs_id = pcs_id)
}


# Get bbox for Griffin
# Find coordinates for the four sides of the bbox
griffin_bb <- griffin %>% st_transform(pcs_id) %>% st_bbox()
west <- griffin_bb[1]
east <- griffin_bb[3]
south <- griffin_bb[2]
north <- griffin_bb[4]

# Split the bbox into a grid
fishnet_n <- 4
dist <- abs(east - west)/fishnet_n

# Fishnet points
fish_x <- seq(from = west, to = east, by = dist)
fish_y <- seq(from = south, to = north, by = dist)

fishnet <- expand.grid(fish_x, fish_y) %>%
  rename(x = Var1, y = Var2) %>%
  st_as_sf(coords = c('x', 'y'), crs = pcs_id)

fishnet$x <- fishnet %>% st_transform(gcs_id) %>% st_coordinates() %>% .[,1]
fishnet$y <- fishnet %>% st_transform(gcs_id) %>% st_coordinates() %>% .[,2]
fishnet$r <- dist*(2^(1/2)/2) # WHAT is happening here?

# Visualize it
fishnet %>% 
  st_buffer(dist = .$r) %>% 
  tm_shape() +
  tm_polygons(alpha = 0.1, col = 'grey') +
  tm_shape(griffin) + tm_borders(lwd = 2)


## Requesting Google API
library(httr)

google_api_key <- Sys.getenv("GOOGLE_API")
lat <- 33.247602 
lon <- -84.270891 
radius <- 1609.34 

endpoint <- "https://places.googleapis.com/v1/places:searchNearby" # Nearby Search endpoint

body <- list(
  includedTypes = list("drugstore","pharmacy"),
  locationRestriction = list(
    circle = list(
      center = list(latitude = lat, longitude = lon),
      radius = radius
    )
  )
)

resp <- POST(
  endpoint,
  add_headers(
    "Content-Type" = "application/json",
    "X-Goog-Api-Key" = google_api_key,
    "X-Goog-FieldMask" = "places.displayName,places.formattedAddress,places.types"),
  body = body,
  encode = "json"
)
print(resp) 

data <- content(resp, as="text")

# Parse JSON into a list and turn it into a data frame
data <- jsonlite::fromJSON(data, flatten = T) %>% as.data.frame()

names(data)

print(data)

nearbySearch <- function(lat, lon, radius, types_vec, fieldmask_vec, google_api_key){
  
  endpoint <- "https://places.googleapis.com/v1/places:searchNearby" 
  
  body <- list(
    includedTypes = as.list(types_vec),
    locationRestriction = list(
      circle = list(
        center = list(latitude = lat, longitude = lon),
        radius = radius
      )
    ),
    rankPreference = "DISTANCE" 
  )
  
  resp <- POST(
    endpoint,
    add_headers(
      "Content-Type" = "application/json",
      "X-Goog-Api-Key" = google_api_key,
      "X-Goog-FieldMask" = paste(fieldmask_vec, collapse = ",")),
    body = body,
    encode = "json"
  )
  
  data <- content(resp, as="text") %>% 
    jsonlite::fromJSON(flatten = T) %>% 
    as.data.frame()
  
  if (nrow(data) == 20){
    print("WARNING: The response has 20 rows! Consider using a smaller spatial unit.")
  }
  
  return(data)
}

nearbySearch(lat = 33.247602,
             lon = -84.270891,
             radius = 1609.34,
             types_vec = c("drugstore","pharmacy"),
             fieldmask_vec = c("places.displayName",
                               "places.formattedAddress",
                               "places.types"),
             google_api_key = Sys.getenv(("GOOGLE_API"))
)


data_list <- vector("list", nrow(bg_griffin_xyr))
data_list


for (i in seq_len(nrow(bg_griffin_xyr))) {
  data_list[[i]] <- nearbySearch(
    lat = bg_griffin_xyr$y[i],
    lon = bg_griffin_xyr$x[i],
    radius = bg_griffin_xyr$r[i],
    types_vec = c("drugstore","pharmacy"), # pizza place
    fieldmask_vec = c("places.id",
                       "places.displayName",
                       "places.formattedAddress", 
                       "places.location", 
                       "places.types", 
                       "places.priceLevel", 
                       "places.rating", 
                       "places.userRatingCount"),
    google_api_key = Sys.getenv("GOOGLE_API")
  )
  
  Sys.sleep(1) 
}

# Combine all data frames
data_all <- dplyr::bind_rows(data_list)


# Saving the data
saveRDS(data_all, here('google_poi_data.rds'))

# Glimpse
names(data_all)
data_all_sf <- data_all %>%
  rename(x = places.location.longitude, y = places.location.latitude) %>% 
  filter(!is.na(x) & !is.na(y)) %>%
  st_as_sf(coords = c("x", "y"), crs = 4326)

# Map
tm_shape(data_all_sf) + 
  tm_dots(col = 'red' , 
          size = "places.userRatingCount",
          palette = "magma",
          popup.vars = c("Name" = "places.displayName.text",
                         "Rating Count" = "places.userRatingCount")) +
  tm_shape(griffin) + 
  tm_borders()
data_all %>% knitr::kable()
