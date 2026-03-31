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

# Selected city - Griffin City in Spalding County, GA
# Two place types - drugstore, pharmacy

poi <- readRDS("google_poi_data.rds")

# Preview the POI data
poi %>% 
  select(-places.formattedAddress) %>% # exclude these columns because their outputs are too long
  head(5) %>% 
  kable()

# Removing duplicated rows
poi_unique <- poi %>% distinct(places.id, .keep_all=T)
glue::glue("Before dropping duplicated rows, there were {nrow(poi)} rows. After dropping them, there are {nrow(poi_unique)} rows.")

# Flatten/unnest list-columns
str_extract(poi_unique$places.formattedAddress, "\\d{5}")

# Check if the delimiters are working as expected
str_split_fixed(poi_unique$places.formattedAddress, pattern = "GA |, USA", n = 3) %>% head(10)

# Select the second column that contains zip codes
str_split_fixed(poi_unique$places.formattedAddress, pattern = "GA |, USA", n = 3) %>% .[,2]

#Identify which columns are list columns in the dataset
for (col in colnames(poi_unique)){
  if (class(poi_unique[[col]]) == "list"){
    print(col)
  }
}

# print the first element
poi_unique$places.types[[1]]

#collapse the vector into a comma separated string
poi_flat <- poi_unique %>%
mutate(places.types = places.types %>% 
map_chr(~ paste(.x, collapse = ",")))

head(poi_flat$places.types)


# Data doesn't have a list column that contains any semi-structured data for eg. place reviews

# Count the number of NAs in each column
poi_flat %>% map_dbl(., ~sum(is.na(.x)))

# Handle missing values. Remove rows with NA values in columns that you consider important. 
# In this dataset there are null values in columns such as places.priceLevel, places.rating and places.userRating Count
# In total there 34 data points out of which a minimum of 7 rows will be dropped if i choose to delete rows with missing values.
# Since anyway the data columns user rating, price level or user rating count do not have any major implications in the analysis of spatial distribution of drugstores and pharmacies in Griffin, I choose to retain all the rows in my data frame.
# However we could have utilised the following code to do so 

#poi_dropna <- poi_flat %>% 
#  drop_na(NAME OF COLUMN)

print(paste0("Before: ", nrow(poi_flat)))


# Filtering POIs outside the city boundary
griffin <- tigris::places("GA", progress_bar = FALSE) %>% 
  filter(NAME == 'Griffin') %>% 
  st_transform(4326)

# Converting poi_flat into a sf object
poi_sf <- poi_flat %>% 
  st_as_sf(coords=c("places.location.longitude", "places.location.latitude"), 
           crs = 4326)

# POIs within the city boundary
poi_sf_in <- st_filter(poi_sf, griffin) #object that is being filtered comes first

print(paste0("Before: ", nrow(poi_sf)))
print(paste0("After: ", nrow(poi_sf_in)))

glue::glue("number of rows before: {nrow(poi)} -> after: {nrow(poi_sf_in)} \n
number of columns before: {ncol(poi)} -> after: {ncol(poi_sf_in)} \n")

# Visualize
tmap_mode("view")

tm_shape(griffin) + 
  tm_borders() + 
  tm_shape(poi_sf_in) + 
  tm_dots(shape = 21,
          col = "black", # if tmap v3, `border.col = "black"`
          lwd = 1, # if tmap v3, `border.lwd = 0.5`
          fill = "places.rating", # if tmap v3, `col = "places.rating`
          fill.scale = tm_scale_continuous(values = "magma"), # if tmap v3, `palette = "magma"`
          size = "places.userRatingCount",
          popup.vars = c("Name" = "places.displayName.text",
                         "Rating" = "places.rating",
                         "Rating Count" = "places.userRatingCount"))


# Show your cleaned POI data
library(kableExtra)


kable(head(poi_flat,10), booktabs = TRUE) %>%
kable_styling(font_size = 8)


