#Is the spatial distribution of hospitals in Metro Atlanta equitable?
# Hypothesis: Presence of hospitals is positively correlated with housing rent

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
library(magrittr)
library(units)

# Getting Census ACS 5-year estimates
census_api_key(Sys.getenv('CENSUS_API'))
tract <- suppressMessages(
  get_acs(geography = "tract",
          state = "GA",
          county = c("Cherokee", "Clayton", "Cobb", "DeKalb", "Douglas", "Fayette", "Forsyth", "Fulton", "Gwinnett", "Henry", "Rockdale"),
          variables = c(median_rent_2br = "B25031_004E"
                        ),
          year = 2023,
          survey = "acs5",
          geometry = TRUE,
          output = "wide")) %>%
  select(GEOID,
         median_rent_2br= median_rent_2br)



# Visualize the data with prime urban core at atlanta city
Atlanta<- tigris::places("GA", progress_bar = F) %>% 
  filter(NAME %in% c("Atlanta"))

tmap_mode("view")

tm_shape(tract) + tm_fill(fill = "median_rent_2br") +
  tm_shape(Atlanta) + tm_borders(col = "black", lwd = 2)

# Histogram to visualize rent prices 

tract %<>% 
  drop_na(median_rent_2br) %>% 
  filter(median_rent_2br > 300)

hist(tract$median_rent_2br, breaks = 50,
     main = "Distribution of Median Rent (2-Bedroom Units) in Metro Atlanta",
     xlab = "Median Rent (USD)", 
     ylab = "Number of Census Tracts",
     col = "lightblue", 
     border = "white")
abline(v = mean(tract$median_rent_2br), col = "red", lwd = 3)

# Classify tracts as per rent category as per quantile breaks
q <- quantile(tract$median_rent_2br, probs = c(0.33, 0.67), na.rm = TRUE)

tract <- tract %>%
  mutate(rent_category = case_when(
    median_rent_2br <= q[1] ~ "Low",
    median_rent_2br <= q[2] ~ "Medium",
    TRUE ~ "High"
  ))
tract$rent_category <- factor(tract$rent_category, levels = c("High", "Medium", "Low"))

table(tract$rent_category)

tm_shape(tract) + tm_fill(col = "rent_category", palette = c("blue","lightblue","white")) + 
  tm_shape(Atlanta) + tm_borders(col = "black", lwd = 0.1) +
  tm_view(set.view = c(-84.397671, 33.776624, 11))


# Loading the poi data
hospitals <- st_read("https://raw.githubusercontent.com/ujhwang/urban-analytics-2025/main/Assignment/mini_3/hospital_11counties.geojson")

hospitals %>% 
  select(-address) %>% 
  head(5) %>% 
  kable()

skimr::skim(hospitals)

 
tm_shape(tract) + tm_borders(fill='white')+
  tm_shape(hospitals) + tm_dots(fill="red") 


#Spatial join the two datasets
gcs_id <- 4326
pcs_id <- 32616

tract <- st_transform(tract, pcs_id)
hospitals <- st_transform(hospitals, pcs_id)

# Join hospitals with tracts
tract_hospitals <- st_join(tract, hospitals, join = st_intersects)

# Get the presence of hospitals at the tract level
geoid_tracts_with_hospitals <- tract_hospitals %>% 
  filter(!is.na(name)) %>% 
  pull(GEOID) %>% 
  unique()

# Join the presence of hospitals to `tract`
tract %<>% mutate(hospitals = GEOID %in% geoid_tracts_with_hospitals)

#confirm the spatial join was done correctly
tm_shape(tract) + tm_fill(col = "hospitals", palette = c("pink", "lightblue")) +
  tm_shape(hospitals) + tm_dots(size = 0.25, fill = "red")

#Are hospitals in high rent neighborhoods?
tm_shape(tract) + tm_fill(col = "rent_category", palette = c("blue","lightblue","white")) +
  tm_shape(hospitals) +tm_dots(size = 0.25, fill = "red")


hosp_summary <- tract %>% 
  st_drop_geometry() %>% 
  group_by(hospitals, rent_category) %>% 
  summarize(n = n()) %>% 
  ungroup() %>% 
  mutate(proportion = n / sum(n))

hosp_summary %>% 
  ggplot(aes(x = rent_category, y = proportion, fill = hospitals)) +
  scale_fill_manual(values = c("TRUE" = "lightblue", "FALSE" = "white"))+
  geom_bar(stat = 'identity', position = 'fill')


# Define and compute your operational measure of healthcare access (the dependent variable)
# The number of hospitals within X miles.
# Calculate centroids of tracts
tract_centroids <- st_centroid(tract)


# Buffer each centroid by 5 km (5000 meters)
tract_buffers <- st_buffer(tract_centroids, dist = 5000)
# Count number of hospitals within each 5 km buffer
hospital_counts <- lengths(st_intersects(tract_buffers, hospitals))

tract <- tract %>%
  mutate(
    hospitals_within5km = hospital_counts,
    hospital_within5km = hospitals_within5km > 0
  )


# Plot choropleth of hospital counts
ggplot(tract) +
  geom_sf(aes(fill = hospitals_within5km), color = NA) +
  scale_fill_gradient(low = "white", high = "darkred", 
                      name = "Hospitals within 5 km") +
  labs(title = "Healthcare Access by Tract") +
  theme_minimal()


ggplot(tract) +
  geom_sf(aes(fill = hospitals_within5km, color = rent_category)) +
  scale_fill_gradient(low = "white", high = "darkgreen", name = "Hospitals within 5 km") +
  scale_color_brewer(palette = "Set1", name = "Rent Category") +
  labs(title = "Healthcare Access by Tract and Rent Category") +
  theme_minimal()


#collect data for control variables
tract_control_vars <- suppressMessages(
  get_acs(geography = "tract",
          state = 'GA',
          county = c("Cherokee", "Clayton", "Cobb", "DeKalb", "Douglas", "Fayette", "Forsyth", "Fulton", "Gwinnett", "Henry", "Rockdale"),
          variables = c(pop = "B01003_001E",
                        hhincome = "B19013_001E",
                        median_age = "B01002_001E",
                        non_hispanic_white = "B03002_003E",
                        race_ethnic_total = "B03002_001E"),
          year = 2023,
          survey = "acs5", 
          geometry = TRUE,
          output = "wide")) %>% 
  mutate(minority_pct = (race_ethnic_total - non_hispanic_white)/race_ethnic_total)

tract_control_vars
# Calculate land area of Census Tract and get population density using the area
tract_control_vars %<>% 
  mutate(area = st_area(.) %>% set_units(mi^2)) %>%
  mutate(pop_density = pop/area)

# Remove unnecessary columns including geometry
tract_control_vars %<>% 
  select(GEOID, hhincome, median_age, minority_pct, 
         pop_density) %>% 
  st_drop_geometry()

# Join the control variables to the original Tract data
model_data <- tract %>% left_join(tract_control_vars, by = "GEOID")


#Run the model
regression_model1 <- glm(hospital_within5km ~ rent_category + hhincome + median_age + 
            minority_pct + pop_density, 
          data=model_data, family = "binomial")

summary(regression_model1)

regression_model2 <- lm(hospitals_within5km ~ rent_category + hhincome + median_age + 
                         minority_pct + pop_density + no_vehicle, 
                       data = model_data)
summary(regression_model2)





