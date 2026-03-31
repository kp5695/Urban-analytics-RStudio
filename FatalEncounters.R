#install.packages("stringr")
#install.packages("readxl")
library(tidycensus)
library(sf)
library(tmap)
library(tidyverse)
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)
library(classInt)
library(lubridate)
library(readxl)
library(forcats)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
fe_data<-read.csv("FatalEncounters.csv")
names(fe_data)

fe_data$County <- str_to_lower(fe_data$Location.of.death..county.)
fe_data$State <- str_to_lower(fe_data$State)

head(fe_data$Date.of.injury.resulting.in.death..month.day.year.)
fe_data <- fe_data %>%
  mutate(Year = year(as.Date(Date.of.injury.resulting.in.death..month.day.year., 
                             format = "%m/%d/%Y")))

fe_data <- fe_data %>%
  filter(!is.na(County), !is.na(State), !is.na(Year), !is.na(Race), !is.na(Gender),
         !str_detect(Race, "Race unspecified|Christopher Anthony Alexander")) %>%
  select('Unique.ID','Name','Age','Gender','Race','Date.of.injury.resulting.in.death..month.day.year.',
         'Full.Address','Location.of.death..city.','State','Location.of.death..zip.code.',
         'Location.of.death..county.','Latitude','Longitude','Year')


# Plot time and race counts graph
fe_data <- fe_data %>%
  mutate(
    Race_category = case_when(
      str_detect(Race, "African") ~ "Black",
      str_detect(Race, "Asian") ~ "Asian",
      str_detect(Race, "European|White") ~ "White",
      str_detect(Race, "Hispanic|Latino") ~ "Hispanic/Latino",
      str_detect(Race, "Native") ~ "Native American/Alaskan",
      str_detect(Race, "Middle") ~ "Middle Eastern",
      TRUE ~ "Other"
    )
  )

names(fe_data)


fe_race <- fe_data %>%
  group_by(Year) %>%
  summarise(Total = n(), 
            Black = sum(Race_category == "Black"),
            White = sum(Race_category == "White"), 
            Hispanic_Latino = sum(Race_category =="Hispanic/Latino"),
            Asian = sum(Race_category== "Asian"),
            Native_American_Alaskan= sum(Race_category== "Native American/Alaskan"),
            Middle_Eastern = sum(Race_category== "Middle Eastern"),
            .groups = "drop"
  )

fe_race_long <- fe_race %>%
  pivot_longer(
    cols = c(Total, Black:Middle_Eastern),
    names_to = "Race",
    values_to = "Count"
  )

category_order <- fe_race_long %>%
  group_by(Race) %>%
  summarise(total = sum(Count, na.rm = TRUE)) %>%
  arrange(desc(total)) %>%
  pull(Race)

fe_race_long$Race <- factor(fe_race_long$Race, levels = category_order)

# Step 4: Plot
ggplot(fe_race_long, aes(x = Year, y = Count, color = Race)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(
    title = "Fatalities by Race (2000 to 2015)",
    x = "Year",
    y = "Number of Fatalities",
    color = "Race"
  )


# Plot Gender distribution by top 3 race
# --- Gender distribution aggregated across all years for top 3 races ---
fe_gender_race_total <- fe_data %>%
  mutate(
    Gender = str_trim(Gender),
    Gender = na_if(Gender, ""),
    Gender = na_if(Gender, "NULL"),
    Gender = str_to_title(Gender)
  ) %>%
  filter(Race_category %in% c("White", "Black", "Hispanic/Latino"),
         !is.na(Gender)) %>%
  group_by(Race_category, Gender) %>%
  summarise(Fatalities = n(), .groups = "drop")

# --- Create stacked bar chart ---
ggplot(fe_gender_race_total, aes(x = Race_category, y = Fatalities, fill = Gender)) +
  geom_bar(stat = "identity", position = "stack") +
  theme_minimal(base_size = 13) +
  labs(
    title = "Gender distribution in races with highest fatality count",
    x = "Race Category",
    y = "Number of Fatalities",
    fill = "Gender"
  ) +
  scale_fill_brewer(palette = "Set2") +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold")
  )

# Age ditribution
fe_age_hist <- fe_data %>%
  filter(Race_category %in% c("White", "Black", "Hispanic/Latino"), !is.na(Age)) %>%
  mutate(Age = as.numeric(Age))
# Calculate median age per race (keep Race_category for facet mapping)
medians <- fe_age_hist %>%
  group_by(Race_category) %>%
  summarise(median_age = median(Age, na.rm = TRUE), .groups = "drop")

# Plot histogram with median lines per facet
ggplot(fe_age_hist, aes(x = Age, fill = Race_category)) +
  geom_histogram(binwidth = 5, color = "white", alpha = 0.7) +
  geom_vline(data = medians, aes(xintercept = median_age), 
             color = "red", linetype = "solid", size = 1) +
  facet_wrap(~Race_category, nrow = 1) +  # side-by-side histograms
  theme_minimal(base_size = 13) +
  labs(
    title = "Age distribution of fatalities for top 3 races",
    x = "Age",
    y = "Number of Fatalities",
    fill = "Race"
  ) +
  scale_fill_brewer(palette = "Accent") +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold")
  )

# Load state populations
excel_sheets("FatalEncounters.xlsx")
state_pop <- read_excel(
  path = "FatalEncounters.xlsx",
  sheet = "State Abbreviations and Populat"
)
names(state_pop)

state_pop <- state_pop %>%
  select('Abbreviation','Name','Population (2015 est.)',
         'Population (2010)','Population (2005)', 'Population (2000)') %>%
  rename(State = Abbreviation) %>%   
  mutate(State = str_to_lower(State))  

names(state_pop)
state_pop <- state_pop %>%
  rename(
    "2015" = "Population (2015 est.)",
    "2010" = "Population (2010)",
    "2005" = "Population (2005)",
    "2000" = "Population (2000)"
  ) 

# reshape population data
state_pop_long<- state_pop %>%
  pivot_longer(
    cols = c("2000", "2005", "2010", "2015"),  
    names_to = "Year",
    values_to = "total_population"
  ) %>%
  select(State, Name, Year, total_population)


# Filter relevant years
fe_demo <- fe_data %>%
  group_by(Year, State)%>%
  summarise(Total = n())%>%
  filter(Year %in% c(2015))

# Make sure columns are the same type
fe_demo <- fe_demo %>%
  mutate(Year = as.numeric(Year))   

state_pop_long <- state_pop_long %>%
  mutate(Year = as.numeric(Year)) 

combined <- fe_demo %>%
  inner_join(state_pop_long, by = c("State", "Year"))

combined <- combined %>%
  mutate(
    fatality_rate = (Total/ total_population) * 1000000
  ) %>%
  filter(!is.na(total_population),!is.na(Year))

# Get U.S. states shapefile
us_states <- tigris::states(cb = TRUE) %>%
  st_as_sf() %>%
  mutate(State = tolower(STUSPS)) 

us_combined_map <- us_states %>%
  left_join(combined, by = "State") %>%
  filter(!is.na(Year), Year %in% c(2015))


tmap_mode("plot")

tm_shape(us_combined_map) +
  tm_polygons(
    col = "fatality_rate",
    palette = "reds",
    style = "quantile",
    title = "Fatalities per million population",
    colorNA = "grey90",
    textNA = "",
    showNA = FALSE,
    border.col = "white",
    border.alpha = 0.5,
    lwd = 0.5
  ) +
  tm_layout(
    main.title = "Normalized Fatality Rates by State (per 1 Million Population)",
    main.title.size = 1.4,
    main.title.position = "center",
    legend.outside = TRUE,
    legend.outside.position = "right",
    legend.title.size = 1,
    legend.text.size = 0.7,
    frame = FALSE,
    inner.margins = c(0.04, 0.04, 0.04, 0.04),
    outer.margins = c(0, 0, 0, 0),
    asp = 0
  )

# --- Step 1: Top state by fatalities in 2015 ---
top_state <- us_combined_map %>%
  arrange(desc(fatality_rate)) %>%
  slice_head(n = 1) %>%
  pull(State)

top_state
top_state_name <- us_combined_map %>%
  arrange(desc(fatality_rate)) %>%
  slice_head(n = 1) %>%
  pull(NAME)
top_state_name

# --- Step 2: Filter data for that state ---
top_state_data <- fe_data %>%
  filter(State == top_state, !is.na(Latitude), !is.na(Longitude))

# --- Step 3: Convert to sf points ---
top_state_points <- st_as_sf(top_state_data, coords = c("Longitude", "Latitude"), crs = 4326)

state_boundary <- us_states %>%
  filter(State == top_state)

# --- Step 5: Get city/place boundaries for the state ---
state_cities <- tigris::places(state = toupper(top_state), cb = TRUE) %>%
  st_as_sf()

# --- Step 6: Plot dot density map with white fill and city boundaries ---
tmap_mode("plot")

tm_shape(state_boundary) +
  tm_polygons(col = "white", border.col = "black") +           # state fill white
  tm_shape(state_cities) +
  tm_polygons(col = "black", border.col = "black", alpha = 0.7) +  # cities filled black
  tm_shape(top_state_points) +
  tm_dots(size = 0.05, col = "red", alpha = 0.7, title = "Fatalities") +  # legend added
  tm_layout(
    title = paste("Dot Density Map of Fatalities in 2015 in", top_state_name),
    legend.outside = TRUE,
    frame = FALSE
  )