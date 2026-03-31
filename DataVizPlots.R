library(tidyverse)
library(sf)
library(tmap)
library(leaflet)
library(tidycensus)
library(magrittr)
library(ggplot2)
library(plotly)
library(ggrepel)


setwd("C:/GT MS UA/CP 8883/Projects/Mini Project 4") 

coffee <- read.csv("coffee.csv", header = TRUE)


# Plot 1: Simple Boxplot
bxplot1 <- ggplot(data = coffee) +
  geom_boxplot(aes(x = as.factor(avg_rating), y = hhincome),
               color = "black", fill = "white")

plotly::ggplotly(bxplot1)

# Plot 2: Faceted Boxplot by County
bxplot2 <- ggplot(data = coffee) +
  geom_boxplot(aes(x = as.factor(avg_rating), y = hhincome),
               color = "black", fill = "white") +
  facet_wrap(~ county) +
  labs(
    x = "Average Rating",
    y = "Median Annual Household Income ($)"
  ) +
  theme_bw()

plotly::ggplotly(bxplot2)

# Plot 3
plot3 <- ggplot(data = coffee) +
  geom_point(mapping = aes(x = review_count_log, 
                               y = hhincome, 
                               color = pct_white),
                           size = 2, alpha = 0.5) +
  facet_wrap(~county) +
  scale_color_gradient(
    low = "darkred",
    high = "grey",
    name = "Proportion of residents\nwho self-identified as white"
  ) +
  labs(
    title = "Scatterplot: Review Count vs. Household Income",
    x = "Review Count (log)",
    y = "Median Annual Household Income"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5),
    strip.background = element_rect(fill = "gray90"),
  )

plotly::ggplotly(plot3)

# Plot 4: 
coffee_long <- coffee %>%
  pivot_longer(
    cols = c(hhincome, pct_pov_log, pct_white, pop),   # just select columns
    names_to = "metric",             
    values_to = "value"                                # lowercase for consistency
  ) %>%
  mutate(metric = recode(metric,
                         hhincome = "Median Annual Household Income ($)",
                         pct_pov_log = "Residents Under Poverty Level (%; log)",
                         pct_white = "Residents who self-identify as White",
                         pop = "Total Population"))

cor_data <- coffee_long %>%
  group_by(metric) %>%
  summarize(
    r = cor(review_count_log, value, use = "complete.obs"),
    p = cor.test(review_count_log, value)$p.value,
    .groups = "drop"
  )

ggplot(data = coffee_long, aes(x = review_count_log, y = value, color = county)) +
  geom_point(alpha = 0.7) +                       
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~metric, scales = "free_y") +
  geom_text_repel(
    data = cor_data,
    aes(
      x = min(coffee_long$review_count_log) + 0.2,
      y = Inf,
      label = paste0("R = ", round(r, 2), ", p = ", signif(p, 2))
    ),
    color = "black",size = 3,hjust=0, vjust = 1,
  ) +
  labs(x = "Review Count (log)",
       y = "Values",
       color = "County",
       title = "Scatterplot between logged review count & neighborhood characteristics") +
  theme_bw()

