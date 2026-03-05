# Continuous Assignment 1: SST diagnostics for AMOC
# Reproduce 3 Figures and check consistency 
#  Load required libraries 
library(tidyverse)
library(patchwork)
library(maps)
library(broom)
library(viridis)
# Load data sets
# Choose ONE data set at a time, uncomment the one in use.
#### Data set 1 HadCRUT5
#df <- read_csv("all_temperatures.csv")
### Data set 2 HadCRUT5 #remember to read correct data each in the new set
df<- read_csv("all_temperatures_analysis_dcent.csv") 
# Compute annual mean temperature. Learn group_by and summarise
annual_means <- df %>%
  group_by(lat, lon) %>%
  summarise(mean_temperature = mean(temp.tot, na.rm = TRUE))
#Read world_map
world_map <- map_data("world")
#  Basic data check 
glimpse(df)
#### figure 1
df_mean <- df %>%
  group_by(lat, lon) %>%
  summarise(
    mean_temp = mean(temp.tot, na.rm = TRUE),
    .groups = "drop"
  )
#plot the map 1
ggplot() +
  geom_raster(
    data = df_mean,
    aes(lon, lat, fill = mean_temp)
  ) +
  geom_path(
    data = world_map,
    aes(long, lat, group = group),
    colour = "grey30",
    linewidth = 0.3
  ) +
  coord_fixed(expand = FALSE) +
  scale_fill_distiller(
    palette = "Spectral",
    limits = c(-20, 20),
    oob = scales::squish
  ) +
  labs(title = "Mean Surface Temperature (DCENT).") +
  ylab("Latitude") + xlab("Longitude") 
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )

#Deviation from the zonal mean

#PART 2
#calculating zonal mean
zonal_mean <- df %>%
  group_by(lat) %>%
  summarise(
    zonal_temp = mean(temp.tot, na.rm = TRUE),
    .groups = "drop"
  )
##joing zonal mean back to the data
df_anomaly <- df %>%
  left_join(zonal_mean, by = "lat") %>%
  mutate(anomaly = temp.tot - zonal_temp) %>%
  group_by(lat, lon) %>%
  summarise(
    mean_anomaly = mean(anomaly, na.rm = TRUE),
    .groups = "drop"
  )
#creating the map, figure 2
ggplot() +
  geom_raster(
    data = df_anomaly,
    aes(lon, lat, fill = mean_anomaly)
  ) +
  geom_path(
    data = world_map,
    aes(long, lat, group = group),
    colour = "grey30",
    linewidth = 0.3
  ) +
  coord_fixed(expand = FALSE) +
  scale_fill_distiller(
    palette = "RdBu",
    limits = c(-15, 15),
    oob = scales::squish
  ) +
  labs(title = "Deviation from Zonal Mean Surface Temperature (DCENT)") +ylab("Latitude") + xlab("Longitude")
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )

#PART 3
#Define missing data, with minum of 20 years
min_obs <- 20
#Linear temperaure trends on grids
sst_trend <- df %>%
  group_by(lat, lon) %>%
 filter(sum(!is.na(temp.tot)) >= min_obs) %>%
  summarise(
    trend = coef(lm(temp.tot ~ year))[2],
    .groups = "drop"
  )
#Define missing data from the data set 
sst_trend<- df %>% 
  group_by(lat, lon)%>%
  summarise(missing_years=sum(is.na(temp.tot)))%>%
  filter(missing_years<=min_obs)

#Merge cleaned data to the cells
sst_trend_merged <- inner_join(df, sst_trend, by = c("lat", "lon"))
#Estimate trends for the 20th century, consider trends per decade from 1950
sst_trend_lm<- sst_trend_merged %>% 
  group_by(lat, lon) %>%
  filter(year>1950)%>%
  summarise(trend=coef(lm(temp.tot~year,data=cur_data()))[["year"]]*10,
            .groups ="drop")
#create the map, figure 3
ggplot() +
  geom_raster(
    data = sst_trend_lm,
    aes(lon, lat, fill = trend)
  ) +
  geom_path(
    data = world_map,
    aes(long, lat, group = group),
    colour = "grey30",
    linewidth = 0.3
  ) +
  coord_fixed(expand = FALSE) +
  scale_fill_distiller(
    palette  = "RdYlBu",
    limits = c(-0.1, 0.2),
    oob = scales::squish
  ) +
  labs(title = "20th Century Temperature Trends (DCENT)") 
+ylab("Latitude") + xlab("Longitude")
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )




 


  
