



library(tidyverse)
library(here)
library(sf)
library(amt)

options(scipen = 999)


lion_deployments <- readRDS("C:/Users/ScottJennings/OneDrive - Audubon Canyon Ranch/Projects/other_research/mt_lion_data_work/data/lion_deployments")

lion_deployments <- lion_deployments %>% 
  filter(fix.type != "No fix") %>% 
  select(animal.id, collar.id, datetime.local, latitude, longitude, sex, age)

# original coordinates are lat/lon but amt functions need utm
# first create spatial object and set crs for lat.lon
projcrs <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
lions_dd <- st_as_sf(x = lion_deployments,                         
               coords = c("longitude", "latitude"),
               crs = projcrs)

# convert to UTM zone 10N
lions_utm <- lions_dd %>% 
  st_transform(crs = 32610)

# then back to flat data frame with coordinates in separate columns
lions_df <- lions_utm  %>% 
  mutate(
    X = st_coordinates(.)[,1],
    Y = st_coordinates(.)[,2]
  ) %>%
  st_drop_geometry() %>% 
  mutate(animal.id = ifelse(animal.id == "P5*", "P5", animal.id)) %>%  
  mutate(date = as.Date(datetime.local, tz = "America/Los_Angeles")) 


# then to the amt functions to create steps
lion_track <- make_track(lions_df, X, Y, datetime.local, animal.id=animal.id, sex=sex, age=age,  crs = 26910)


# data needs to be nested by animal to do resampling
lion_track_nested <- lion_track %>% 
  nest(data = -"animal.id")


#nested
# doing steps_by_burst on the nested object is needed so that animal.id gets carried forward
lion_track_nested_resampled_steps <- lion_track_nested  %>%  
  mutate(trks = map(data, function(x) 
    x %>% track_resample(rate = hours(2), tolerance = minutes(20)) %>% 
      steps_by_burst())) 



lion_steps <- lion_track_nested_resampled_steps %>% 
  select(animal.id, trks) %>% 
  unnest(trks)

# then convert resampled tracks to steps
#stp <- steps_by_burst(trk_nested_flat)


lion_steps <- lion_steps %>% 
  mutate(ta_deg = as_degree(ta_))
  
saveRDS(lion_steps, here("data/processed_data/lion_steps"))




