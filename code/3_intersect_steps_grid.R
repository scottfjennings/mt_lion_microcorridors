


library(tidyverse)
library(here)
library(terra)
library(sf)


source(here("code/2_make_spatial_grid.R"))


lion_steps <- readRDS(here("data/processed_data/lion_steps"))

lion_steps <- lion_steps %>% 
  mutate(year = year(t1_))


movement_step_thresholds <- readRDS(here("data/processed_data/movement_step_thresholds"))

# min_sl = movement_step_thresholds$min.sl[1]
# max_sl = movement_step_thresholds$max.sl[1]
# max_ta = movement_step_thresholds$max.ta[1]


make_step_lines <- function(lion_steps, min_sl, max_sl, max_ta) {
  
  steps_filtered <- filter(lion_steps, sl_ > min_sl, sl_ < max_sl, ta_ < max_ta) %>% 
    group_by(animal.id, burst_) %>% 
    mutate(step.id = paste(animal.id, burst_, row_number(), sep = "_")) %>% 
    ungroup()
  
if(count(steps_filtered, step.id) %>% filter(n > 1) %>% nrow() > 0)
  stop("step id not unique")
  
  steps_longer <- steps_filtered %>% 
    select(step.id, year, sl_, ta_, x1_, x2_, y1_, y2_) %>% 
    pivot_longer(cols = c(x1_, x2_, y1_, y2_)) %>% 
    mutate(step.end = str_extract(name, "(\\d+)"),
           coord = str_extract(name, "(\\D+)"))
  
  steps_longer_coords <- steps_longer %>% 
    pivot_wider(id_cols = c(step.id, year, sl_, ta_, step.end), names_from = coord)
  
  
  step_lines <- steps_longer_coords %>%
    st_as_sf(coords = c("x", "y"), crs = 32610) %>%
    arrange(step.id, step.end) %>% 
    group_by(step.id, year, sl_, ta_) %>%
    dplyr::summarize(do_union=FALSE) %>%  # do_union=FALSE doesn't work as well
    st_cast("LINESTRING") 
  
}

step_lines <- make_step_lines(lion_steps, movement_step_thresholds$min.sl[1], movement_step_thresholds$max.sl[1], movement_step_thresholds$max.ta[1])

step_lines_vect <- vect(step_lines)

# from 2_make_spatial_grid.R
target_grid <- make_target_grid()

values(target_grid) = 1

crs(target_grid) <- crs(step_lines)
#names(target_grid) <- "cell_value"

grid_steps <- extract(target_grid, step_lines_vect, cells = TRUE)


grid_steps <- grid_steps %>%
  mutate(step.id = step_lines$step.id[ID],
         step_length = step_lines$sl_[ID],
         year = step_lines$year[ID])



cell_counts <- grid_steps %>%
  count(year, cell, name = "n.steps")



# also need to count how many lion/year terrritories there were for each cell
# lion-year home ranges are here "C:\Users\ScottJennings\OneDrive - Audubon Canyon Ranch\Projects\other_research\mt_lion_data_work\output\a_loCoH home ranges/all_lion_year_hrs"

all_lion_year_hrs <- readRDS("C:/Users/ScottJennings/OneDrive - Audubon Canyon Ranch/Projects/other_research/mt_lion_data_work/output/a_loCoH home ranges/all_lion_year_hrs") %>% 
  rename(animal.id = ID)

grid_hrs <- extract(target_grid, all_lion_year_hrs, cells = TRUE)

grid_hrs <- grid_hrs %>%
  mutate(animal.id = all_lion_year_hrs$animal.id[ID],
         year = all_lion_year_hrs$year[ID])


cell_hr_years <- grid_hrs %>%
  count(year, cell, name = "n.hrs")


cell_hr_years_steps <- full_join(cell_hr_years, cell_counts)

mean_cell_hr_years_steps <- cell_hr_years_steps %>% 
  mutate(cell.step.rate = n.steps/n.hrs) %>% 
  group_by(cell) %>% 
  summarise(mean.cell.step.rate = mean(cell.step.rate, na.rm = TRUE)) %>% 
  ungroup() %>% 
  mutate(mean.cell.step.rate = replace_na(mean.cell.step.rate, 0))

heat_rast <- target_grid
values(heat_rast) <- 0

heat_rast[mean_cell_hr_years_steps$cell] <- mean_cell_hr_years_steps$mean.cell.step.rate


writeRaster(heat_rast, here("outputs/maps/raster/test_micro_corridor.tif"), overwrite = TRUE)

plot(heat_rast)

heat_rast

