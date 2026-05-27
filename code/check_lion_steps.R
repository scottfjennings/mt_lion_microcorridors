

library(tidyverse)
library(here)

options(scipen = 999)

lion_steps <- readRDS(here("data/processed_data/lion_steps"))


# step lengths ----
lion_steps %>% 
  filter(sl_ > 0, sl_ < 5000) %>% 
  ggplot() +
  stat_density(aes(x = sl_)) +
  theme_bw()

lion_steps %>% 
  filter(sl_ > 0, sl_ < 1000) %>% 
  ggplot() +
  stat_density(aes(x = sl_)) +
  theme_bw()

lion_steps %>% 
  filter(sl_ > 0, sl_ < 100) %>% 
  ggplot() +
  stat_density(aes(x = sl_)) +
  theme_bw()

# many many steps with step length < 50m


lion_steps %>% 
  filter(sl_ > 500) %>%
  select(sl_) %>% 
  summary()

lion_steps %>% 
  filter(sl_ > 50, sl_ < 5000) %>% 
  ggplot() +
  stat_density(aes(x = sl_)) +
  theme_bw()


# turn angles ----

lion_steps %>% 
  ggplot() +
  stat_density(aes(x = ta_deg)) +
  theme_bw()


lion_steps %>% 
  filter(abs(ta_deg) < 90) %>% 
  ggplot() +
  stat_density(aes(x = ta_deg)) +
  theme_bw()


# defining movement step thresholds to use later in the workflow
# 90 degress is 1.570796 radians
# amt::as_rad(c(45, 90, 115))
# [1] 0.7853982 1.5707963 2.0071286
# amt::as_rad(c(30, 60, 90))
# [1] 0.5235988 1.0471976 1.5707963

movement_step_thresholds <- expand_grid(min.sl = c(100, 300, 500, 700, 900),
                                        max.ta = c(0.7853982, 1.5707963, 2.0071286)) %>% 
  mutate(max.sl = 3000)

movement_step_thresholds <- data.frame(min.sl = c(900, 500, 100),
                                       max.ta = c(0.5235988, 1.0471976, 1.5707963)) %>% 
  mutate(max.sl = 3000)

saveRDS(movement_step_thresholds, here("data/processed_data/movement_step_thresholds"))


# some other fun lion movement visualizations ----
# total distance traveled each day ----
# days with fewer fixes will likely have shorter daily.distance
# days with less actual movement will have daily.distance biased up relative to days with more true movement because of GPS error.
lion_daily_distance <- lion_steps %>% 
  mutate(date = as.Date(t1_)) %>% 
  group_by(animal.id, date) %>% 
  summarise(daily.distance = sum(sl_),
            max.sl = max(sl_),
            num.fix = n())

summary(lion_daily_distance)


# only 2.4% of days (with >10 fixes) have a max daily distance > 15 km
lion_daily_distance %>% filter(num.fix > 10, daily.distance > 15000) %>% nrow()/nrow(lion_daily_distance)


lion_daily_distance %>% 
  filter(num.fix > 10,
         daily.distance < 15000) %>%
  ggplot() +
  stat_density(aes(x = daily.distance)) +
  labs(x = "Cumulative daily distance traveled per mt lion per day") +
  annotate("label", x = Inf, y = Inf, hjust = 1, vjust = 1, size = 4,
           label = stringr::str_wrap("Only using days with \u2265 10 fixes. Max daily distance \u2265 15,000 m removed to improve clarity (0.2% of total daily max distances)", 50)
  ) +
  theme_bw()




################    below here is all looking at distance between different fixes   ################
# need to load lions_df with 1_create_steps.R
# next looking at daily displacement, distance between first and last fix each day
# noon to noon may be more meaningful than midnight to midnight since they're more likely actively moving at night

lion_daily_displacement <- lions_df %>% 
  arrange(animal.id, datetime.local) %>% 
  group_by(animal.id, date) %>% 
  summarise(
    x_start = first(X),
    y_start = first(Y),
    x_end   = last(X),
    y_end   = last(Y),
    t_start = first(datetime.local),
    t_end   = last(datetime.local),
    .groups = "drop"
  ) %>% 
  mutate(
    daily_displacement_m = sqrt((x_end - x_start)^2 + (y_end - y_start)^2),
    displacement.time = as.numeric(difftime(t_end, t_start, units = "hours"))
  )



lion_daily_displacement %>% filter(displacement.time > 18, daily_displacement_m > 10000) %>% nrow()/nrow(lion_daily_displacement)

lion_daily_displacement %>% 
  filter(displacement.time > 18, daily_displacement_m <= 10000) %>% 
  ggplot() +
  stat_density(aes(x = daily_displacement_m)) +
  labs(x = "Maximum daily displacent (distance between first and last fix) per mt lion per day") +
  annotate("label", x = Inf, y = Inf, hjust = 1, vjust = 1, size = 4,
           label = stringr::str_wrap("Only using days with \u2265 18 hours between first and last fix. Max daily displacement \u2265 10,000 m removed (0.9% of total daily displacement distances)", 50)
  ) +
  theme_bw()



lion_daily_maxdist <- lions_df %>%
  group_by(animal.id, date) %>%
  summarise(
    max_dist_m = if (n() < 2) NA_real_ else max(dist(cbind(X, Y))),
    num.fixes = n(),
    .groups = "drop"
  )

lion_daily_maxdist %>% 
  filter(num.fixes > 10, max_dist_m < 10000) %>% 
  ggplot() +
  stat_density(aes(x = max_dist_m)) +
  geom_vline(xintercept = 3421) +
  labs(x = "Maximum distance between any 2 fixes per mt lion per day") +
  annotate("label", x = Inf, y = Inf, hjust = 1, vjust = 1, size = 4,
           label = stringr::str_wrap("Only using lion-days with \u2265 10 fixes and daily max distance \u2264 10,000 m  (99.3% of lion-days)", 30)
  ) +
  annotate("label", x = 3421, y = Inf, hjust = 1, vjust = 1.2, size = 3,
           label = stringr::str_wrap("Lions are within 3.5 km diameter area on >75% of days", 15)
  ) +
  theme_bw()


lion_daily_maxdist %>% filter(num.fixes > 10, max_dist_m < 10000) %>% summary()


movement_lion_stepss <- lion_steps %>% 
  filter(sl_ >= 100, abs(ta_deg) <= 90)

summary(movement_lion_stepss$sl_)


zlength = 3000
ggplot() +
  stat_density(data = filter(lion_steps, sl_ < zlength), aes(x = sl_), color = "blue", fill = NA) +
  stat_density(data = filter(movement_lion_stepss, sl_ < zlength), aes(x = sl_), color = "green", fill = NA) +
  scale_x_continuous(breaks = seq(0, zlength, by = 100))



ggplot() +
  stat_density(data = lion_steps, aes(x = ta_deg), color = "blue", fill = NA) +
  stat_density(data = movement_lion_stepss, aes(x = ta_deg), color = "green", fill = NA) 

