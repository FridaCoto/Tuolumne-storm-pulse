library(readr)
library(dplyr)

streams <- read_csv(
  "data/synthetic_streams_basin.csv",
  show_col_types = FALSE
) %>%
  mutate(
    slope_for_time = pmax(slope_travel_dec, 0.0001)
  )



streams %>%
  summarise(
    basin_area_mi2 = 299,
    median_slope = median(slope_travel_dec, na.rm = TRUE),
    slope_25th = quantile(slope_travel_dec, 0.25, na.rm = TRUE),
    slope_75th = quantile(slope_travel_dec, 0.75, na.rm = TRUE),
    mean_slope = mean(slope_travel_dec, na.rm = TRUE),
    median_length_m = median(length_m, na.rm = TRUE),
    total_network_length_km = sum(length_m, na.rm = TRUE) / 1000
  )












reference_slope <- median(
  streams$slope_travel_dec,
  na.rm = TRUE
)


reference_velocity_m_s <- 1.0
minimum_velocity_m_s <- 0.5

streams <- streams %>%
  mutate(
    velocity_raw_m_s =
      reference_velocity_m_s *
      sqrt(slope_for_time / reference_slope),
    
    velocity_m_s =
      pmax(velocity_raw_m_s, minimum_velocity_m_s),
    
    travel_time_seconds =
      length_m / velocity_m_s,
    
    travel_time_hours =
      travel_time_seconds / 3600
  )





streams %>%
  summarise(
    median_velocity_m_s = median(velocity_m_s),
    min_velocity_m_s = min(velocity_m_s),
    max_velocity_m_s = max(velocity_m_s),
    median_travel_time_hr = median(travel_time_hours),
    max_travel_time_hr = max(travel_time_hours)
  ) %>%
  print(width = Inf)




streams %>%
  arrange(desc(travel_time_hours)) %>%
  select(
    reach_id,
    length_m,
    slope_travel_dec,
    slope_for_time,
    velocity_m_s,
    travel_time_hours
  ) %>%
  slice_head(n = 10)




write_csv(
  streams,
  "data/streams_with_travel_time.csv"
)