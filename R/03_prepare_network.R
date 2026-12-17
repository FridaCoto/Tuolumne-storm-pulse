library(readr)
library(dplyr)

streams <- read_csv(
  "data/synthetic_streams_basin.csv",
  show_col_types = FALSE
)

nrow(streams)
names(streams)




streams %>%
  summarise(
    n_reaches = n(),
    missing_length = sum(is.na(length_m)),
    missing_slope = sum(is.na(slope_travel_dec)),
    zero_slope = sum(slope_travel_dec == 0, na.rm = TRUE),
    negative_slope = sum(slope_travel_dec < 0, na.rm = TRUE),
    min_length_m = min(length_m, na.rm = TRUE),
    max_length_m = max(length_m, na.rm = TRUE),
    min_slope = min(slope_travel_dec, na.rm = TRUE),
    max_slope = max(slope_travel_dec, na.rm = TRUE)
  )
















streams %>%
  summarise(
    n_reaches = n(),
    missing_length = sum(is.na(length_m)),
    missing_slope = sum(is.na(slope_travel_dec)),
    zero_slope = sum(slope_travel_dec == 0, na.rm = TRUE),
    negative_slope = sum(slope_travel_dec < 0, na.rm = TRUE),
    min_length_m = min(length_m, na.rm = TRUE),
    max_length_m = max(length_m, na.rm = TRUE),
    min_slope = min(slope_travel_dec, na.rm = TRUE),
    max_slope = max(slope_travel_dec, na.rm = TRUE)
  ) %>%
  print(width = Inf)
















streams <- streams %>%
  mutate(
    slope_for_time = pmax(slope_travel_dec, 0.0001)
  )

streams %>%
  summarise(
    zero_original = sum(slope_travel_dec == 0),
    min_slope_for_time = min(slope_for_time),
    negative_slope_for_time = sum(slope_for_time < 0)
  )