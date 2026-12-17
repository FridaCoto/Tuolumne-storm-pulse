library(readr)
library(dplyr)

event_clean <- read_csv(
  "data/event_clean.csv",
  show_col_types = FALSE
)

runoff_coefficient <- 0.042

event_effective <- event_clean %>%
  mutate(
    runoff_coefficient = runoff_coefficient,
    effective_precipitation_mm =
      runoff_coefficient * precip_mm
  )

event_effective %>%
  summarise(
    total_precip_mm = sum(precip_mm, na.rm = TRUE),
    total_effective_precip_mm =
      sum(effective_precipitation_mm, na.rm = TRUE),
    coefficient = first(runoff_coefficient),
    maximum_effective_precip_time =
      time[which.max(effective_precipitation_mm)],
    all_nonnegative =
      all(effective_precipitation_mm >= 0, na.rm = TRUE),
    all_not_exceeding_precip =
      all(
        effective_precipitation_mm <= precip_mm,
        na.rm = TRUE
      )
  )

write_csv(
  event_effective,
  "data/event_with_effective_precipitation.csv"
)