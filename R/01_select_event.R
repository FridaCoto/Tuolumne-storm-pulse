event1_start <- lubridate::ymd_hm(
  "2010-10-23 04:00",
  tz = "UTC"
)

event1_end <- event1_start + lubridate::hours(168)

precip_event1 <- precip_check |>
  dplyr::filter(time >= event1_start, time <= event1_end)

discharge_event1 <- discharge_check |>
  dplyr::filter(time >= event1_start, time <= event1_end)















nrow(precip_event1)
nrow(discharge_event1)

range(precip_event1$time)
range(discharge_event1$time)

max(diff(sort(precip_event1$time)))
max(diff(sort(discharge_event1$time)))












expected_precip_records <- 168 + 1
expected_discharge_records <- 168 * 4 + 1

c(
  expected_precip_records = expected_precip_records,
  actual_precip_records = nrow(precip_event1),
  expected_discharge_records = expected_discharge_records,
  actual_discharge_records = nrow(discharge_event1)
)




candidate_starts <- data.frame(
  event = paste0("Event ", 1:5),
  start_text = c(
    "2010-10-23 04:00",
    "2018-04-06 11:00",
    "2021-10-24 09:00",
    "2022-12-29 12:00",
    "2016-10-30 11:00"
  )
)

candidate_starts$start <- lubridate::ymd_hm(
  candidate_starts$start_text,
  tz = "UTC"
)

candidate_starts$end <- candidate_starts$start +
  lubridate::hours(168)















coverage_results <- dplyr::bind_rows(
  lapply(seq_len(nrow(candidate_starts)), function(i) {
    
    p_times <- sort(unique(
      precip_check$time[
        precip_check$time >= candidate_starts$start[i] &
          precip_check$time <= candidate_starts$end[i]
      ]
    ))
    
    q_times <- sort(unique(
      discharge_check$time[
        discharge_check$time >= candidate_starts$start[i] &
          discharge_check$time <= candidate_starts$end[i]
      ]
    ))
    
    data.frame(
      event = candidate_starts$event[i],
      precip_records = length(p_times),
      discharge_records = length(q_times),
      max_precip_gap_hr = max(
        as.numeric(diff(p_times), units = "hours")
      ),
      max_discharge_gap_hr = max(
        as.numeric(diff(q_times), units = "hours")
      )
    )
  })
)

coverage_results









event5_start <- lubridate::ymd_hm(
  "2016-10-30 11:00",
  tz = "UTC"
)

event5_window_end <- event5_start +
  lubridate::hours(168)

precip_event5 <- precip_check |>
  dplyr::filter(
    time >= event5_start,
    time <= event5_window_end
  )

discharge_event5 <- discharge_check |>
  dplyr::filter(
    time >= event5_start,
    time <= event5_window_end
  )





nrow(precip_event5)
nrow(discharge_event5)

range(precip_event5$time)
range(discharge_event5$time)

max(diff(sort(precip_event5$time)))
max(diff(sort(discharge_event5$time)))










rain5_times <- sort(rain5$time)

rain5_gaps <- data.frame(
  start = rain5_times[-length(rain5_times)],
  end = rain5_times[-1],
  gap_hours = as.numeric(
    diff(rain5_times),
    units = "hours"
  )
)

rain5_gaps[
  order(-rain5_gaps$gap_hours),
][1:10, ]








last_rain5_time <- max(rain5$time)

precip_event5 |>
  dplyr::filter(
    time > last_rain5_time,
    Precipitation_In > 0
  )











event5_storm_start <- lubridate::ymd_hm(
  "2016-10-30 11:00",
  tz = "UTC"
)

event5_analysis_end <- lubridate::ymd_hm(
  "2016-11-01 06:59",
  tz = "UTC"
)

event5_storm_precip <- precip_check |>
  dplyr::filter(
    time >= event5_storm_start,
    time <= event5_storm_end
  )

event5_storm_precip |>
  dplyr::summarise(
    storm_start = min(time),
    storm_end = max(time),
    total_precip_in = sum(Precipitation_In),
    max_hourly_precip_in = max(Precipitation_In)
  )






event5_analysis_end <- lubridate::ymd_hm(
  "2016-11-01 06:59",
  tz = "UTC"
)

precip_event5_selected <- precip_check |>
  dplyr::filter(
    time >= event5_storm_start,
    time <= event5_analysis_end
  ) |>
  dplyr::select(
    time,
    precip_in = Precipitation_In
  )

discharge_event5_selected <- discharge_check |>
  dplyr::filter(
    time >= event5_storm_start,
    time <= event5_analysis_end
  ) |>
  dplyr::mutate(
    time_hour = lubridate::floor_date(time, unit = "hour")
  ) |>
  dplyr::group_by(time = time_hour) |>
  dplyr::summarise(
    discharge_cfs = mean(discharge),
    q_records_in_hour = dplyr::n(),
    .groups = "drop"
  )

event <- precip_event5_selected |>
  dplyr::left_join(
    discharge_event5_selected,
    by = "time"
  )

















precip_event5_selected <- precip_check |>
  dplyr::filter(
    time >= event5_storm_start,
    time <= event5_analysis_end
  ) |>
  dplyr::select(
    time,
    precip_in = Precipitation_In
  )

discharge_event5_selected <- discharge_check |>
  dplyr::filter(
    time >= event5_storm_start,
    time <= event5_analysis_end
  ) |>
  dplyr::mutate(
    time_hour = lubridate::floor_date(time, unit = "hour")
  ) |>
  dplyr::group_by(time = time_hour) |>
  dplyr::summarise(
    discharge_cfs = mean(discharge),
    q_records_in_hour = dplyr::n(),
    .groups = "drop"
  )

event <- precip_event5_selected |>
  dplyr::left_join(
    discharge_event5_selected,
    by = "time"
  )




table(event$q_records_in_hour)

sum(is.na(event$precip_in))
sum(is.na(event$discharge_cfs))