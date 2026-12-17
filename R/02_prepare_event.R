event_clean <- event_saved |>
  dplyr::transmute(
    time = time,
    precip_mm = precip_in * 25.4,
    discharge_m3s = discharge_cfs * 0.028316846592,
    q_records_in_hour = as.integer(q_records_in_hour)
  )


names(event_clean)
dplyr::glimpse(event_clean)

sum(duplicated(event_clean$time))
sum(is.na(event_clean$time))
sum(is.na(event_clean$precip_mm))
sum(is.na(event_clean$discharge_m3s))

range(event_clean$precip_mm)
range(event_clean$discharge_m3s)



readr::write_csv(
  event_clean,
  "data/event_clean.csv"
)










ggplot2::ggplot(
  event_clean,
  ggplot2::aes(x = time, y = precip_mm)
) +
  ggplot2::geom_col(fill = "steelblue") +
  ggplot2::labs(
    title = "Event 5 Hourly Precipitation",
    x = "Time UTC",
    y = "Precipitation (mm)"
  ) +
  ggplot2::theme_minimal()






ggplot2::ggplot(
  event_clean,
  ggplot2::aes(x = time, y = discharge_m3s)
) +
  ggplot2::geom_line(color = "firebrick", linewidth = 0.8) +
  ggplot2::labs(
    title = "Event 5 Observed Discharge",
    x = "Time UTC",
    y = "Discharge (m³/s)"
  ) +
  ggplot2::theme_minimal()