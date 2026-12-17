library(readr)
library(dplyr)

streams <- read_csv(
  "data/streams_with_cumulative_travel_time.csv",
  show_col_types = FALSE
)

from_nodes <- unique(streams$from_node)
to_nodes <- unique(streams$to_node)

headwater_nodes <- setdiff(from_nodes, to_nodes)

length(headwater_nodes)
headwater_nodes[1:10]











all_nodes <- sort(
  unique(c(streams$from_node, streams$to_node))
)

node_arrival_time <- setNames(
  rep(Inf, length(all_nodes)),
  as.character(all_nodes)
)

node_arrival_time[
  as.character(headwater_nodes)
] <- 0

repeat {
  changed <- FALSE
  
  for (i in seq_len(nrow(streams))) {
    from_node <- as.character(streams$from_node[i])
    to_node <- as.character(streams$to_node[i])
    
    if (is.finite(node_arrival_time[from_node])) {
      proposed_time <-
        node_arrival_time[from_node] +
        streams$travel_time_hours[i]
      
      if (proposed_time < node_arrival_time[to_node]) {
        node_arrival_time[to_node] <- proposed_time
        changed <- TRUE
      }
    }
  }
  
  if (!changed) {
    break
  }
}

streams <- streams %>%
  mutate(
    arrival_time_from_headwater_hr =
      unname(
        node_arrival_time[
          as.character(from_node)
        ]
      )
  )

streams %>%
  summarise(
    n_reaches = n(),
    unreached_reaches =
      sum(!is.finite(arrival_time_from_headwater_hr)),
    minimum_arrival_hr =
      min(arrival_time_from_headwater_hr),
    median_arrival_hr =
      median(arrival_time_from_headwater_hr),
    maximum_arrival_hr =
      max(arrival_time_from_headwater_hr)
  ) %>%
  print(width = Inf)









write_csv(
  streams,
  "data/streams_with_routing_times.csv"
)











library(lubridate)

event_raw <- read_csv(
  "data/event_with_effective_precipitation.csv",
  col_types = cols(
    time = col_character()
  ),
  show_col_types = FALSE
)

event <- event_raw %>%
  filter(
    !is.na(time),
    trimws(time) != ""
  ) %>%
  mutate(
    time = gsub("T", " ", time),
    time = gsub("Z$", "", time),
    time = gsub(" UTC$", "", time),
    time = parse_date_time(
      time,
      orders = c("ymd HMS", "ymd HM"),
      tz = "UTC"
    )
  )

sum(is.na(event$time))
nrow(event)
range(event$time)

sum(is.na(event$time))
nrow(event)
range(event$time)


analysis_window_hours <- 168  # provisional

storm_start <- min(event$time, na.rm = TRUE)

storm_forcing <- tibble(
  time = seq(
    from = storm_start,
    by = "1 hour",
    length.out = analysis_window_hours
  )
) %>%
  left_join(
    event %>%
      select(
        time,
        precip_mm,
        effective_precipitation_mm,
        discharge_m3s
      ),
    by = "time"
  ) %>%
  mutate(
    hour_since_storm =
      as.numeric(difftime(time, storm_start, units = "hours")),
    
    precip_mm =
      replace_na(precip_mm, 0),
    
    effective_precipitation_mm =
      replace_na(effective_precipitation_mm, 0)
  )






frame_summary <- storm_forcing %>%
  transmute(
    time,
    hour_since_storm,
    effective_precipitation_mm,
    
    active_reaches = vapply(
      hour_since_storm,
      function(h) {
        sum(
          streams$visualization_activation_hr <= h
        )
      },
      integer(1)
    ),
    
    total_reaches = nrow(streams)
  )

frame_summary %>%
  slice(c(1, 10, 25, 50, 100, 168))




maximum_network_time_hr <- max(
  streams$cumulative_travel_time_hours,
  na.rm = TRUE
)

streams <- streams %>%
  mutate(
    visualization_activation_hr =
      maximum_network_time_hr -
      cumulative_travel_time_hours
  )

streams %>%
  summarise(
    minimum_activation_hr =
      min(visualization_activation_hr),
    median_activation_hr =
      median(visualization_activation_hr),
    maximum_activation_hr =
      max(visualization_activation_hr)
  ) %>%
  print(width = Inf)


write_csv(
  streams,
  "data/streams_for_visualization.csv"
)


  