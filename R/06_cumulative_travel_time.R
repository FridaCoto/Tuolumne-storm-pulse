library(readr)
library(dplyr)

streams <- read_csv(
  "data/streams_with_travel_time.csv",
  show_col_types = FALSE
)

streams %>%
  summarise(
    n_reaches = n(),
    n_from_nodes = n_distinct(from_node),
    n_to_nodes = n_distinct(to_node),
    n_total_nodes = n_distinct(c(from_node, to_node))
  )








from_nodes <- unique(streams$from_node)
to_nodes <- unique(streams$to_node)

outlet_candidates <- setdiff(to_nodes, from_nodes)

outlet_candidates
length(outlet_candidates)










node_time <- setNames(
  0,
  as.character(outlet_candidates)
)

cumulative_time <- rep(
  NA_real_,
  nrow(streams)
)

repeat {
  eligible <- which(
    is.na(cumulative_time) &
      as.character(streams$to_node) %in% names(node_time)
  )
  
  if (length(eligible) == 0) {
    break
  }
  
  downstream_time <- node_time[
    as.character(streams$to_node[eligible])
  ]
  
  cumulative_time[eligible] <-
    streams$travel_time_hours[eligible] +
    unname(downstream_time)
  
  node_time[
    as.character(streams$from_node[eligible])
  ] <- cumulative_time[eligible]
}

streams <- streams %>%
  mutate(
    cumulative_travel_time_hours = cumulative_time
  )

streams %>%
  summarise(
    n_reaches = n(),
    unreached_reaches =
      sum(is.na(cumulative_travel_time_hours)),
    minimum_cumulative_time_hr =
      min(cumulative_travel_time_hours, na.rm = TRUE),
    median_cumulative_time_hr =
      median(cumulative_travel_time_hours, na.rm = TRUE),
    maximum_cumulative_time_hr =
      max(cumulative_travel_time_hours, na.rm = TRUE)
  )







streams %>%
  summarise(
    n_reaches = n(),
    unreached_reaches =
      sum(is.na(cumulative_travel_time_hours)),
    minimum_cumulative_time_hr =
      min(cumulative_travel_time_hours, na.rm = TRUE),
    median_cumulative_time_hr =
      median(cumulative_travel_time_hours, na.rm = TRUE),
    maximum_cumulative_time_hr =
      max(cumulative_travel_time_hours, na.rm = TRUE)
  ) %>%
  print(width = Inf)





write_csv(
  streams,
  "data/streams_with_cumulative_travel_time.csv"
)