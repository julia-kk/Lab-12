#' Estimate hourly request rates from bike-share trip data
#'
#' @param data A cleaned data frame (see Step 0) with columns
#' `start_station` and `end_station` (character) and `start_time` and
#' `end_time` (POSIXct, "UTC"). A start station of "R" adds a bike to the
#' end station; an end station of "R" removes a bike from the start
#' station. Rows before the window are used only to set the starting
#' inventory.
#' @param window_start,window_end Dates such as "2022-02-16" giving the
#' observation window [window_start, window_end), a whole number of days.
#' @return A tibble with one row per observed origin-destination pair and
#' hour 0-23: `origin`, `destination`, `hour`, `observed_rate`
#' (departures per day in that hour), `availability` (fraction of that
#' hour's observation time with at least one bike at the origin), and
#' `rate` = observed_rate / availability (NA when availability is 0).
#' @examples
#' # after cleaning the data as in Step 0:
#' estimate_arrival_rates(bikes, "2022-02-16", "2022-02-22")
estimate_arrival_rates <- function(data, window_start, window_end) {
  # 1. CHECK THE INPUT (the data were already cleaned in Step 0)
  needed <- c("start_station", "end_station", "start_time", "end_time")
  if (!all(needed %in% names(data))) {
    stop("`data` must have columns: ", paste(needed, collapse = ", "))
  }
  if (!is.character(data$start_station) || !is.character(data$end_station) ||
      !inherits(data$start_time, "POSIXct") ||
      !inherits(data$end_time, "POSIXct")) {
    stop("Stations must be character and times POSIXct; ",
         "clean the data first.")
  }
  trips <- data |> mutate(row = row_number()) # keep original row order
  if (anyNA(trips[needed])) {
    stop("Stations and times must not be missing.")
  }
  if (any(trips$end_time < trips$start_time)) {
    stop("Every end_time must be at or after its start_time.")
  }
  window_start <- as.POSIXct(window_start, tz = "UTC")
  window_end <- as.POSIXct(window_end, tz = "UTC")
  n_days <- as.numeric(difftime(window_end, window_start, units = "days"))
  if (is.na(n_days) || n_days < 1 || n_days != round(n_days) ||
      format(window_start, "%M:%S") != "00:00") {
    stop("The window must start on the hour and cover a whole number ",
         "of days.")
  }
  # EVENT TABLE (TAKEN FROM WEEK 10)
  # priority orders events with the same time:
  # 1 = rebalancing addition, 2 = customer departure,
  # 3 = customer arrival, 4 = rebalancing removal
  customers <- trips |> filter(start_station != "R", end_station != "R")
  added <- trips |> filter(start_station == "R")
  removed <- trips |> filter(end_station == "R")
  events <- bind_rows(
    tibble(station = added$end_station, time = added$end_time,
           change = 1, priority = 1, row = added$row),
    tibble(station = customers$start_station, time = customers$start_time,
           change = -1, priority = 2, row = customers$row),
    tibble(station = customers$end_station, time = customers$end_time,
           change = 1, priority = 3, row = customers$row),
    tibble(station = removed$start_station, time = removed$start_time,
           change = -1, priority = 4, row = removed$row)
  )
  # 3. HOUR MARKERS
  # added a "no change" event at every hr mark (and at window end) for
  # every station
  # then, the gap between 2 consecutive events at a station is always in
  # a single hour!
  hour_marks <- seq(window_start, window_end, by = "hour")
  markers <- expand_grid(station = unique(events$station),
                         time = hour_marks) |>
    mutate(change = 0, priority = 5, row = 0)
  # 4. INVENTORY AFTER EVERY EVENT (WEEK 10)
  # every station starts at 0
  # cumsum() does the same job as the week 10 loop, this is just easier for me
  # next_time = when station next event happens
  inventory <- bind_rows(events, markers) |>
    arrange(time, priority, row) |>
    group_by(station) |>
    mutate(count = cumsum(change),
           next_time = lead(time)) |>
    ungroup()
  if (any(inventory$count < 0)) {
    warning("Some station counts are negative (a bike left an empty ",
            "station); those periods count as unavailable.")
  }
  # 5. AVAILABILITY
  # calculates share of each hour with at least one bike
  # count stays the same from `time` until `next_time`
  availability <- inventory |>
    filter(time >= window_start, time < window_end, !is.na(next_time)) |>
    mutate(hour = hour(time),
           seconds = as.numeric(difftime(next_time, time, units = "secs")),
           seconds_with_bike = ifelse(count > 0, seconds, 0)) |>
    group_by(origin = station, hour) |>
    summarise(availability = sum(seconds_with_bike) / (n_days * 3600),
              .groups = "drop")
  # 6. OBSERVED DEPARTURES PER DAY (all 24 hours)
  observed <- customers |>
    filter(start_time >= window_start, start_time < window_end) |>
    mutate(hour = hour(start_time)) |>
    count(origin = start_station, destination = end_station, hour) |>
    complete(nesting(origin, destination), hour = 0:23,
             fill = list(n = 0)) |>
    mutate(observed_rate = n / n_days)
  # 7. ADJUST FOR AVAILABILITY
  observed |>
    left_join(availability, by = c("origin", "hour")) |>
    mutate(rate = ifelse(availability > 0,
                         observed_rate / availability, NA)) |>
    select(origin, destination, hour, observed_rate, availability, rate) |>
    arrange(origin, destination, hour)
}

#' Simulate bike-share requests from hourly rates using thinning
#'
#' @param rates A data frame with columns `origin`, `destination`, `hour`
#' (0-23), and `rate` (requests per hour), such as the output of
#' estimate_arrival_rates(). NA rates and missing hours count as 0.
#' @param start_time,end_time Date-times such as "2022-03-01" or
#' "2022-03-01 08:30:00" giving the window [start_time, end_time).
#' @return A tibble with columns `origin`, `destination`, and
#' `arrival_time`, sorted by time (zero rows if there are no arrivals).
#' @examples
#' toy <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 2)
#' simulate_arrivals(toy, "2022-03-01", "2022-03-02")
simulate_arrivals <- function(rates, start_time, end_time) {
  # 0. CHECK THE INPUT
  needed <- c("origin", "destination", "hour", "rate")
  if (!all(needed %in% names(rates))) {
    stop("`rates` must have columns: ", paste(needed, collapse = ", "))
  }
  if (any(rates$rate < 0, na.rm = TRUE)) stop("Rates cannot be negative.")
  if (!all(rates$hour %in% 0:23)) stop("`hour` must be between 0 and 23.")
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  total_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
  if (is.na(total_hours) || total_hours < 0) {
    stop("end_time must be at or after start_time.")
  }
  # PREPARE EMPTY TABLE WITH THE RIGHT STRUCTURE
  arrivals <- tibble(origin = character(), destination = character(),
                     arrival_time = as.POSIXct(character(), tz = "UTC"))
  pairs <- distinct(rates, origin, destination)
  for (k in seq_len(nrow(pairs))) {
    pair <- rates |>
      filter(origin == pairs$origin[k], destination == pairs$destination[k])
    # the pair's 24 hourly rates (position 1 = hour 0, ..., 24 = hour 23)
    hourly <- rep(0, 24)
    hourly[pair$hour + 1] <- pair$rate
    hourly[is.na(hourly)] <- 0
    M <- max(hourly)
    if (M == 0) next # means there were no arrivals for this pair
    # candidates from a constant-rate process with rate M: add exponential
    # waiting times (in hours) until we pass the end of the window
    candidates <- c()
    t <- 0
    repeat {
      t <- t + rexp(1, rate = M)
      if (t >= total_hours) break
      candidates <- c(candidates, t)
    }
    if (length(candidates) == 0) next
    times <- start_time + candidates * 3600 # hours -> seconds
    # thinning: keep a candidate in hour h with probability hourly[h] / M
    accept_prob <- hourly[hour(times) + 1] / M
    keep <- runif(length(times)) < accept_prob
    new_arrivals <- tibble(origin = as.character(pairs$origin[k]),
                           destination = as.character(pairs$destination[k]),
                           arrival_time = times[keep])
    arrivals <- bind_rows(arrivals, new_arrivals)
  }
  arrange(arrivals, arrival_time)
}

#' @description round a vector non-negative weights to integers summing to total, 
#' allocating bikes to stations
#' @param weights number of requests the station receives
#' @param total number of total requests received that day
#' @return the number of bikes each station should be allocated
allocate_proportional <- function(weights, total) {
  weights[!is.finite(weights)] <- 0
  if (sum(weights) == 0) {
    weights <- rep(1, length(weights))
  }
  exact <- weights / sum(weights) * total
  base <- floor(exact)
  left <- total - sum(base)
  
  # give one extra bike to the left stations with the largest remainders
  extra <- rank(-(exact - base), ties.method = "first") <= left
  as.integer(base + extra)
}

#' @description places bikes at stations in two ways: based on demand and by even allocation
#' @param rates the output of estimate_arrival_rates
#' @param fleet_size the total number of bikes available
#' @return tibble with station, the number of bikes at each station based on even 
#' allocation, and the number of bikes at each station based on demand
make_placements <- function(rates, fleet_size){
  stations <- sort(unique(c(rates$origin, rates$destination)))
  
  #expected departures per day per station
  departures <- rates %>%
    mutate(rate = replace_na(rate, 0)) %>%
    group_by(station = origin) %>%
    summarise(demand = sum(rate), .groups = "drop")
  
  tibble(station = stations) %>%
    left_join(departures, by = "station") %>%
    mutate(demand = replace_na(demand, 0), 
           even = allocate_proportional(rep(1, n()), fleet_size),
           demand = allocate_proportional(demand, fleet_size))
}

#' @description evaluates how many requests are served for every station based 
#' on a given method of bike placement
#' @param placement integer vector of how many bikes are at each station
#' @param requests the data frame with every request each station receives 
#' from simulate_arrivals()
#' @return a list of how many requests are served and the total number of requests received
evaluate_placement <- function(placement, requests){
  inventory <- placement
  o <- match(requests$origin, names(inventory))
  d <- match(requests$destination, names(inventory))
  if (anyNA(o) || anyNA(d)) {
    stop("Every station in requests must appear in placement.")
  }
  served <- 0
  unserved <- 0
  
  for (i in seq_along(o)){
    if(inventory[o[i]]>0){
      inventory[o[i]] <- inventory[o[i]] - 1
      inventory[d[i]] <- inventory[d[i]] + 1
      served <- served + 1
    }
  }
  list(served = served, total = length(o), inventory = inventory) 
}

#' @description simulates the same calendar day multiple times and compares bike placements
#' @param rates from estimate_arrival
#' @param n_days the number of times the simulation is run
#' @param day_start calendar day the simulation begins
#' @param day_end calendar day the simulation ends
#' @return tibble with the simulation count and the number of requests served 
#' compared to the total for the two methods of allocation
compare_placements <- function(rates, placements, n_days, day_start = "2022-03-01",
                               day_end = "2022-03-02"){
  
  even <- setNames(placements$even, placements$station)
  demand <- setNames(placements$demand, placements$station)
  
  map_dfr(seq_len(n_days), function(day){
    requests <- simulate_arrivals(rates, day_start, day_end)
    a <- evaluate_placement(even, requests)
    b <- evaluate_placement(demand, requests)
    tibble(day = day, total = a[["total"]],
           served_even = a[["served"]], served_demand = b[["served"]])
    
  })
}

#' @description summarizes the results of the simulations with a summary table,
#' a t-test, and a boxplot
#' @param results results from compare_placements
#' @return a list with the summary table, t-test results, and boxplot
summarize_results <- function(results) {
  mean_se <- function(x) c(mean = mean(x), se = sd(x) / sqrt(length(x)))
  
  results <- results %>%
    mutate(frac_even = served_even / total,
           frac_demand = served_demand / total,
           diff = served_demand - served_even)
  
  summary_tbl <- tibble(
    placement = c("even", "demand"),
    mean_served = c(mean(results$served_even), mean(results$served_demand)),
    se = c(mean_se(results$served_even)["se"],
           mean_se(results$served_demand)["se"]),
    mean_fraction = c(mean(results$frac_even), mean(results$frac_demand))
  )
  
  # paired difference
  tt <- t.test(results$diff)
  diff_tbl <- tibble(mean_diff = unname(tt$estimate),
                     ci_low = tt$conf.int[1], ci_high = tt$conf.int[2])
  
  plot <- results %>%
    pivot_longer(c(served_even, served_demand),
                 names_to = "placement", values_to = "served") %>%
    mutate(placement = str_remove(placement, "served_")) %>%
    ggplot(aes(placement, served)) +
    geom_boxplot() +
    labs(y = "Requests served per day",
         title = "Requests served: even vs demand-based placement")
  
  list(summary = summary_tbl, difference = diff_tbl, plot = plot)
}
