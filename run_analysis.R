library(dplyr)
library(tidyverse)
library(ggplot2)

set.seed(1650)
bikes <- read.csv('/Users/juliakostin/Desktop/Fall 2026/STAT 1560/Data/sample_bike.csv')

bikes <- bikes %>%
  transmute(start_station = as.character(start_station),
            end_station = as.character(end_station),
            start_time = as.POSIXct(start_time, tz = "UTC"),
            end_time = as.POSIXct(end_time, tz = "UTC")) %>%
  drop_na(start_station, end_station, start_time, end_time) %>%
  filter(end_time >= start_time) %>%
  # drop likely false starts: same station, under 60 seconds
  filter(!(start_station == end_station &
             difftime(end_time, start_time, units = "secs") < 60))

rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-22")

daily_demand <- sum(replace_na(rates$rate, 0))
fleet_size <- round(0.3 * daily_demand) 

placements <- make_placements(rates, fleet_size)

stopifnot(sum(placements$even) == fleet_size,
          sum(placements$demand) == fleet_size)

results <- compare_placements(rates, placements, n_days = 20)
out <- summarize_results(results)

dir.create("results", showWarnings = FALSE)
write_csv(out$summary, "results/summary_table.csv")
write_csv(out$difference, "results/paired_difference.csv")
ggsave("results/boxplot_served_per_day.png", out$plot,
       width = 6, height = 4, dpi = 300)

