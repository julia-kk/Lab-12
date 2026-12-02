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

daily_demand <- sum(replace_na(rates$rate, 0))        # expected requests/day
fleet_size   <- round(0.3 * daily_demand)             # tune this: try 0.1-0.5

placements <- make_placements(rates, fleet_size)

stopifnot(sum(placements$even) == fleet_size,
          sum(placements$demand) == fleet_size)

results <- compare_placements(rates, placements, n_days = 20)


mean_se <- function(x) c(mean = mean(x), se = sd(x) / sqrt(length(x)))

results <- results |>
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

summary_tbl

# paired difference (demand - even) with 95% CI
tt <- t.test(results$diff)
diff_tbl <- tibble(mean_diff = unname(tt$estimate),
                   ci_low = tt$conf.int[1], ci_high = tt$conf.int[2])

diff_tbl

plot <- results |>
  pivot_longer(c(served_even, served_demand),
               names_to = "placement", values_to = "served") |>
  mutate(placement = str_remove(placement, "served_")) |>
  ggplot(aes(placement, served)) +
  geom_boxplot() +
  labs(y = "Requests served per day",
       title = "Requests served: even vs demand-based placement")

list(summary = summary_tbl, difference = diff_tbl, plot = plot)

plot
