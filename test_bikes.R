library(testthat)
library(tidyverse)
library(lubridate)

# ================================================================
# 1. RATE ESTIMATION
# ================================================================
# Window: 2022-02-16 to 2022-02-18 (n_days = 2). Day 2 has no trips.
#   R -> A   ends 02-15 12:00   adds a bike to A before the window (A = 1)
#   A -> B   02-16 08:30 to 08:45
#   B -> A   02-16 09:10 to 09:20
# Station A has 0 bikes from 08:30 to 09:20 on day 1:
#   hour 8: 1800 s empty, hour 9: 1200 s empty
# Station B has its bike from 08:45 to 09:10 on day 1:
#   hour 8: 900 s, hour 9: 600 s, all other hours: 0 s
test_that("estimate_arrival_rates matches a hand calculation", {
  trips <- tibble(
    start_station = c("R", "A", "B"),
    end_station   = c("A", "B", "A"),
    start_time = utc(c("2022-02-15 11:00:00", "2022-02-16 08:30:00",
                       "2022-02-16 09:10:00")),
    end_time   = utc(c("2022-02-15 12:00:00", "2022-02-16 08:45:00",
                       "2022-02-16 09:20:00"))
  )
  expect_no_warning(
    rates <- estimate_arrival_rates(trips, "2022-02-16", "2022-02-18")
  )
  expect_equal(nrow(rates), 48)
  
  get <- function(o, d, h, col) {
    rates[[col]][rates$origin == o & rates$destination == d & rates$hour == h]
  }
  # A->B, hour 8: 1 trip / 2 days = 0.5
  #   availability = (2*3600 - 1800) / (2*3600) = 0.75
  #   rate = 0.5 / 0.75 = 2/3  (higher than observed: adjusts for empty time)
  expect_equal(get("A", "B", 8, "observed_rate"), 0.5)
  expect_equal(get("A", "B", 8, "availability"), 0.75)
  expect_equal(get("A", "B", 8, "rate"), 2 / 3)
  expect_gt(get("A", "B", 8, "rate"), get("A", "B", 8, "observed_rate"))
  
  # A->B, hour 9: no trips, availability (7200 - 1200) / 7200 = 5/6, rate 0
  expect_equal(get("A", "B", 9, "availability"), 5 / 6)
  expect_equal(get("A", "B", 9, "rate"), 0)
  
  # A->B, hour 3: no trips on either day, bike always there
  expect_equal(get("A", "B", 3, "availability"), 1)
  expect_equal(get("A", "B", 3, "rate"), 0)
  
  # B->A, hour 9: observed 0.5, availability 600 / 7200 = 1/12
  #   rate = 0.5 / (1/12) = 6
  expect_equal(get("B", "A", 9, "availability"), 1 / 12)
  expect_equal(get("B", "A", 9, "rate"), 6)
  
  # B->A, hour 8: availability 900 / 7200 = 0.125, no trips -> rate 0
  expect_equal(get("B", "A", 8, "availability"), 0.125)
  expect_equal(get("B", "A", 8, "rate"), 0)
  
  # B->A, hour 3: B never has a bike -> availability 0 -> rate is NA
  expect_equal(get("B", "A", 3, "availability"), 0)
  expect_true(is.na(get("B", "A", 3, "rate")))
})

test_that("estimate_arrival_rates rejects bad input", {
  trips <- tibble(
    start_station = "A", end_station = "B",
    start_time = utc("2022-02-16 08:30:00"),
    end_time   = utc("2022-02-16 08:45:00")
  )
  # window must start on the hour
  expect_error(estimate_arrival_rates(trips, "2022-02-16 00:30:00",
                                      "2022-02-18"))
  # window must be a whole number of days
  expect_error(estimate_arrival_rates(trips, "2022-02-16",
                                      "2022-02-16 12:00:00"))
  # end before start
  bad <- trips |> mutate(end_time = utc("2022-02-16 08:00:00"))
  expect_error(estimate_arrival_rates(bad, "2022-02-16", "2022-02-17"))
  # missing columns
  expect_error(estimate_arrival_rates(select(trips, -end_time),
                                      "2022-02-16", "2022-02-17"))
})

# ================================================================
# 2. ARRIVAL SIMULATION
# ================================================================

test_that("zero and NA rates produce no requests", {
  zero <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 0)
  out <- simulate_arrivals(zero, "2022-03-01", "2022-03-02")
  expect_equal(nrow(out), 0)
  expect_named(out, c("origin", "destination", "arrival_time"))
  
  na_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                     rate = NA_real_)
  expect_equal(nrow(simulate_arrivals(na_rates, "2022-03-01",
                                      "2022-03-02")), 0)
  
  # empty window
  toy <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 5)
  expect_equal(nrow(simulate_arrivals(toy, "2022-03-01", "2022-03-01")), 0)
})
test_that("simulated times, stations, and acceptance are valid", {
  set.seed(1)
  # rate is positive only in hour 8, so thinning must reject every
  # candidate outside hour 8
  rates <- tibble(
    origin      = c("A", "B"),
    destination = c("B", "C"),
    hour        = 8,
    rate        = c(10, 6)
  )
  out <- simulate_arrivals(rates, "2022-03-01", "2022-03-03")  # 2 days
  
  expect_gt(nrow(out), 0)
  expect_true(all(out$arrival_time >= utc("2022-03-01")))
  expect_true(all(out$arrival_time <  utc("2022-03-03")))
  expect_false(is.unsorted(out$arrival_time))
  expect_true(all(hour(out$arrival_time) == 8))
  
  # only the OD pairs we supplied appear, with their own destinations
  pair <- paste(out$origin, out$destination)
  expect_true(all(pair %in% c("A B", "B C")))
})

test_that("average simulated counts match expected counts", {
  set.seed(42)
  n_sims <- 300
  
  # (a) constant rate 2/hour for 24 hours -> expected 48 per day
  toy <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 2)
  counts <- replicate(n_sims,
                      nrow(simulate_arrivals(toy, "2022-03-01", "2022-03-02")))
  # counts are Poisson(48), so SE of the mean is sqrt(48 / n_sims)
  expect_lt(abs(mean(counts) - 48), 4 * sqrt(48 / n_sims))
  
  # (b) time-varying: 4/hr in hours 8-11, 1/hr in hours 12-23, 0 before
  #     expected total = 4*4 + 1*12 = 28; expected in hours 8-11 = 16
  hourly <- c(rep(0, 8), rep(4, 4), rep(1, 12))
  vary <- tibble(origin = "A", destination = "B", hour = 0:23, rate = hourly)
  sims <- map(seq_len(n_sims),
              ~ simulate_arrivals(vary, "2022-03-01", "2022-03-02"))
  total  <- map_int(sims, nrow)
  morning <- map_int(sims, ~ sum(hour(.x$arrival_time) %in% 8:11))
  expect_lt(abs(mean(total)   - 28), 4 * sqrt(28 / n_sims))
  expect_lt(abs(mean(morning) - 16), 4 * sqrt(16 / n_sims))
  
  # (c) a 2-day window doubles the expected count (rates repeat daily)
  two_day <- map_int(seq_len(n_sims),
                     ~ nrow(simulate_arrivals(vary, "2022-03-01", "2022-03-03")))
  expect_lt(abs(mean(two_day) - 56), 4 * sqrt(56 / n_sims))
})

test_that("simulate_arrivals rejects bad input", {
  ok <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 1)
  expect_error(simulate_arrivals(mutate(ok, rate = -1),
                                 "2022-03-01", "2022-03-02"))
  expect_error(simulate_arrivals(mutate(ok, hour = 24),
                                 "2022-03-01", "2022-03-02"))
  expect_error(simulate_arrivals(select(ok, -rate),
                                 "2022-03-01", "2022-03-02"))
  expect_error(simulate_arrivals(ok, "2022-03-02", "2022-03-01"))
})

# ================================================================
# 3. PLACEMENT EVALUATION
# ================================================================

# Start: A = 1, B = 0, C = 2 (3 bikes total)
#   1. A->B  A has 1: served.  A0 B1 C2
#   2. A->C  A has 0: UNSERVED (empty origin).  A0 B1 C2
#   3. B->B  B has 1: served, same station, no net change.  A0 B1 C2
#   4. C->A  C has 2: served.  A1 B1 C1
#   5. A->B  A has 1: served.  A0 B2 C1
#   6. B->C  B has 2: served.  A0 B1 C2
# served = 5, unserved = 1, total = 6, final inventory A0 B1 C2
requests_hand <- tibble(
  origin      = c("A", "A", "B", "C", "A", "B"),
  destination = c("B", "C", "B", "A", "B", "C"),
  arrival_time = utc("2022-03-01") + 3600 * 1:6
)
start_hand <- c(A = 1L, B = 0L, C = 2L)

test_that("evaluate_placement matches a hand trace", {
  res <- run_placement(start_hand, requests_hand)
  expect_equal(res$served, 5)
  expect_equal(res$total, 6)
  expect_equal(res$inventory, c(A = 0L, B = 1L, C = 2L))
  
  # the wrapper used by compare_placements returns the same counts
  expect_equal(evaluate_placement(start_hand, requests_hand),
               c(served = 5L, total = 6L))
})

test_that("evaluation invariants hold on the hand example", {
  res <- run_placement(start_hand, requests_hand)
  expect_true(all(res$inventory >= 0))                    # nonnegative
  expect_equal(sum(res$inventory), sum(start_hand))       # bikes conserved
  unserved <- res$total - res$served
  expect_equal(res$served + unserved, nrow(requests_hand))
})

test_that("evaluation edge cases behave", {
  # no requests: nothing changes
  none <- requests_hand[0, ]
  res <- run_placement(start_hand, none)
  expect_equal(res$served, 0)
  expect_equal(res$total, 0)
  expect_equal(res$inventory, start_hand)
  
  # every origin empty: nothing is served, inventory unchanged
  empty <- c(A = 0L, B = 0L, C = 0L)
  res <- run_placement(empty, requests_hand)
  expect_equal(res$served, 0)
  expect_equal(res$inventory, empty)
  
  # same-station trip leaves inventory unchanged but counts as served
  res <- run_placement(c(A = 1L, B = 0L),
                       tibble(origin = "A", destination = "A",
                              arrival_time = utc("2022-03-01")))
  expect_equal(res$served, 1)
  expect_equal(res$inventory, c(A = 1L, B = 0L))
  
  # a station missing from the placement is an error, not a silent NA
  expect_error(run_placement(c(A = 1L),
                             tibble(origin = "A", destination = "Z",
                                    arrival_time = utc("2022-03-01"))))
})

test_that("invariants hold on random simulated days", {
  set.seed(7)
  rates <- expand_grid(origin = c("A", "B", "C"),
                       destination = c("A", "B", "C"),
                       hour = 0:23) |>
    mutate(rate = 1)
  for (i in 1:50) {
    requests <- simulate_arrivals(rates, "2022-03-01", "2022-03-02")
    start <- setNames(as.integer(sample(0:5, 3, replace = TRUE)),
                      c("A", "B", "C"))
    res <- run_placement(start, requests)
    expect_true(all(res$inventory >= 0))
    expect_equal(sum(res$inventory), sum(start))
    expect_lte(res$served, res$total)
    expect_equal(res$total, nrow(requests))
  }
})

# ================================================================
# 4. PLACEMENTS, COMPARISON, SUMMARY
# ================================================================
test_that("allocate_proportional returns integers that sum to the fleet", {
  expect_equal(allocate_proportional(c(1, 1, 2), 4), c(1, 1, 2))
  expect_equal(sum(allocate_proportional(rep(1, 20), 293)), 293)
  expect_equal(sum(allocate_proportional(c(0.2, 5, 7.7, 0), 101)), 101)
  
  even <- allocate_proportional(rep(1, 20), 293)
  expect_lte(max(even) - min(even), 1)       # even split differs by <= 1
  
  # all-zero weights fall back to an even split
  expect_equal(sum(allocate_proportional(c(0, 0, 0), 10)), 10)
})

test_that("make_placements builds valid even and demand placements", {
  rates <- tibble(origin = c("A", "B"), destination = c("B", "A"),
                  hour = 0, rate = c(3, 1))
  p <- make_placements(rates, 4)
  expect_equal(p$station, c("A", "B"))
  expect_equal(p$even,   c(2, 2))
  expect_equal(p$demand, c(3, 1))            # 3:1 demand ratio
  
  # a station that is only ever a destination still gets a row (0 demand)
  rates2 <- tibble(origin = "A", destination = c("B", "C"),
                   hour = 0, rate = c(1, 1))
  p2 <- make_placements(rates2, 3)
  expect_equal(sort(p2$station), c("A", "B", "C"))
  expect_equal(sum(p2$even), 3)
  expect_equal(sum(p2$demand), 3)
  expect_equal(p2$demand[p2$station == "C"], 0)
})

test_that("compare_placements uses the same requests for both placements", {
  set.seed(3)
  rates <- expand_grid(origin = c("A", "B"), destination = c("A", "B"),
                       hour = 0:23) |>
    mutate(rate = 1)
  placements <- tibble(station = c("A", "B"), even = c(2L, 2L),
                       demand = c(3L, 1L))
  res <- compare_placements(rates, placements, n_days = 5)
  expect_equal(nrow(res), 5)
  expect_true(all(res$served_even   <= res$total))
  expect_true(all(res$served_demand <= res$total))
})

test_that("summarize_results matches hand-computed statistics", {
  res <- tibble(day = 1:3, total = 20,
                served_even = c(10, 12, 14),
                served_demand = c(11, 14, 17))
  out <- summarize_results(res)
  
  expect_equal(unname(out$summary$mean_served), c(12, 14))
  # SE of even: sd(10,12,14) / sqrt(3) = 2 / sqrt(3)
  expect_equal(unname(out$summary$se[1]), 2 / sqrt(3))
  # paired differences are 1, 2, 3 -> mean 2
  expect_equal(out$difference$mean_diff, 2)
  expect_lt(out$difference$ci_low, 2)
  expect_gt(out$difference$ci_high, 2)
  expect_s3_class(out$plot, "ggplot")
})