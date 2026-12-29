# =============================================================================
# Tool: practice_catchment
# Description: The made-up practice catchment: two years of rain, evaporation and flow
#              with known faults, and rating data to go with them
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-11-30
# Tier: 1
# Inputs: none
# Outputs: the practice data, for new_catchment(practice = TRUE) to write
# Dependencies: reach.hydro (synthetic_catchment()), reach.utils, data.table
# =============================================================================

# The practice catchment's data: two years of hourly rain, PET and flow from
# synthetic_catchment() over a 60 km2 square (8 km by 7.5 km, on British National Grid), and
# four gauges, each catching the rain with its own error; Hill Farm's three hours late, and
# Church Green's funnel blocked from October to December 2011.
.rain_practice_data <- function(seed = 1) {
  river <- reach.hydro::synthetic_catchment(years = 2, dt = 1, seed = seed, area_km2 = 60)
  rain <- river$forcing$rain
  boundary <- data.frame(x = c(400000, 408000, 408000, 400000),
                         y = c(200000, 200000, 207500, 207500))
  gauges <- data.frame(name = c("mill_lane", "church_green", "hill_farm", "west_moor"),
                       file = c("gauge_mill_lane.csv", "gauge_church_green.csv",
                                "gauge_hill_farm.csv", "gauge_west_moor.csv"),
                       x = c(402000L, 406000L, 404000L, 398000L),
                       y = c(202000L, 202500L, 205500L, 204000L))
  caught <- reach.utils::with_seed(seed + 1, lapply(seq_len(nrow(gauges)), function(k) {
    rain * stats::rlnorm(length(rain), 0, 0.15)
  }))
  # Hill Farm's logger keeps a clock three hours late: each step's rain is stamped three hours
  # after it fell.
  caught[[3]] <- c(rep(0, 3), utils::head(caught[[3]], -3))
  # Church Green's funnel blocks for the autumn of 2011: it records nothing, though rain falls.
  time <- river$forcing$time
  blocked <- time >= as.POSIXct("2011-10-01", tz = "UTC") &
    time < as.POSIXct("2012-01-01", tz = "UTC")
  caught[[2]][blocked] <- 0
  list(time = river$forcing$time, flow = river$observed, pet = river$forcing$pet,
       catchment = rain, rain = caught, gauges = gauges, boundary = boundary)
}

# The practice catchment's rating data, at 15 minutes, from .rain_practice_data()'s hourly
# flow: the flow interpolated onto 15 minutes; the stage the rating in force gives it (Q =
# C (h - a)^n, a = 0.10 m, C = 8 and n = 1.6 to 0.8 m, n = 1.8 above with C set so the limbs
# meet); and 40 gaugings, 25 below 0.8 m and 15 from 0.8 to 1.05 m, of a true rating that
# rises to 12% above the one in force from 0.8 to 1.0 m, each with 4% error. The highest
# gauging sits below the record's highest stage, so some flow lies above the top.
.rating_practice_data <- function(site = .rain_practice_data(), seed = 2) {
  a <- 0.10
  c_low <- 8
  n_low <- 1.6
  n_high <- 1.8
  c_high <- round(c_low * (0.8 - a)^(n_low - n_high), 4)
  in_force <- function(h) {
    ifelse(h <= 0.8, c_low * pmax(h - a, 0)^n_low, c_high * pmax(h - a, 0)^n_high)
  }
  stage_of <- function(q) {
    ifelse(q <= c_low * (0.8 - a)^n_low, a + (q / c_low)^(1 / n_low),
           a + (q / c_high)^(1 / n_high))
  }
  time <- seq(min(site$time), max(site$time) + 2700, by = 900)
  hourly <- stats::approx(as.numeric(site$time), site$flow, xout = as.numeric(time), rule = 2)$y
  stage <- round(stage_of(hourly), 3)
  flow <- round(in_force(stage), 4)
  # The random numbers in one place, so the session's own are left as they were.
  random <- reach.utils::with_seed(seed, {
    h <- c(stats::runif(25, min(stage), 0.8), stats::runif(15, 0.8, 1.05))
    list(h = h, when = sort(time[sample(seq_along(time), length(h))]),
         error = stats::rnorm(length(h), 0, 0.04))
  })
  h <- random$h
  truth <- in_force(h) * (1 + 0.12 * pmin(pmax((h - 0.8) / 0.2, 0), 1))
  gaugings <- data.frame(`Station number` = "PRACTICE", `Station name` = "Practice Brook",
                         Date = format(random$when, "%d/%m/%Y", tz = "UTC"),
                         Time = format(random$when, "%H:%M:%S", tz = "UTC"),
                         Stage = round(h, 3),
                         Flow = signif(truth * exp(random$error), 4),
                         check.names = FALSE)
  ratings <- data.frame(ID = 1, FFFSLocID = "PRACTICE", FFFSLocName = "Practice Brook",
                        StartDate = "01/01/2000 00:00", EndDate = "",
                        LowerLevel = c(a, 0.8), UpperLevel = c(0.8, 999), A = a,
                        B = c(n_low, n_high), C = c(c_low, c_high))
  list(time = time, stage = stage, flow = flow, gaugings = gaugings, ratings = ratings)
}

# Writes the practice rating data into data_dir: stage.csv, flow_15min.csv, gaugings.csv and
# ratings.csv, each only if missing. Returns the paths kept as they were.
.write_rating_practice <- function(data_dir) {
  r <- .rating_practice_data()
  stamp <- format(r$time, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  kept <- character(0)
  put <- function(name, d) {
    path <- file.path(data_dir, name)
    if (file.exists(path)) kept <<- c(kept, path) else data.table::fwrite(d, path)
  }
  put("stage.csv", data.frame(time = stamp, value = format(r$stage, nsmall = 3, trim = TRUE)))
  put("flow_15min.csv", data.frame(time = stamp, value = format(r$flow, trim = TRUE)))
  put("gaugings.csv", r$gaugings)
  put("ratings.csv", r$ratings)
  kept
}
