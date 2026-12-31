# Make small made-up trajectories, so tests don't need importTraj() to download
make_traj <- function(n_dates = 4, n_hours = 13, lat = 50, site = "A") {
  dates <- as.POSIXct("2020-07-01", tz = "UTC") + 86400 * (seq_len(n_dates) - 1)
  tidyr::expand_grid(date = dates, hour.inc = -(seq_len(n_hours) - 1)) |>
    dplyr::mutate(
      date2 = .data$date + 3600 * .data$hour.inc,
      day = as.numeric(factor(.data$date)),
      lat = .env$lat - .data$hour.inc * 0.2 * .data$day,
      lon = .data$hour.inc * 0.3,
      height = 10 - .data$hour.inc * 5,
      nox = .data$day * 10,
      site = .env$site
    )
}
