# trajCluster tests using small made-up trajectories, so no download is needed
skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")

quiet_cluster <- function(...) {
  trajCluster(..., n.cluster = 2, map = FALSE, plot = FALSE)
}
n_traj <- function(x) {
  dplyr::distinct(x$data$traj, date, site) |>
    dplyr::count(site) |>
    dplyr::pull(n)
}

traj <- make_traj()
both <- dplyr::bind_rows(traj, make_traj(n_dates = 3, lat = 55, site = "B"))

test_that("a single receptor can be clustered", {
  expect_equal(n_traj(quiet_cluster(traj)), 4)
  # enough dates for several weekend trajectories
  weeks <- make_traj(n_dates = 12)
  expect_equal(n_traj(quiet_cluster(weeks, type = "weekend")), 12)
})

test_that("several receptors give an error", {
  expect_error(quiet_cluster(both), "single receptor")
  expect_error(quiet_cluster(both, type = "weekend"), "single receptor")
  expect_error(
    quiet_cluster(both, type = "site", split.after = TRUE),
    "single receptor"
  )
})

test_that("several receptors can be clustered separately by type", {
  expect_equal(n_traj(quiet_cluster(both, type = "site")), c(4, 3))
})
