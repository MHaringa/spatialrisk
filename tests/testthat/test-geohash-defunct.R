test_that("legacy geohash searches are exported but fail before evaluating inputs", {
  expect_error(
    spatialrisk::highest_concentration(stop("evaluated df"), amount),
    "highest_concentration.*defunct.*Geohash.*concentration_hotspot",
    class = "defunctError"
  )
  expect_error(
    spatialrisk::neighborhood_gh_search(stop("evaluated hc")),
    "neighborhood_gh_search.*defunct.*Geohash.*concentration_hotspot",
    class = "defunctError"
  )
})

test_that("plot dispatch for legacy geohash results reports defunct methods", {
  old <- structure(data.frame(), class = c("conc", "data.frame"))
  refined <- structure(data.frame(), class = c("neighborhood", "data.frame"))
  expect_error(plot(old), "plot[.]conc.*defunct.*geohash", class = "defunctError")
  expect_error(plot(refined), "plot[.]neighborhood.*defunct.*geohash",
               class = "defunctError")
})
