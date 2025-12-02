test_that("the mean works as expected", {
  ncurve <- myncurve(10,5,10)
  expect_equal(ncurve$mu, 10)
})

test_that("the standard deviation works as expected", {
  ncurve <- myncurve(10,5,10)
  expect_equal(ncurve$sigma, 5)
})

test_that("the area works as expected", {
  ncurve <- myncurve(10,5,10)
  expect_equal(ncurve$area, 0.5)
})
