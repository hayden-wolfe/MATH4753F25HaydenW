test_that("the ntickets function works", {
  ntickets <- ntickets(N=200, gamma=0.02, p=0.95)

  expect_equal(ntickets$nd, 205)

  expect_equal(ntickets$nc, 204.318)
})
