test_that("test that FizzBuzz works correctly", {
  expect_equal(length(FizzBuzz(15)), 15)
  expect_equal(length(FizzBuzz(40)), 40)
})

test_that("test that FizzBuzz cannot handle negative inputs", {
  expect_error(FizzBuzz(-1), "n must be a positive integer")
})
test_that("test that FizzBuzz cannot handle zero inputs", {
  expect_error(FizzBuzz(0), "n cannot be zero")
})
test_that("test that FizzBuzz cannot handle infinite inputs", {
  expect_error(FizzBuzz(Inf), "n cannot be infinite")})

