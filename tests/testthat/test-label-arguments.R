test_that("pounds take another prefix", {
  expect_equal(label_gla_pounds(prefix = "$")(c(5, 1234)), c("$5", "$1,234"))
  expect_equal(label_gla_pounds(prefix = "€", short = TRUE)(1.2e9), "€1.2bn")
  # the pound is still the default, and the arguments before it keep their places
  expect_equal(label_gla_pounds(0.01, 1, "p")(9.5), "£9.50p")
  dollars <- label_gla_pounds(accuracy = 1, prefix = "$")
  expect_equal(attr(dollars, "gla_refine")$at(0.1)(2.5), "$2.5")
})
