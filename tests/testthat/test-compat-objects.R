test_that("GeomGLASf is ggplot2's own geom, not a copy of it", {
  expect_true(identical(GeomGLASf, ggplot2::GeomSf))
  expect_s3_class(GeomGLASf, "GeomSf")
})
