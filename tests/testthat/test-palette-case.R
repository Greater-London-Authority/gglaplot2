test_that("every palette is lower-case hex, so two readings of one colour compare equal", {
  for (mode in c("light", "dark")) {
    expect_equal(gla_pal("sequential", 5, theme = mode), gla_pal("sequential", theme = mode),
                 info = mode)
    for (n in c(2, 3, 7, 9)) {
      pal <- gla_pal("sequential", n, theme = mode)
      expect_equal(pal, tolower(pal), info = paste(mode, n))
    }
    for (type in c("categorical", "diverging", "sex", "change")) {
      pal <- unname(gla_pal(type, theme = mode))
      expect_equal(pal, tolower(pal), info = paste(mode, type))
    }
  }
})
