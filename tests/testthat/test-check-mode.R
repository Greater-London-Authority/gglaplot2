test_that("the palette checks follow the mode", {
  dark <- gla_pal(n = 3, theme = "dark")
  ramp <- gla_pal("sequential", 5, theme = "dark")
  with_gla_mode("dark", {
    expect_equal(gla_check_palette(dark), gla_check_palette(dark, theme = "dark"))
    expect_equal(gla_check_ramp(ramp), gla_check_ramp(ramp, theme = "dark"))
    # an explicit theme still wins
    expect_equal(gla_check_palette(dark, theme = "light"),
                 with_gla_mode("light", gla_check_palette(dark)))
  })
  # the dark band and the dark surface, not the light ones
  with_gla_mode("dark", {
    r <- gla_check_palette(gla_pal(n = 3))
    expect_match(r$detail[1], "0.48 to 0.67", fixed = TRUE)
    expect_match(r$detail[5], unname(gla_token("chart-surface", "dark")), fixed = TRUE)
    expect_match(gla_check_ramp(ramp)$detail[3], unname(gla_token("chart-surface", "dark")),
                 fixed = TRUE)
  })
  expect_match(gla_check_palette(gla_pal(n = 3))$detail[1], "0.43 to 0.77", fixed = TRUE)
  expect_error(gla_check_palette(dark, theme = "dim"))
})
