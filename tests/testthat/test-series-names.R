test_that("a comparator that names London to leave it out is not London", {
  primary <- unname(gla_token("data-primary"))
  context <- unname(gla_token("data-context"))
  for (other in c("England excluding London", "England (excl. London)", "Rest of England",
                  "UK without London", "Non-London", "Not in London", "Not London",
                  "Outside of London", "Not in Greater London", "Other than London",
                  "England except London", "Born outside the London region", "Non-Londoners",
                  "Not Londoners")) {
    s <- gla_series_colours(c("London", other))
    expect_equal(unname(s), c(primary, context), info = other)
    expect_equal(unname(gla_series_colours(c(other, "London"))), c(context, primary), info = other)
  }
  # with no London to set it against, such a level is a series like any other
  for (levels in list(c("Outside London", "England"), c("England", "Not London"),
                      c("Not in London", "England"), c("Wales", "Non-Londoners"))) {
    expect_equal(unname(gla_series_colours(levels)), unname(gla_pal(n = 2)), info = levels[1])
  }
  # what London leaves out does not take London out
  s <- gla_series_colours(c("England", "London (excl. City)"))
  expect_equal(unname(s), c(context, primary))
})

test_that("London's people, and what is London's, are London", {
  primary <- unname(gla_token("data-primary"))
  context <- unname(gla_token("data-context"))
  for (london in c("Londoners", "londoners", "Londoners' incomes", "London's economy",
                   "A Londoner", "City of London Corporation", "London boroughs")) {
    expect_equal(unname(gla_series_colours(c(london, "England residents"))), c(primary, context),
                 info = london)
    expect_equal(unname(gla_series_colours(c("Rest of England", london))), c(context, primary),
                 info = london)
  }
  # set against those who are not, in either order
  expect_equal(unname(gla_series_colours(c("Londoners", "Non-Londoners"))), c(primary, context))
  expect_equal(unname(gla_series_colours(c("Not in London", "London"))), c(context, primary))
})

test_that("London is still read inside a longer name, whatever its case", {
  primary <- unname(gla_token("data-primary"))
  context <- unname(gla_token("data-context"))
  for (london in c("london", " London ", "Greater London", "London average", "Inner London")) {
    expect_equal(unname(gla_series_colours(c("England", london))), c(context, primary),
                 info = london)
  }
  # a word that only holds the letters is not the name
  expect_equal(unname(gla_series_colours(c("Londonderry", "Belfast"))), unname(gla_pal(n = 2)))
})

test_that("London moves to the front of a longer palette whatever its case", {
  for (london in c("London", "london", " London")) {
    s <- gla_series_colours(c("England", london, "Wales"))
    expect_equal(unname(s), unname(gla_pal(n = 3))[c(2, 1, 3)], info = london)
    expect_equal(names(s), c("England", london, "Wales"), info = london)
  }
})

test_that("the named pairs are read as words", {
  # read by their letters, each of these was a pair with its second name first
  expect_equal(unname(gla_series_colours(c("Router", "Inner"))), unname(gla_pal(n = 2)))
  expect_equal(unname(gla_series_colours(c("Outer", "Dinner"))), unname(gla_pal(n = 2)))
  expect_equal(unname(gla_series_colours(c("Internationalist", "Domestic"))),
               unname(gla_pal(n = 2)))
  s <- gla_series_colours(c("outer london", "inner london"))
  expect_equal(unname(s), unname(gla_token(c("data-secondary", "data-primary"))))
  s <- gla_series_colours(c("international", "DOMESTIC"))
  expect_equal(unname(s), unname(gla_token(c("data-secondary", "data-primary"))))
})
