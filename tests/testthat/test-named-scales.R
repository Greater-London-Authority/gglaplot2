named_colours <- function(levels, type, ...) {
  d <- data.frame(x = seq_along(levels), y = 1, g = levels)
  p <- ggplot(d, aes(x, y, colour = g)) + geom_point() + scale_colour_gla(type, ...)
  b <- build(p)
  key <- get_guide_data(b, "colour")
  list(marks = tolower(b$data[[1]]$colour), key = stats::setNames(tolower(key$colour), key$.label))
}

test_that("the sex and change scales read a level name whatever its case", {
  sex <- tolower(gla_pal("sex"))
  for (levels in list(c("female", "male"), c("WOMEN", "MEN"), c(" Female", "Male "))) {
    got <- named_colours(levels, "sex")
    expect_equal(got$marks, unname(sex[c("Women", "Men")]), info = levels[1])
    # the legend names each level and gives it the colour its marks have
    expect_equal(unname(got$key[levels]), got$marks, info = levels[1])
  }
  change <- tolower(gla_pal("change"))
  got <- named_colours(c("Up", "Down"), "change")
  expect_equal(got$marks, unname(change[c("up", "down")]))
  expect_equal(unname(got$key[c("Up", "Down")]), got$marks)
  # the fill scale and the dark tokens the same way
  d <- data.frame(x = 1:2, y = 1, g = c("male", "female"))
  p <- ggplot(d, aes(x, y, fill = g)) + geom_col() + scale_fill_gla("sex", theme = "dark")
  expect_equal(tolower(build(p)$data[[1]]$fill),
               tolower(unname(gla_pal("sex", theme = "dark")[c("Men", "Women")])))
})

test_that("the sex and change scales read the plurals and synonyms the help lists", {
  sex <- tolower(gla_pal("sex"))
  for (pair in list(c("Woman", "Man"), c("Females", "Males"), c("Girls", "Boys"), c("girl", "boy"),
                    c("F", "M"), c("Female", "Men"))) {
    got <- named_colours(pair, "sex")
    expect_equal(got$marks, unname(sex[c("Women", "Men")]), info = pair[1])
    expect_equal(unname(got$key[pair]), got$marks, info = pair[1])
  }
  change <- tolower(gla_pal("change"))
  for (pair in list(c("Rise", "Fall"), c("Rises", "Falls"), c("Rising", "Falling"),
                    c("Rose", "Fell"), c("Increase", "Decrease"), c("Increases", "Decreases"),
                    c("INCREASING", "decreasing"), c("Increased", "Decreased"),
                    c("Higher", "Lower"))) {
    got <- named_colours(pair, "change")
    expect_equal(got$marks, unname(change[c("up", "down")]), info = pair[1])
    expect_equal(unname(got$key[pair]), got$marks, info = pair[1])
  }
  # every name a palette has is read, and every name read is in the help
  rd <- test_path("..", "..", "man", "scale_gla.Rd")
  rd <- if (file.exists(rd)) {
    readLines(rd)
  } else {
    as.character(tools::Rd_db("gglaplot2")[["scale_gla.Rd"]])
  }
  rd <- paste(rd, collapse = "")
  for (type in c("sex", "change")) {
    reads <- unlist(named_levels(type), use.names = FALSE)
    expect_true(all(tolower(names(gla_pal(type))) %in% reads), info = type)
    expect_equal(anyDuplicated(reads), 0L, info = type)
    for (name in reads) {
      expect_match(rd, paste0("\\code\\{", name, "\\}"), ignore.case = TRUE, info = name)
    }
  }
})

test_that("a level the sex or change palette does not read is context grey with a key", {
  context <- tolower(unname(gla_token("data-context")))
  sex <- tolower(gla_pal("sex"))
  for (other in c("Persons", "All", "Total", "Non-binary")) {
    levels <- c("Women", "Men", other)
    expect_no_warning(got <- named_colours(levels, "sex"))
    expect_equal(got$marks, c(unname(sex[c("Women", "Men")]), context), info = other)
    expect_equal(unname(got$key[levels]), got$marks, info = other)
  }
  expect_no_warning(got <- named_colours(c("up", "down", "No change"), "change"))
  expect_equal(got$marks[3], context)
  expect_equal(unname(got$key["No change"]), context)
  # more than one such level share the grey, each with its key
  got <- named_colours(c("Persons", "Unknown"), "sex")
  expect_equal(got$marks, c(context, context))
  expect_equal(unname(got$key), c(context, context))
  # the dark context under the dark mode, and on the fill scale
  d <- data.frame(x = 1:2, y = 1, g = c("Women", "Persons"))
  p <- ggplot(d, aes(x, y, fill = g)) + geom_col() + scale_fill_gla("sex", theme = "dark")
  expect_equal(tolower(build(p)$data[[1]]$fill)[2],
               tolower(unname(gla_token("data-context", "dark"))))
  # a missing value is still the scale's na.value
  got <- named_colours(c("Women", NA, "Men"), "sex", na.value = "#ff0000")
  expect_equal(got$marks[2], "#ff0000")
})

test_that("a level with no rows is treated as on any other discrete scale", {
  manual <- c(Women = "#111111", Men = "#222222", Other = "#333333")
  keys <- function(g, ...) {
    d <- data.frame(x = seq_along(g), y = 1, g = g)
    b <- build(ggplot(d, aes(x, y, colour = g)) + geom_point() + ...)
    list(marks = tolower(b$data[[1]]$colour), labels = get_guide_data(b, "colour")$.label)
  }
  sex <- unname(tolower(gla_pal("sex"))[c("Women", "Men")])
  unused <- factor(c("Women", "Men"), c("Women", "Men", "Other"))
  # an unused factor level, dropped and kept
  for (drop in c(TRUE, FALSE)) {
    ours <- keys(unused, scale_colour_gla("sex", drop = drop))
    theirs <- keys(unused, scale_colour_manual(values = manual, drop = drop))
    expect_equal(ours$labels, theirs$labels, info = drop)
    expect_equal(ours$marks, sex, info = drop)
  }
  expect_equal(keys(unused, scale_colour_gla("sex", drop = FALSE))$labels,
               c("Women", "Men", "Other"))
  # a name in `limits` the data lacks, and a level `limits` leaves out
  ours <- keys(c("Women", "Men"), scale_colour_gla("sex", limits = c("Women", "Men", "Other")))
  theirs <- keys(c("Women", "Men"),
                 scale_colour_manual(values = manual, limits = c("Women", "Men", "Other")))
  expect_equal(ours$labels, theirs$labels)
  expect_equal(ours$marks, sex)
  ours <- keys(c("Women", "Men", "Other"), scale_colour_gla("sex", limits = c("Women", "Men")))
  expect_equal(ours$labels, c("Women", "Men"))
  expect_equal(ours$marks, c(sex, tolower(unname(gla_token("data-empty")))))
  # `breaks` hides a level from the legend and leaves its marks alone
  ours <- keys(c("Women", "Men", "Other"), scale_colour_gla("sex", breaks = c("Women", "Men")))
  expect_equal(ours$labels, c("Women", "Men"))
  expect_equal(ours$marks, c(sex, tolower(unname(gla_token("data-context")))))
})
