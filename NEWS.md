# gglaplot2 0.4.0.9000

## New

* `gla_breaks(accuracy = )` keeps an axis's breaks to multiples of the
  smallest step its labels tell apart, so a count axis from 0 to 2 reads
  0, 1, 2.

* `gla_labs(base = )` and `gla_caption(base = )` add a `Base:` line to the
  footer, in the saved chart and in `gla_plotly()`.

* `gla_save()` draws in Inter a chart whose theme was built with no device
  open, patchworks included. A `base_family` given to the theme and
  `options(gglaplot2.font = "sans")` are left as they are.

* `label_gla_pounds(prefix = )` takes another currency.

* Tokens refreshed to `@ldn-viz/themes` 10.1.0. No token moved.

## Marks and layout

* `geom_gla_col()` and `geom_gla_bar()` size a bar by the smallest step
  between the bars on numbers, dates and times, where a bar on a date axis
  drew as a hairline. A category axis is unchanged.

* `position_gla_dodge(width = )` sets the share of the slot a group fills
  under `geom_gla_col()` and `geom_gla_bar()`.

* `geom_gla_line(lineend = )`, `geom_gla_area(outline.type = )` and
  `geom_gla_treemap(colour = )` take the value given.

* `geom_gla_endlabel()` keeps its labels in the panel: none for a series
  the panel clips, closed up when there are more than fit, spaced by their
  full height, and above their lines under `coord_flip()`.

* `gla_reference_line()` draws its labels under `coord_flip()`, puts a
  label the panel would cut off on the other side of its rule, and leaves
  a rule outside the panel unlabelled.

* `geom_gla_treemap()` leaves out a label that does not fit its tile.

* Annotation text, a treemap's labels included, follows
  `theme_gla(base_size = )`.

* `geom_gla_paired()` draws its arrows with the categories on `x` and
  under `coord_flip()`.

* A centred or right-aligned footer keeps `Source:`, `Note:` and `Base:`
  beside their text. A part of the footer given as empty or `NA` is left
  out.

* A second `geom_gla_sf()` layer no longer says "Coordinate system already
  present".

* `facet_gla_rows()` says that it sets `ncol` and `axes` itself.

* `gla_save(dpi = )` and `gla_labs(source = , caption = )` say what is
  wrong, where each stopped with "matched by multiple actual arguments".

* `element_gla_title()` and `element_gla_caption()` take the arguments of
  `ggplot2::element_text()` through `...`, under every S7 release.

## Scales and labels

* A stepped scale leaves out a break beyond its `limits`, so the bins
  drawn are the ones the legend prints.

* A stepped scale whose limits have no width draws one bin with one key,
  and a legend of one bin says `Below` or `Above` when it holds values
  beyond the limits.

* `gla_class_breaks()` and the stepped scales' `method` class values that
  are all the same as one bin.

* A stepped legend whose steps are far below one prints its ranges apart.

* `scale_colour_gla()` and `scale_fill_gla()` with `type = "sex"` or
  `"change"` read a level whatever its case, with the usual plurals and
  synonyms, and draw any other level in the context grey with a key.

* `gla_series_colours()` reads names by their words: `England excluding
  London` and `Not in London` are not London, and `Londoners` is.

* `label_gla_number(short = TRUE)` and `label_gla_pounds(short = TRUE)`
  give evenly spaced values the decimals they have, never print a value
  that is not zero as zero, and write 999,950 as `1m`.

* `gla_check_palette()` and `gla_check_ramp()` take their `theme` from
  `gla_mode()`.

* `gla_pal("sequential", n)` returns lower-case hex.

## Interactive charts

* `gla_plotly()` gives the title block, the legend, the strips, the axis
  titles and the footer each their own room, for the `height` given or
  that of the Shiny output or knitr chunk.

* The labels of `geom_gla_text()` keep their side of the point (`hjust`,
  `vjust`) and their bold or italic face.

* End labels, reference line labels and treemap labels follow the saved
  chart: spaced by their height in pixels, placed in their own panel, and
  left out where they do not fit.

* An area chart hovers at each of its points with the series' own value,
  and a hover value is rounded once, by the axis's own labels.

* A paired dot plot's connectors are arrows in the context colour, and a
  hollow marker's edge is the saved chart's width.

* The legend follows a scale's `limits` and `guide_legend(reverse = TRUE)`.

* The row strips of `facet_grid()` sit at the right of their row, an x
  axis at the top sits over the first row, and a y axis with `position =
  "right"` is drawn on the right.

* A chart on the light surface converts to a light surface under
  `gla_mode("dark")`.

* `ggla_plotly_layout()` styles every axis and strip of a faceted chart.

## gglaplot's arguments

* `theme_gla()` and `gla_pal()` keep a new argument given beside an old
  one, and `theme` wins over `gla_theme`.

* `gla_pal()` matches gglaplot for `palette_name` (`"light"`, `"dark"`,
  `"brand"`), for the number of diverging colours with `remove_margin`,
  for highlight palettes and for ramps under the dark theme.

* `StatHighlight` takes `filter_type`, `x_filt` and `y_filt` again.

* `ggla_sf()` warns when it is given a `stat` or `position` it drops.

* `ggla_donut()` draws no gridlines or axes under `theme_gla()`.

* `GeomGLASf` is the `GeomSf` of the ggplot2 installed, where it was a
  copy of the one the package was built against.

## Documentation

* The help for `geom_gla_dot()` says a dot plot of a few categories takes
  `geom_gla_marker()`, and the stepped scales' help says which bin a value
  on a break falls in.

* The Migrating, Maps, Palettes, Typography, Treemaps, Slope charts and
  Paired dots articles are corrected, and the README's figure is redrawn.

# gglaplot2 0.4.0

Map scales classed by the data. The stepped scales take a `method`, each
side of a diverging scale is classed on its own, `gla_class_breaks()`
gives the breaks alone, and the article Choosing a map scale compares the
methods and says when equal steps are still the right choice. The package
asks for S7 0.2.0 and draws on R 4.1 and 4.2. The rest is the November
review: a stepped scale draws and labels every bin as its legend prints
it, `gla_plotly()` hovers with the date, the panel and the caller's text,
and `geom_gla_sf()` takes a mapped fill.

* The stepped scales class their bins by the distribution with `method`:
  `scale_fill_gla_b(method = "jenks")` for natural breaks, or `"quantile"`,
  `"boxplot"`, `"sd"`, `"headtails"` and `"geometric"`. A diverging scale
  classes each side of the midpoint on its own, with `steps` as the count
  a side. Every method decides which areas share a bin; the breaks are
  then put in the gaps between the classes at the coarsest precision that
  moves no area, the limits widen to it and the legend prints at it, so a
  class of one area keeps its bin and the legend reads in round figures.
  `gla_class_breaks()` is the calculation on its own, with the limits,
  precision and counts per bin as attributes. The new article, Choosing a
  map scale, compares the methods on the 2016 referendum by borough and
  sets out the cautions for a map that is published again: classed breaks
  move with the data, so a series keeps equal steps with fixed limits.

* S7 0.2.0 or later is required. It is the release that lets `@` read an
  S7 object on R before 4.3, which ggplot2 4 and this package both rely
  on; ggplot2 does not ask for a version, so an older S7 installed without
  complaint and every chart then stopped in `plot_clone()` with "trying to
  get slot "scales" ... not an S4 object". The floor turns that into a
  clear message at install.

* A chart with `gla_labs()` or `theme_gla()` draws on R 4.1 and 4.2. It
  stopped with "trying to get slot "margin" from an object ... that is not
  an S4 object": the theme elements are S7 objects, and base R only
  dispatches `@` to S7 from 4.3.0, so the package now imports S7's own `@`
  on older versions, as ggplot2 does. The check matrix gains a leg on R
  4.1, the floor in DESCRIPTION, so this is held.

* `na.value` given to any of the colour scales is used. It stopped with
  "formal argument "na.value" matched by multiple actual arguments". A
  stepped or smooth scale given `breaks = NULL` draws no legend, as
  ggplot2's own scales do, where it stopped with an error.

* `scale_fill_gla_c("diverging")` with a `transform` puts its neutral at
  `midpoint`. The midpoint was read in the transformed units, so on a log
  scale with `midpoint = 1` the neutral sat on 10 and 1 was drawn red.

* `gla_class_breaks()`, and the stepped scales' `method`, leave a limit
  where the values already end at the breaks' precision. Whole numbers
  from 1 to 120 ran 0 to 121, and a diverging scale whose values started
  at the midpoint gained an empty red bin below it.

* A stepped scale with `transform = "reverse"` colours each value by its
  bin. The diverging scale, and the sequential one with `steps`, held their
  limits the wrong way round and painted every area one colour. The
  legend's ranges on a reversed scale read from their low end. `steps` on
  a log scale, where the equal steps run down to zero, stops with a message
  saying so; it painted every area as missing. A classed scale on a log
  scale ends its limits at the data rather than at zero.

* The breaks a stepped scale works out for itself are the numbers its
  legend prints. Built by arithmetic, a break printed as 0.2 could be
  0.19999999999999996, so a value of 0.2 fell in the bin above it while
  0.1 fell in the bin below, and a bin could read "0.1 to 0.2" and hold
  neither. Every value on a break now falls in the bin that ends at it.

* `steps` with `limits` wholly on one side of the midpoint cuts the limits
  into that side's count of equal bins. `limits = c(2, 10), steps = 3`
  gave bins 1.3, 3.3 and 3.3 wide, and `limits = c(9, 11)` one colour and
  no legend. The help now gives the step widths `steps` rounds to as they
  are: 1, 2, 2.5, 3, 4 or 5 times a power of ten.

* The stepped legend draws with `labels` given as text, which name the
  breaks, and with `labels = NULL`, which leaves the swatches bare; the
  first stopped with "`breaks` and `labels` have different lengths" and
  the second read " to " on every swatch. A scale of one bin, `steps = 1`,
  has its swatch, where it had no legend. A break beyond the `limits` no
  longer adds a swatch in the colour of the one beside it. A stepped scale
  with nothing but missing values draws without a legend; it stopped with
  an error, or with a method listed "-Inf to Inf".

* The stepped legend prints its ranges at the decimals their ends have
  when the scale has no `labels`. Steps of 12.5 read "0 to 12", "12 to 25",
  "25 to 38", so 37.9 sat in a bin labelled 38 to 50. Short labels,
  `label_gla_number(short = TRUE)` and `label_gla_pounds(short = TRUE)`,
  take the decimals their steps need in their own unit: "1m to 1.025m",
  where every range read "1m to 1m". A map's hover label is unchanged.

* `gla_plotly()` on a faceted chart places the end labels and the labels
  of reference lines on each panel's own axes. They were put on an axis
  numbered by the panel, which ggplotly() had not made when the panels
  share one, so plotly drew stray axes and left panels empty. The hover
  label reads each panel through its own scales: on a free category axis
  the second panel's bars hovered with the first panel's names.

* `gla_plotly()` hovers with the date or time a point is at. The value was
  rounded to four figures of its count of days or seconds, so with
  `date_labels` set 1 March 2024 read "Feb 24", and a time axis with no
  labels of its own read "1,767,225,600". A log or reversed axis hovers in
  the data's units, 160 rather than 2.20412 and 110 rather than -110.

* `gla_plotly(tooltip = "text")` shows the caller's `text` aesthetic on
  points, lines and bars as well as on maps. The house hover label was
  written over it.

* `gla_plotly()` draws a treemap's labels. They were placed only when the
  static chart drew its tiles, so the interactive one had none; they now
  sit centred or at the top left of their tile as the static chart has
  them.

* `geom_gla_line(projected_from = )` draws when the projection starts
  past the data, or on a reversed or log x axis; each stopped with
  "replacement has 1 row, data has 0". The start is read through the x
  scale, so on a reversed axis the years before it are still the solid
  part. A start between two points no longer breaks the line: both parts
  meet at it, on the line between its neighbours. The interactive chart
  splits the same way.

* A treemap whose `fill` has a missing value draws, the tiles of that
  group in the colour for missing values. It drew nothing, with a
  "Computation failed" warning.

* `geom_gla_sf()` takes a `fill` mapped in `ggplot()`, as gglaplot's
  choropleths were written, and a mapped `colour` or `linewidth`. The house
  fill, edge and width were fixed on the layer, which drew every area grey
  with no legend and no message; they are now defaults that a mapping
  replaces.

* `geom_gla_paired()` leaves out the arrow of a pair whose markers are
  too close for one, or level. Shortened at both ends, a short arrow
  crossed over and pointed the wrong way, and a level pair had a stray
  arrowhead.

* An SVG from `gla_save()` declares Inter at the medium and semibold
  weights under the family its text names. svglite writes that text as
  "Inter" at weight 500 or 600, and the faces were declared as "Inter
  Medium" and "Inter SemiBold", so a browser without Inter set it in the
  regular and bold faces.

* `gla_save()` writes an SVG without the web fonts on an svglite older
  than 2.2.0, the release that takes them, where it stopped with an error.
  DESCRIPTION declares utils and tools, which the package calls, and the
  svglite floor.

* `gla_describe()` and `gla_alt()` write true alt text for more charts:
  grouped bars drawn with `position = "dodge"` are a grouped bar chart, one
  series reads "a single series" where it read "a single serie", a log or
  reversed x axis gives its range in the data's units, a treemap and a
  paired dot plot are named as such, and a chart with no data gives no
  range where it said "between 0 and 1".

* `label_gla_number()`, `label_gla_percent()` and `label_gla_pounds()`
  pass `big.mark`, `decimal.mark` and `trim` on to scales, as their help
  says of the other arguments. Each stopped with "formal argument matched
  by multiple actual arguments".

* `gla_show_tokens()` labels each swatch in dark text on a light colour
  and white on a dark one in either mode. In dark mode the two were
  swapped and the labels could not be read.

* `ggla_plotly_layout(annotations = )` draws the annotations it is given,
  one as a list or several as a list of lists. Several were drawn as four
  blank labels, and one was drawn four times.

* `gla_plotly()` draws the third line style of `scale_linetype_gla()`,
  dotted, as dots. Mapped, it reached plotly as "12" and was drawn as 12px
  dashes.

* `gla_plotly()` names each series as the scale's `labels` do, in the
  legend and the hover label. It used the levels of the data, so
  `scale_colour_gla(labels = c("Four", "Six", "Eight"))` read 4, 6 and 8.

* `gla_plotly()` leaves the pointer to the data. A shaded range or the
  wash of a projection hovered as "trace 0", and the zero line, reference
  lines and the projection's rule gave the coordinates of their ends.

# gglaplot2 0.3.1

Interactive maps. `gla_plotly()` now names each area of a map in its hover
label, and the stepped legend, which a browser was not drawing, is back.
Checked in a browser on the 33 boroughs, the 679 wards and a layer of
5,000 areas.

* An area of a map drawn with `geom_gla_sf()` hovers with its name and its
  value anywhere inside its boundary, where it showed the raw column and
  number on the boundary line alone. The value is written by the fill
  scale's `labels`, to one more decimal than the legend, and a missing one
  reads "No data". The name is a column called `name` or ending `_name` or
  `NM`, or the column mapped as `aes(label = )`, which `geom_gla_sf()` now
  takes. A `text` aesthetic with `tooltip = "text"` still replaces the
  label.
* The legend of a stepped scale is drawn in the browser. Its entries lost
  their names when the widget printed, so the page showed no legend.
* The legend's ranges take the decimals their steps need. With
  `label_gla_percent()` and steps narrower than a whole percentage a range
  read "0% to 0%"; it now reads "0% to 0.2%". `label_gla_number()` and
  `label_gla_pounds()` at a fixed `accuracy` do the same. A label function
  from elsewhere is used as given.
* An end bin holding values beyond the scale's `limits` is labelled
  "Below -4%" or "Above 4%", where it gave a range the values were outside.
* A stepped scale with no `labels` marks its thousands: "0 to 20,000".
* `gla_plotly()` puts the legend where the theme has it, `theme_gla(legend =
  "right")` or `"bottom"`, and keeps the legend title when the theme shows
  one. It was always along the top with no title.
* The title block of an interactive chart clears the top edge by 16px. It
  sat against the edge, and a chart with no eyebrow lost the top of its
  title.
* A horizontal bar hovers with its own category and its whole length. It
  showed half its length and the first category on every bar. A falling
  bar, upright or horizontal, hovers with its sign.
* `gla_plotly()` converts a chart drawn with `coord_flip()`, which stopped
  with an error.
* The maps article shows the join of a table of figures onto
  `gla_boroughs`.
* Tokens refreshed to `@ldn-viz/themes` 10.0.2. Six colour tokens moved:
  `text-wash` now takes `text-muted` and `inverse-text-wash` takes
  `inverse-text-muted`, `interactive-off` is grey 500, and the three
  `interactive-secondary-muted` states are a step darker. No chart token
  moved, so no chart changes; the site's faint text is a shade darker.

# gglaplot2 0.3.0

The chart type now comes from the tokens. `@ldn-viz/themes` 10 retired
the chart typeset and sets chart text on the product type roles, and this
release reads those roles from the vendored release, as it already read
the colours, so a token release that moves a size moves the charts with
it. One size moved: value labels, annotations and legend entries are now
14px medium, the `label-md` role the web charts set them in.

* `gla_type_roles` is the product type set as data, one row per role with
  its size, weight, line height and letter spacing, generated by
  `data-raw/tokens.R` from `tokens.css`. `gla_type()` reads the eight
  chart roles from it, each now with a `line_height` and the product
  `role` it is set on (title `title-md`, subtitle `subtitle-sm`, axis
  titles and labels `label-md`, ticks `caption-md`, the smaller tick tier
  and the footer `caption-sm`). A refresh that drops one of those roles
  fails with its name.
* `theme_gla()` sets its text from the roles' weights and line heights,
  and lays the title group out as the chart container does: the title a
  4px step under the eyebrow, the subtitle on the title's line height and
  8px above the chart, the footer 8px below it. Labels, legend entries and
  the geom text default are set in Inter Medium. `gla_plotly()` and the
  `ggla_plotly_*()` helpers take their font weights from the same roles.

* Tokens refreshed to `@ldn-viz/themes` 10.0.1, the release built from
  the v4 Figma export. The package now ships one `tokens.css` with both
  modes in it, and `tokens.scss` beside it for the dashboards, instead of
  `light.css`, `dark.css` and `primitives.css`; `inst/tokens/` and the
  reader follow. Fifteen tokens were renamed upstream (`container` and
  its levels to `surface` and `surface-muted`, `inverse-container` to
  `inverse-canvas` and `inverse-surface`, `chart-inverse-*` and
  `geo-inverse-*` to `inverse-chart-*` and `inverse-geo-*`); `gla_token()`
  still answers to the old names and says which token it read. One value
  changed: `border-muted` is now a control's edge (grey 500) and the old
  hairline is `border-wash`. No chart token moved, so no chart changes;
  the documentation site's hairlines are on `border-wash`.

* `gla_plotly()` now converts every chart family the articles draw as the
  static chart draws it. `ggplotly()` builds each layer without the plot's
  theme, so a mark with nothing mapped took ggplot2's old defaults: the
  colours, widths and dash patterns now come from the theme. The theme's
  legend and axis settings are kept, the facet strips are set in the
  typeface at the left of their panel, a shaded range drawn to the panel
  edge is drawn there rather than dropped, the end labels and the labels on
  reference lines are placed as annotations (the end labels dodged apart as
  the geom does), a forecast line is dashed from its projected point, and
  a chart on the dark theme converts to a dark surface.
* `geom_gla_treemap()` draws the web charts' treemap: tiles squarified
  largest first from the top left with a surface-colour gap, laid out
  group by group when `fill` is mapped, labels centred or top left and
  dropped from tiles too small for them. Drawn by the package, no new
  dependency.
* `gla_plotly()` makes an interactive chart from a ggplot and puts back
  what `ggplotly()` drops: the eyebrow and title, the footer with its
  labels in bold, and a stepped scale's bins as a legend labelled with
  their ranges, so an interactive choropleth has a key.
* The chart chrome as the web charts draw it: `gla_labs(eyebrow = )` puts
  a short label above the title in the eyebrow role, and the footer sets
  its `Source:` and `Note:` labels in bold. Both are theme elements,
  `element_gla_title()` and `element_gla_caption()`, drawn by the package
  with no new dependency; an `element_text()` added over them keeps them.
  `gla_type()` gains the `eyebrow` role, 14px medium.
* `scale_*_gla_b("sequential", steps = 5)` cuts five bins of one rounded
  width from a round number at or below the data, the contract the
  diverging scale already had.
* `geom_gla_paired()` draws the paired dot plot: a marker per date for
  each category and an arrow between them in `data-context` that stops
  short of the markers. `facet_gla_rows()` is the vertically faceted
  chart, one full panel per level in a column with the axes on every
  panel. Each has an article.
* `gla_download_button()` and `gla_download()` put a save-as-SVG (or PNG)
  button in a Shiny app, writing through `gla_save()` under a name slugged
  from the chart's title. An SVG from `gla_save()` now declares Inter as a
  web font from the Fontsource CDN, so it reads in the typeface on a
  machine without it; `web_fonts = FALSE` leaves that out.
* `ggplotly()` now takes the maps: `geom_gla_sf()` kept its coordinate
  datum off, which left plotly nothing to build axes from, so every map
  failed to convert. `theme_gla_map()` now blanks the axis text and lines
  in full. The paired dot plot converts too, without its arrowheads.

# gglaplot2 0.2.0

Stepped scales and a range legend for maps, the house label functions,
dark mode in one switch, forecasts, grouped bars, and the release and
token jobs.

* The stepped scales' legend is now a swatch per bin labelled with its
  range, `-6% to -4%`, highest bin at the top, through `guide_gla_bins()`.
  The ends are always labelled, and the scale's `labels` function shapes
  both ends of each range, so `labels = label_gla_percent(scale = 1)` puts
  the sign on. `guide = "coloursteps"` brings ggplot2's bar back.
* `scale_*_gla_b("diverging", steps = 3)` fixes three bins each side of
  the midpoint, or `steps = c(2, 4)` for a different count each side. Each
  side takes its own rounded step width, and with `limits` the steps
  divide them exactly, so the count holds as the data changes where
  `breaks` would need resetting.
* Releases are tagged by the promotion: a pull request that sets a release
  version in `DESCRIPTION` and heads `NEWS.md` with it tags `main` as
  `v<version>` when it lands, makes the GitHub release from that section
  of the notes and opens the pull request that starts the next development
  version. `v0.1.0` marks the first full build. The gglaplot names stay
  for the whole 0.x series; the last 0.x release warns on every call and
  1.0 removes them.
* Labels in the house shapes: `label_gla_number()`, `label_gla_percent()`,
  `label_gla_pounds()` and `label_gla_date()`, for a scale's `labels`
  argument. A comma every three digits, `£` against the number, whole
  percentages from fractions, dates written out as `5 March 2024`, and
  `short = TRUE` to cut a thousand and up to `k`, `m` and `bn`. Thin
  wrappers over scales, which now needs 1.3.0 or later.
* The ramp scales, `scale_*_gla_c()` and `scale_*_gla_b()`, draw their
  guide vertical on the right whatever the theme's legend position. Under
  `theme_gla()` a ramp sat horizontal above the chart, in the place meant
  for series keys. `legend = "none"` still hides it and a `guide` passed to
  the scale wins.
* Diverging scales count out from zero. `scale_fill_gla_b()` and
  `scale_colour_gla_b()` are stepped scales for maps. The diverging one
  makes zero a break, gives each side as many steps as it has bins, and
  cuts both sides from one ramp, so a change running from -80 to +5 shows
  four reds and one light blue rather than a dark blue stretched over the
  rises; set `limits` to hold an outlier to the end step. The sequential
  one cuts the blue ramp into steps. The continuous
  `scale_*_gla_c("diverging")` now puts its neutral at `midpoint` (zero by
  default) instead of at the middle of the data. `gla_pal("diverging", n)`
  builds the steps from the 400 to 800 levels of the red and blue ramps,
  with `n = c(down, up)` for an uneven pair.
* One switch for dark mode: `gla_mode("dark")` sets it for the session and
  `with_gla_mode()` for a block of code. Every function that takes a
  `theme` argument now defaults to the mode, so a dark chart no longer
  needs `theme = "dark"` on the theme, the scales, the reference line and
  the range separately. An explicit `theme` still wins for that call.
* Forecasts: `geom_gla_line(projected_from = )` draws each line solid to
  the point and dashed from it, and `annotate_gla_projection()` adds the
  web charts' wash, rule and "Projected" label over the period.
* Line styles: `scale_linetype_gla()` and `gla_linetypes()`, the web
  charts' solid-then-dashed set for a second dimension colour cannot
  carry, such as a measure against its average.
* The design system's palette checks, computed in R: `gla_check_palette()`
  (lightness band, chroma floor, separation under simulated colour vision
  deficiency and under normal vision, contrast on the surface) and
  `gla_check_ramp()` for an ordered ramp. The tests hold the package's
  palettes to them with the current reports as the baseline, so a token
  release that moves a colour out of bounds fails the suite.
* Grouped bars: `geom_gla_col(position = "dodge")` and `geom_gla_bar()` now
  lay the bars out as the web charts' grouped bar charts do, through
  `position_gla_dodge()`: a wide group, close bars, a clear gap before the
  next category, and a missing bar leaving the others at the same width.
  Works with the category on `y`. The bar charts article shows both.

# gglaplot2 0.1.0

The first full build, on the visualisation team's ldn-viz-tools conventions.

* `theme_gla()` now sets its type from the design system's chart roles
  (title 20px semibold, subtitle 16, ticks 14, caption 12) and, with
  ggplot2 4, the geom defaults too: a 2px `data-primary` line, a 1px
  `chart-surface` edge on bars, `chart-label` annotation text. The y axis
  title is off by default as on the web charts; `axis_titles` turns it on.
  `theme_gla_map()` for maps; `gla_breaks()` for four gridlines.
* Inter, the design system's typeface, is bundled and registered with
  systemfonts on load, so ragg, svglite, knitr and pkgdown draw it on any
  machine. `gla_font()` says when it is used.
* The marks the web charts draw: `geom_gla_line()`, `geom_gla_dot()`,
  `geom_gla_marker()`, `geom_gla_col()`, `geom_gla_bar()`, `geom_gla_area()`,
  `geom_gla_endpoint()` and `geom_gla_endlabel()` (end-of-line labels that
  push apart when they overlap), `gla_zero_line()`, `gla_reference_line()`,
  `annotate_gla_range()`, `geom_gla_sf()`. They read their colour from the
  theme, so `theme_gla(theme = "dark")` recolours them.
* `scale_colour_gla()` defaults to `type = "auto"`: London against a
  comparator is primary against context grey, Domestic/International and
  Inner/Outer are primary against secondary, anything else the categorical
  palette in order. `gla_series_colours()` is the rule on its own.
* `gla_labs()` and `gla_caption()` carry the title, subtitle, byline,
  source and note the web chart container shows. `gla_describe()` writes
  a text alternative from the plot and `gla_alt()` sets it.
* `gla_save()` saves at the web charts' 880 by 440, doubled.
* `gla_show_pal()` and `gla_show_tokens()` draw swatches.
* Demo data from the Storybook (`gla_monthly`, `gla_yearly`) and the London
  boroughs (`gla_boroughs`).
* A pkgdown site structured like the Storybook: Foundations (tokens,
  typography, palettes) and a page per chart family, styled from the
  tokens. Built on pull requests and published from main.
* The categorical palette is the web charts' `getColorScale` order:
  primary, secondary, tertiary, then turquoise, purple, red, green and
  yellow. `gla_max_series()` is the design ceiling, three.
* Everything gglaplot exported runs here under its old name: `ggla_line()`,
  `ggla_highlight()`, `ggla_labelline()`, `ggla_axisat0()`,
  `ggla_highlightarea()`, `ggla_horizbar()`, `ggla_sf()`, `ggla_donut()`,
  `show_gla_pals()`, `left_align_labs()`, the `GeomGLA*` objects,
  `mm_to_pt`, the plotly helpers, and `theme_gla()` and `gla_pal()` with
  their old arguments. The colour lists `gla_default`, `gla_inverse` and
  `gla_colours` are generated from the tokens; the example datasets are
  the originals. Each old name says once a session what it is now; the
  Migrating from gglaplot article lists them.
* `geom_gla_text()`, annotation text in the house style, and
  `gla_reference_line(x = )` for a vertical rule.
* `plotly::ggplotly()` converts the `geom_gla_*()` marks.
* The tokens are vendored from the `@ldn-viz/themes` npm release, recorded
  in `inst/tokens/VERSION` and read by `gla_token_version()`.
  `data-raw/refresh-tokens.R` fetches a release, rebuilds everything from
  it and prints what changed; it and the tests fail with the token's name
  if a release drops or renames one the package reads.

# gglaplot2 0.0.0.9000

* First cut. The GLA design tokens as `gla_tokens` and `gla_brand`, generated
  from the visualisation team's vendored package; `gla_token()`; `gla_pal()`
  with categorical, sequential, diverging, sex and change palettes;
  `scale_colour_gla()`, `scale_fill_gla()` and their continuous variants;
  `theme_gla()` built on the `chart-*` tokens, with light and dark modes.
