# PURPOSE: the plot colours declared as CSS custom properties, and tab_plot_vars(), the map that lets a
#   host rewrite a light-theme SVG so it follows the page's mode.
# ROLE: guards the single source (tx_plot_var_table()) against the colours forest_plot() and
#   reg_check_plots() really paint, and against the stylesheet drifting from the map.
# See: R/tab-css.R section "plot colours as CSS custom properties".

pv_svg_colours <- function(p) {
  skip_if_not_installed("svglite")
  f <- tempfile(fileext = ".svg")
  withr::defer(unlink(f))
  svglite::svglite(f, width = 7, height = 5)
  tryCatch(print(p), finally = grDevices::dev.off())
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  m <- regmatches(txt, gregexpr("(fill|stroke):\\s*#[0-9A-Fa-f]{6}", txt))[[1]]
  unique(toupper(sub("^.*#", "#", m)))
}

test_that("tab_plot_vars(): unique uppercase hexes, one property each, built from the table", {
  v <- tab_plot_vars()
  expect_type(v, "character")
  expect_false(anyDuplicated(names(v)) > 0)
  expect_true(all(grepl("^#[0-9A-F]{6}$", names(v))))
  expect_true(all(grepl("^--tabxplor-", v)))
  expect_true(all(c(paste0("--tabxplor-p", 1:4), paste0("--tabxplor-m", 1:4),
                    paste0("--tabxplor-o", 1:4), paste0("--tabxplor-u", 1:4),
                    paste0("--tabxplor-plot-", c("text", "grey", "grey2", "bg", "subtle", "accent",
                                                 "point"))) %in% tabxplor:::tx_plot_var_table()$name))
  # p1 is the first rung of the light text ramp
  expect_identical(unname(v[toupper(tabxplor:::default_text_colors[1])]), "--tabxplor-p1")
})

test_that("tab_plot_vars() refuses two properties that share a hex but differ in the other theme", {
  local_mocked_bindings(
    tx_plot_var_table = function() data.frame(name = c("--a", "--b"), light = c("#111111", "#111111"),
                                              dark = c("#222222", "#333333")),
    .package = "tabxplor")
  expect_error(tab_plot_vars(), "differ")
  local_mocked_bindings(
    tx_plot_var_table = function() data.frame(name = c("--a", "--b"), light = c("#111111", "#111111"),
                                              dark = c("#222222", "#222222")),
    .package = "tabxplor")
  expect_identical(tab_plot_vars(), c("#111111" = "--a"))
})

test_that("tab_css('auto') declares each property in the light and the dark block", {
  tb  <- tabxplor:::tx_plot_var_table()
  css <- tab_css(theme = "auto", style_tag = FALSE)
  lines <- strsplit(css, "\n")[[1]]
  light <- grep("^:root\\{--tabxplor", lines, value = TRUE)
  dark_media <- grep("^  :root\\{--tabxplor", lines, value = TRUE)
  dark_hook  <- grep("^body\\.quarto-dark,.*\\{--tabxplor", lines, value = TRUE)
  light_hook <- grep("^body\\.quarto-light,.*\\{--tabxplor", lines, value = TRUE)
  expect_length(light, 1L); expect_length(dark_media, 1L)
  expect_length(dark_hook, 1L); expect_length(light_hook, 1L)
  for (i in seq_len(nrow(tb))) {
    expect_true(grepl(paste0(tb$name[i], ":", tb$light[i], ";"), light, fixed = TRUE))
    expect_true(grepl(paste0(tb$name[i], ":", tb$light[i], ";"), light_hook, fixed = TRUE))
    expect_true(grepl(paste0(tb$name[i], ":", tb$dark[i], ";"), dark_media, fixed = TRUE))
    expect_true(grepl(paste0(tb$name[i], ":", tb$dark[i], ";"), dark_hook, fixed = TRUE))
  }
  # the dark values ARE the dark palette's
  expect_identical(tb$dark[tb$name == "--tabxplor-p1"], toupper(tabxplor:::default_dark_text_colors[1]))
  # only "auto" (and not the markdown flavour) declares them
  expect_false(grepl("--tabxplor-", tab_css(theme = "light"), fixed = TRUE))
  expect_false(grepl("--tabxplor-", tab_css(theme = "dark"), fixed = TRUE))
  expect_false(grepl("--tabxplor-", tab_css(theme = "auto", format = "md"), fixed = TRUE))
})

test_that("every colour forest_plot() and reg_check_plots() paint in the light theme is mapped", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("svglite")
  map <- names(tab_plot_vars("light"))
  d <- fx_reg_fmt()
  q <- function(e) suppressWarnings(suppressMessages(e))
  dd <- fx_reg_df() |>
    dplyr::mutate(married = factor(dplyr::if_else(marital == "Married", "Married", "Not married")))
  plots <- list(
    fp_diff = forest_plot(tab(d, race, party3, pct = "row", ci = "ref", color = TRUE), theme = "light"),
    fp_adj  = q(forest_plot(tab_reg(d, "married", c("race", "rincome"), family = "binomial",
                                    empirical = TRUE, color = c(TRUE, "adjustment")), theme = "light")),
    fp_reg  = q(forest_plot(tab_reg(d, "married", c("race", "rincome"), family = "binomial",
                                    empirical = TRUE), theme = "light")),
    chk     = q(reg_check_plots(tab_reg(dd, "married", c("race", "rincome"), family = "binomial"),
                                dd, theme = "light")))
  for (nm in names(plots)) {
    painted <- q(pv_svg_colours(plots[[nm]]))
    # layout colours (a white grid line, a black annotation) are documented exclusions, never a
    # tabxplor colour: only #RRGGBB literals reach here, `none` / `transparent` are not hexes.
    expect_setequal(setdiff(painted, map), character(0))
  }
})
