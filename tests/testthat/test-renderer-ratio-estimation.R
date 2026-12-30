test_that("clicking an iteration updates the selected sample and estimates", {
  population <- data.frame(
    id = paste0("p", 1:6),
    x = c(10, 20, 30, 40, 50, 60),
    y = c(4, 8, 12, 24, 30, 36)
  )
  sample_ids <- data.frame(id = population$id, iteration = rep(1:2, each = 3))
  samples <- population[match(sample_ids$id, population$id), ]
  samples$iteration <- sample_ids$iteration

  estimates <- aggregate(cbind(x, y) ~ iteration, samples, mean)
  estimates$simple <- estimates$y
  estimates$ratio <- mean(population$x) * estimates$y / estimates$x
  estimates$click_id <- paste0("iteration", estimates$iteration)
  population_mean <- mean(population$y)

  population_plot <- ggplot() +
    geom_point(data = population, aes(x, y), colour = "grey65", size = 3) +
    geom_point(
      data = samples, aes(x, y, id = id), showSelected = "iteration",
      colour = "red", size = 4
    ) +
    geom_hline(yintercept = population_mean, linetype = "dashed") +
    geom_hline(
      data = estimates, aes(yintercept = simple), showSelected = "iteration",
      colour = "orange"
    ) +
    geom_hline(
      data = estimates, aes(yintercept = ratio), showSelected = "iteration",
      colour = "steelblue"
    ) +
    labs(
      title = "Population and selected sample",
      x = "Participants",
      y = "Expenses (thousand INR)"
    ) +
    theme_bw()

  iteration_plot <- ggplot(estimates, aes(iteration)) +
    geom_line(aes(y = simple), colour = "orange") +
    geom_line(aes(y = ratio), colour = "steelblue") +
    geom_point(
      aes(y = simple, id = click_id), clickSelects = "iteration",
      colour = "orange", size = 5
    ) +
    geom_vline(
      aes(xintercept = iteration), showSelected = "iteration",
      linetype = "dotted"
    ) +
    labs(title = "Comparison of estimators", x = "Iteration", y = "Estimated mean") +
    theme_bw()

  viz <- animint(
    population = population_plot,
    estimates = iteration_plot,
    first = list(iteration = 1),
    selector.types = list(iteration = "single")
  )

  selected_ids <- function(html) {
    ids <- getPropertyValue(
      html, "//g[@class='geom2_point_population']//circle[@id]", "id"
    )
    expect_length(ids, 3L)
    unname(sort(ids))
  }

  background_positions <- function(html) {
    xpath <- "//g[@class='geom1_point_population']//circle"
    cx <- as.numeric(getPropertyValue(html, xpath, "cx"))
    cy <- as.numeric(getPropertyValue(html, xpath, "cy"))
    expect_length(cx, nrow(population))
    expect_true(all(is.finite(cx), is.finite(cy)))
    order_by_x <- order(cx)
    data.frame(cx = unname(cx[order_by_x]), cy = unname(cy[order_by_x]))
  }

  expected_svg_y <- function(background, value) {
    # map data y through the fixed population points; svg y increases downward
    left <- which.min(background$cx)
    right <- which.max(background$cx)
    y_at_left <- population$y[which.min(population$x)]
    y_at_right <- population$y[which.max(population$x)]
    background$cy[left] +
      (value - y_at_left) / (y_at_right - y_at_left) *
      (background$cy[right] - background$cy[left])
  }

  line_position <- function(html, layer) {
    xpath <- paste0("//g[@class='", layer, "']//line")
    y1 <- as.numeric(getPropertyValue(html, xpath, "y1"))
    y2 <- as.numeric(getPropertyValue(html, xpath, "y2"))
    expect_length(y1, 1L)
    c(y1, y2)
  }

  expected_simple <- c(iteration1 = 8, iteration2 = 30)
  expected_ratio <- c(iteration1 = 14, iteration2 = 21)
  info <- animint2HTML(viz)
  html_before <- info$html
  background_before <- background_positions(html_before)

  # both samples have three points, so compare ids rather than counts
  expect_identical(selected_ids(html_before), c("p1", "p2", "p3"))
  expect_equal(
    line_position(html_before, "geom4_hline_population"),
    rep(expected_svg_y(background_before, expected_simple[["iteration1"]]), 2)
  )
  expect_equal(
    line_position(html_before, "geom5_hline_population"),
    rep(expected_svg_y(background_before, expected_ratio[["iteration1"]]), 2)
  )
  reference_before <- line_position(html_before, "geom3_hline_population")
  expect_equal(reference_before, rep(expected_svg_y(background_before, population_mean), 2))

  html_after <- clickHTML("iteration2")
  background_after <- background_positions(html_after)

  expect_identical(selected_ids(html_after), c("p4", "p5", "p6"))
  expect_equal(background_after, background_before)
  expect_equal(
    line_position(html_after, "geom4_hline_population"),
    rep(expected_svg_y(background_after, expected_simple[["iteration2"]]), 2)
  )
  expect_equal(
    line_position(html_after, "geom5_hline_population"),
    rep(expected_svg_y(background_after, expected_ratio[["iteration2"]]), 2)
  )
  reference_after <- line_position(html_after, "geom3_hline_population")
  expect_equal(reference_after, reference_before)
})
