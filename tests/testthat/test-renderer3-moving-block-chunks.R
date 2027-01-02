acontext("moving block chunk equivalence")

values <- c(2, 8, 4, 10, 6, 14, 12)
step_starts <- c("1" = 1L, "2" = 3L)
window_lens <- c(3L, 5L)

block_rows <- list()
k <- 0L

for (step in names(step_starts)) {
  start <- step_starts[[step]]

  for (w in window_lens) {
    k <- k + 1L
    idx <- start:(start + w - 1L)

    block_rows[[k]] <- data.frame(
      step = step,
      len = as.character(w),
      obs_id = idx,
      value = values[idx],
      id_chunked = paste0("chunked_", idx),
      id_unchunked = paste0("unchunked_", idx),
      stringsAsFactors = FALSE
    )
  }
}

moving_df <- do.call(rbind, block_rows)

step_controls <- data.frame(
  x = c(1, 2),
  y = c(2, 2),
  step = c("1", "2"),
  label = c("step 1", "step 2"),
  control_id = c("step_1", "step_2"),
  stringsAsFactors = FALSE
)

len_controls <- data.frame(
  x = c(1, 2),
  y = c(1, 1),
  len = c("3", "5"),
  label = c("len 3", "len 5"),
  control_id = c("len_3", "len_5"),
  stringsAsFactors = FALSE
)

control_labels <- rbind(
  step_controls[, c("x", "y", "label")],
  len_controls[, c("x", "y", "label")]
)

viz <- list(
  controls = ggplot() +
    geom_point(
      aes(x = x, y = y, id = control_id),
      data = step_controls,
      clickSelects = "step",
      size = 6,
      color = "#2B6CB0"
    ) +
    geom_point(
      aes(x = x, y = y, id = control_id),
      data = len_controls,
      clickSelects = "len",
      size = 6,
      color = "#DD6B20"
    ) +
    geom_text(
      aes(x = x, y = y + 0.3, label = label),
      data = control_labels
    ) +
    coord_cartesian(
      xlim = c(0.5, 2.5),
      ylim = c(0.5, 2.6)
    ) +
    theme_bw() +
    theme_animint(width = 240, height = 220),

  blocks = ggplot() +
    geom_point(
      aes(x = obs_id, y = value, id = id_chunked),
      data = moving_df,
      showSelected = c("step", "len"),
      chunk_vars = "step",
      color = "#2B6CB0",
      size = 5
    ) +
    geom_point(
      aes(x = obs_id, y = value, id = id_unchunked),
      data = moving_df,
      showSelected = c("step", "len"),
      chunk_vars = character(),
      color = "#DD6B20",
      size = 3
    ) +
    scale_x_continuous(
      breaks = 1:7,
      limits = c(0.5, 7.5)
    ) +
    scale_y_continuous(limits = c(0, 16)) +
    theme_bw() +
    theme_animint(width = 360, height = 260),

  first = list(step = "1", len = "3"),
  selector.types = list(step = "single", len = "single")
)

info <- animint2HTML(viz)

# Wait for asynchronous chunk downloads before reading points.
wait_for_renderer_ready <- function(timeout_sec = 10, poll_sec = 0.05) {
  js_ready <- paste0(
    "(() => {",
    "  const table = document.querySelector('table[id$=\"_download_status\"]');",
    "  if (!table) return false;",
    "  const rows = table.querySelectorAll('tr');",
    "  if (rows.length <= 1) return false;",
    "  return document.querySelectorAll('text[class^=\"loading\"]').length === 0;",
    "})()"
  )

  deadline <- Sys.time() + timeout_sec

  repeat {
    if (isTRUE(runtime_evaluate(js_ready))) {
      return(getHTML())
    }

    if (Sys.time() >= deadline) {
      stop("Timed out waiting for animint renderer downloads to complete.")
    }

    Sys.sleep(poll_sec)
  }
}

click_and_wait <- function(control_id) {
  clickHTML(control_id)
  wait_for_renderer_ready()
}

info$html <- wait_for_renderer_ready()

extract_layer <- function(html, geom_name, prefix) {
  xpath <- sprintf(
    '//svg[@id="plot_blocks"]//g[@class="%s"]//circle',
    geom_name
  )

  ids <- unname(getPropertyValue(html, xpath, "id"))
  cx <- as.numeric(unname(getPropertyValue(html, xpath, "cx")))
  cy <- as.numeric(unname(getPropertyValue(html, xpath, "cy")))

  obs <- as.integer(sub(paste0("^", prefix, "_"), "", ids))
  ord <- order(obs)

  data.frame(
    obs_id = obs[ord],
    cx = cx[ord],
    cy = cy[ord]
  )
}

expect_equivalent_state <- function(html, expected_ids, g_chunk, g_unchunk) {
  chunked <- extract_layer(html, g_chunk, "chunked")
  unchunked <- extract_layer(html, g_unchunk, "unchunked")
  expected_ids <- as.integer(expected_ids)

  expect_identical(chunked$obs_id, expected_ids)
  expect_identical(unchunked$obs_id, expected_ids)

  expect_true(all(is.finite(c(chunked$cx, chunked$cy))))
  expect_true(all(is.finite(c(unchunked$cx, unchunked$cy))))

  expect_equal(chunked$cx, unchunked$cx, tolerance = 1e-6)
  expect_equal(chunked$cy, unchunked$cy, tolerance = 1e-6)

  # Check fixture ordering (SVG y increases downward).
  expect_true(all(diff(chunked$cx) > 0))
  expect_identical(order(values[chunked$obs_id]), order(-chunked$cy))

  list(chunked = chunked, unchunked = unchunked)
}

block_point_geoms <- grep(
  "point_blocks$",
  names(info$geoms),
  value = TRUE
)

g_chunk <- block_point_geoms[1]
g_unchunk <- block_point_geoms[2]

test_that("chunked and unchunked layers have different chunk metadata", {
  expect_length(block_point_geoms, 2)

  expect_identical(
    as.character(unlist(info$geoms[[g_chunk]]$chunk_order)),
    "step"
  )

  expect_length(
    unlist(info$geoms[[g_unchunk]]$chunk_order),
    0
  )

  chunk_ss <- as.character(
    unlist(info$geoms[[g_chunk]]$subset_order)
  )

  unchunk_ss <- as.character(
    unlist(info$geoms[[g_unchunk]]$subset_order)
  )

  expect_identical(chunk_ss, "showSelected2")

  expect_identical(
    sort(unchunk_ss),
    c("showSelected1", "showSelected2")
  )

  expect_identical(
    as.character(unlist(info$geoms[[g_chunk]]$aes[chunk_ss])),
    "len"
  )

  expect_identical(
    sort(as.character(unlist(info$geoms[[g_unchunk]]$aes[unchunk_ss]))),
    c("len", "step")
  )

  expect_equal(info$geoms[[g_chunk]]$total, 2)
  expect_equal(info$geoms[[g_unchunk]]$total, 1)
})

test_that("chunked and unchunked moving blocks render equivalent states", {
  state_initial <- expect_equivalent_state(info$html, 1:3, g_chunk, g_unchunk)

  html <- click_and_wait("step_2")
  expect_equivalent_state(html, 3:5, g_chunk, g_unchunk)

  html <- click_and_wait("len_5")
  state_first <- expect_equivalent_state(
    html, 3:7, g_chunk, g_unchunk
  )

  html <- click_and_wait("step_1")
  expect_equivalent_state(html, 1:5, g_chunk, g_unchunk)

  html <- click_and_wait("len_3")
  state_restored <- expect_equivalent_state(html, 1:3, g_chunk, g_unchunk)

  expect_equal(
    state_restored$chunked,
    state_initial$chunked,
    tolerance = 1e-6
  )

  expect_equal(
    state_restored$unchunked,
    state_initial$unchunked,
    tolerance = 1e-6
  )

  # Same final state via opposite selector order.
  html <- click_and_wait("len_5")
  expect_equivalent_state(html, 1:5, g_chunk, g_unchunk)

  html <- click_and_wait("step_2")
  state_second <- expect_equivalent_state(
    html, 3:7, g_chunk, g_unchunk
  )

  expect_equal(
    state_second$chunked,
    state_first$chunked,
    tolerance = 1e-6
  )

  expect_equal(
    state_second$unchunked,
    state_first$unchunked,
    tolerance = 1e-6
  )
})
