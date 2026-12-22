# Tests for the stratum (node) labelling of the transition plots.
#
# Three behaviours are covered:
#
#  * Multi-step plots label every column. "beside" and "outside" used to label
#    the first and last columns only, leaving the middle ones blank, so a
#    `node_label_format` value never appeared there.
#  * A column title is lifted clear of labels drawn above the nodes, instead of
#    being overprinted by them.
#  * `label_wrap` folds a long stratum label onto several lines.

skip_on_cran()

wide_state_data <- function() {
  data.frame(
    Baseline = c("Deep focus", "Deep focus", "Light work", "Resource seeking",
                 "Light work", "Deep focus"),
    Week4 = c("Deep focus", "Light work", "Light work", "Deep focus",
              "Resource seeking", "Deep focus"),
    Week8 = c("Resource seeking", "Light work", "Deep focus", "Deep focus",
              "Light work", "Resource seeking"),
    stringsAsFactors = FALSE
  )
}

wide_states <- c("Deep focus", "Light work", "Resource seeking")
column_titles <- c("Baseline", "Week4", "Week8", "From", "To")

# Every label layer flattened to (label, x), titles dropped.
label_positions <- function(p, titles = column_titles) {
  built <- ggplot2::ggplot_build(p)
  out <- NULL
  for (layer in built$data) {
    if (!all(c("label", "x", "y") %in% names(layer))) next
    keep <- !as.character(layer$label) %in% titles
    if (any(keep)) {
      out <- rbind(out, data.frame(
        label = as.character(layer$label[keep]),
        x = layer$x[keep], y = layer$y[keep],
        stringsAsFactors = FALSE
      ))
    }
  }
  out
}

title_y_of <- function(p, titles = column_titles) {
  built <- ggplot2::ggplot_build(p)
  ys <- numeric(0)
  for (layer in built$data) {
    if (!all(c("label", "y") %in% names(layer))) next
    hit <- as.character(layer$label) %in% titles
    if (any(hit)) ys <- c(ys, layer$y[hit])
  }
  ys
}


# ------------------------------------------- every column gets labelled ---

test_that("multi-step plots label the middle columns too", {
  df <- wide_state_data()
  for (pos in c("beside", "outside", "above", "below", "inside")) {
    labelled <- label_positions(plot_alluvial(df, label_position = pos))
    expect_false(is.null(labelled), info = pos)
    # Three columns, so three distinct label x positions. Halo draws each
    # label several times a thousandth apart, hence rounding to 2 dp.
    expect_equal(length(unique(round(labelled$x, 2))), 3L, info = pos)
    expect_setequal(unique(labelled$label), wide_states)
  }
})

test_that("a list of matrices also labels every column", {
  df <- wide_state_data()
  matrices <- lapply(seq_len(ncol(df) - 1), function(i) {
    as.matrix(table(df[[i]], df[[i + 1]]))
  })
  labelled <- label_positions(plot_transitions(matrices),
                              titles = c("T1", "T2", "T3"))
  expect_equal(length(unique(round(labelled$x, 2))), 3L)
})

test_that("middle-column labels carry the node_label_format value", {
  df <- wide_state_data()
  labelled <- label_positions(
    plot_alluvial(df, node_label_format = "{state} ({count})",
                  value_format = "percent"))
  middle_x <- sort(unique(round(labelled$x, 2)))[2]
  middle <- labelled$label[round(labelled$x, 2) == middle_x]
  expect_true(length(middle) > 0)
  expect_true(all(grepl("\\([0-9]+%\\)$", middle)))
})

test_that("mid_label_position overrides the middle columns only", {
  df <- wide_state_data()
  beside <- label_positions(plot_alluvial(df))
  inside <- label_positions(plot_alluvial(df, mid_label_position = "inside"))

  xs_beside <- sort(unique(round(beside$x, 2)))
  xs_inside <- sort(unique(round(inside$x, 2)))
  # The outer columns are unmoved; the middle one shifts onto the node centre.
  expect_equal(xs_beside[c(1, 3)], xs_inside[c(1, 3)])
  expect_false(isTRUE(all.equal(xs_beside[2], xs_inside[2])))
})

test_that("two-column plots still label both sides", {
  m <- matrix(c(5, 2, 3, 4), 2, 2,
              dimnames = list(c("Deep focus", "Light work"),
                              c("Deep focus", "Light work")))
  labelled <- label_positions(plot_alluvial(m))
  expect_equal(length(unique(round(labelled$x, 2))), 2L)
})


# ----------------------------------------------- titles clear the labels ---

test_that("a title sits above labels drawn above the nodes", {
  df <- wide_state_data()
  for (p in list(plot_alluvial(df, label_position = "above"),
                 plot_trajectories(df, label_position = "above"))) {
    labelled <- label_positions(p)
    titles <- title_y_of(p)
    expect_true(length(titles) > 0)
    expect_gt(min(titles), max(labelled$y))
  }
})

test_that("a wrapped label pushes the title further up", {
  df <- wide_state_data()
  one_line <- title_y_of(plot_alluvial(df, label_position = "above"))
  wrapped <- title_y_of(plot_alluvial(df, label_position = "above",
                                      label_wrap = 6))
  expect_gt(min(wrapped), min(one_line))
})

test_that("the title is unmoved when nothing is drawn above the nodes", {
  df <- wide_state_data()
  m <- matrix(c(5, 2, 3, 4), 2, 2,
              dimnames = list(c("A", "B"), c("A", "B")))
  for (pos in c("beside", "outside", "below", "inside")) {
    expect_equal(min(title_y_of(plot_alluvial(df, label_position = pos))),
                 min(title_y_of(plot_alluvial(df, label_position = "beside"))),
                 info = pos)
  }
  expect_equal(
    min(title_y_of(plot_alluvial(m, label_position = "below"), c("From", "To"))),
    min(title_y_of(plot_alluvial(m, label_position = "beside"), c("From", "To")))
  )
})

test_that("the panel reaches the title it just lifted", {
  df <- wide_state_data()
  p <- plot_alluvial(df, label_position = "above", label_wrap = 6)
  built <- ggplot2::ggplot_build(p)
  y_range <- built$layout$panel_params[[1]]$y.range
  expect_gte(max(y_range), max(title_y_of(p)))
})


# ------------------------------------------------------------- wrapping ---

test_that("label_wrap folds a long label and leaves a short one alone", {
  expect_identical(cograph:::.wrap_labels("Resource seeking", 10),
                   "Resource\nseeking")
  expect_identical(cograph:::.wrap_labels("Deep focus", 20), "Deep focus")
  expect_identical(cograph:::.wrap_labels(c("Light work", "Resource seeking"), 6),
                   c("Light\nwork", "Resource\nseeking"))
})

test_that("line breaks already in a label are kept", {
  expect_identical(
    cograph:::.wrap_labels("Resource seeking\n25%", 8),
    "Resource\nseeking\n25%"
  )
})

test_that("no width, or a nonsense width, leaves labels untouched", {
  labels <- c("Resource seeking", "Deep focus")
  for (w in list(NULL, NA, 0, -5, Inf, "wide")) {
    expect_identical(cograph:::.wrap_labels(labels, w), labels,
                     info = paste(w))
  }
})

test_that("label_wrap reaches every plot type", {
  df <- wide_state_data()
  m <- matrix(c(5, 2, 3, 4), 2, 2,
              dimnames = list(c("Deep focus", "Light work"),
                              c("Deep focus", "Light work")))
  for (p in list(plot_alluvial(m, label_wrap = 6),
                 plot_transitions(m, label_wrap = 6),
                 plot_alluvial(df, label_wrap = 6),
                 plot_transitions(df, label_wrap = 6),
                 plot_trajectories(df, label_wrap = 6))) {
    labelled <- label_positions(p)
    expect_true(any(grepl("\n", labelled$label)))
    expect_false(any(grepl("Resource seeking", labelled$label)))
  }
})

test_that("wrapping applies after node_label_format, not before", {
  df <- wide_state_data()
  labelled <- label_positions(
    plot_alluvial(df, node_label_format = "{state} ({count})",
                  value_format = "percent", label_wrap = 12))
  # The share is still attached to its state, on a line of its own.
  expect_true(any(grepl("^Resource\nseeking\n\\([0-9]+%\\)$", labelled$label)))
})

test_that("wrapping does not change the number of labels drawn", {
  df <- wide_state_data()
  plain <- label_positions(plot_alluvial(df))
  wrapped <- label_positions(plot_alluvial(df, label_wrap = 6))
  expect_equal(nrow(plain), nrow(wrapped))
})
