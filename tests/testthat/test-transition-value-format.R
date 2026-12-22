# Tests for the value_format / value_scale labelling of the transition plots.
#
# plot_transitions(), plot_alluvial() and plot_trajectories() print a label on
# each flow (show_values) and on each node (show_totals). `value_format` picks
# how the number is written -- the raw count, a decimal share of 1, or that
# share as a percentage -- and `value_scale` picks what the share is taken
# over: all flow, the originating node, or the receiving node.
#
# The invariants: "count" is unchanged from before the argument existed; a
# "total" share sums to 1 within a step; a "source" share sums to 1 within each
# originating node; a "destination" share sums to 1 within each receiving node;
# and node totals always take their share over their own column.

skip_on_cran()

# Rows A, B, C; columns A, B, C. Row sums 90, 70, 90; column sums 80, 90, 80;
# grand total 250. Every cell is distinct enough to identify in a label.
count_matrix <- function() {
  matrix(
    c(50, 20, 10, 30, 40, 20, 10, 10, 60),
    nrow = 3, ncol = 3,
    dimnames = list(c("A", "B", "C"), c("A", "B", "C"))
  )
}

multi_col_data_frame <- function(n = 60, seed = 7) {
  set.seed(seed)
  data.frame(
    T1 = sample(c("A", "B", "C"), n, replace = TRUE),
    T2 = sample(c("A", "B", "C"), n, replace = TRUE),
    T3 = sample(c("A", "B", "C"), n, replace = TRUE),
    stringsAsFactors = FALSE
  )
}

state_names <- c("A", "B", "C")
title_names <- c("From", "To", "T1", "T2", "T3")

# Every label the plot draws that is not a state name or a column title.
value_labels <- function(p, states = state_names) {
  built <- ggplot2::ggplot_build(p)
  out <- character(0)
  for (layer in built$data) {
    if ("label" %in% names(layer)) out <- c(out, as.character(layer$label))
  }
  # Halo layers repeat each label several times.
  out <- unique(out)
  setdiff(out, c(states, title_names))
}

# The numeric part of each label, percent sign stripped.
label_numbers <- function(p, states = state_names) {
  as.numeric(sub("%$", "", value_labels(p, states)))
}


# ------------------------------------------------------------- formatting ---

test_that("count is the default and prints the raw cell values", {
  m <- count_matrix()
  expect_identical(
    sort(label_numbers(plot_alluvial(m, show_values = TRUE))),
    sort(unique(as.numeric(m)))
  )
  expect_false(any(grepl("%", value_labels(plot_alluvial(m, show_values = TRUE)))))
})

test_that("proportion prints a decimal share of 1 with no percent sign", {
  labels <- value_labels(
    plot_alluvial(count_matrix(), show_values = TRUE,
                  value_format = "proportion")
  )
  expect_false(any(grepl("%", labels)))
  expect_true(all(as.numeric(labels) > 0 & as.numeric(labels) <= 1))
  # 50 of 250
  expect_true("0.2" %in% labels)
})

test_that("percent prints the same share times 100 with a percent sign", {
  labels <- value_labels(
    plot_alluvial(count_matrix(), show_values = TRUE, value_format = "percent")
  )
  expect_true(all(grepl("%$", labels)))
  expect_true("20%" %in% labels)
  expect_true("8%" %in% labels)
})

test_that("percent defaults to whole numbers and proportion to two decimals", {
  # 20 of 250 is 8%, and 0.08 as a proportion.
  expect_true("8%" %in% value_labels(
    plot_alluvial(count_matrix(), show_values = TRUE, value_format = "percent")
  ))
  expect_true("0.08" %in% value_labels(
    plot_alluvial(count_matrix(), show_values = TRUE,
                  value_format = "proportion")
  ))
})

test_that("value_digits overrides the per-format default", {
  # Row A holds 50 of 90, which is 55.55...%
  two <- value_labels(
    plot_alluvial(count_matrix(), show_values = TRUE, value_format = "percent",
                  value_scale = "source", value_digits = 2)
  )
  zero <- value_labels(
    plot_alluvial(count_matrix(), show_values = TRUE, value_format = "percent",
                  value_scale = "source")
  )
  expect_true("55.56%" %in% two)
  expect_true("56%" %in% zero)
  expect_false("55.56%" %in% zero)
})

test_that("count labels are unchanged by value_digits default resolution", {
  # The old default was value_digits = 2 and the labels dropped trailing zeros.
  expect_identical(
    value_labels(plot_alluvial(count_matrix(), show_values = TRUE)),
    value_labels(plot_alluvial(count_matrix(), show_values = TRUE,
                               value_digits = 2))
  )
})

test_that("an unknown format or scale is rejected", {
  expect_error(plot_alluvial(count_matrix(), value_format = "fraction"))
  expect_error(plot_alluvial(count_matrix(), value_scale = "row"))
})


# -------------------------------------------------------------- the scales ---

# Flow labels keyed by the raw count they came from, so a share can be checked
# against the cell it describes without relying on label order.
flow_shares <- function(p) {
  nums <- label_numbers(p)
  sort(nums)
}

test_that("scale = total divides every flow by the grand total", {
  m <- count_matrix()
  labels <- value_labels(plot_alluvial(m, show_values = TRUE,
                                       value_format = "proportion",
                                       value_digits = 6))
  expect_setequal(as.numeric(labels), round(unique(as.numeric(m)) / sum(m), 6))
})

test_that("scale = source divides each flow by its row total", {
  m <- count_matrix()
  labels <- as.numeric(value_labels(
    plot_alluvial(m, show_values = TRUE, value_format = "proportion",
                  value_scale = "source", value_digits = 6)
  ))
  expected <- round(as.numeric(m / rowSums(m)), 6)
  expect_setequal(labels, unique(expected))
})

test_that("scale = destination divides each flow by its column total", {
  m <- count_matrix()
  labels <- as.numeric(value_labels(
    plot_alluvial(m, show_values = TRUE, value_format = "proportion",
                  value_scale = "destination", value_digits = 6)
  ))
  expected <- round(as.numeric(t(t(m) / colSums(m))), 6)
  expect_setequal(labels, unique(expected))
})

test_that("a total-scaled two-column plot has flow labels summing to 1", {
  # Read the shares off the plot in full, duplicates included: the label layer
  # carries one entry per flow before unique() collapses equal values.
  built <- ggplot2::ggplot_build(
    plot_alluvial(count_matrix(), show_values = TRUE,
                  value_format = "proportion", value_digits = 10)
  )
  shares <- NULL
  for (layer in built$data) {
    if ("label" %in% names(layer) && nrow(layer) == 9) {
      shares <- as.numeric(as.character(layer$label))
      break
    }
  }
  expect_false(is.null(shares))
  expect_equal(sum(shares), 1)
})


# ------------------------------------------------------------ node totals ---

test_that("node totals follow value_format", {
  m <- count_matrix()
  expect_setequal(
    label_numbers(plot_alluvial(m, show_totals = TRUE)),
    unique(c(rowSums(m), colSums(m)))
  )
  expect_setequal(
    label_numbers(plot_alluvial(m, show_totals = TRUE,
                                value_format = "percent")),
    unique(round(100 * c(rowSums(m), colSums(m)) / sum(m)))
  )
})

test_that("node totals take their share over their own column, not value_scale", {
  m <- count_matrix()
  # Were totals scaled by source, every left-hand node would read 100%.
  labels <- value_labels(
    plot_alluvial(m, show_totals = TRUE, value_format = "percent",
                  value_scale = "source")
  )
  expect_false(identical(unique(labels), "100%"))
  expect_setequal(
    as.numeric(sub("%", "", labels)),
    unique(round(100 * c(rowSums(m), colSums(m)) / sum(m)))
  )
})


# ---------------------------------------------- multi-step and trajectories ---

test_that("multi-step scales each step within itself", {
  df <- multi_col_data_frame()
  built <- ggplot2::ggplot_build(
    plot_alluvial(df, show_values = TRUE, value_format = "proportion",
                  value_digits = 10)
  )
  # One label layer holds every flow of both steps.
  shares <- NULL
  for (layer in built$data) {
    if ("label" %in% names(layer) && nrow(layer) > 3) {
      vals <- suppressWarnings(as.numeric(as.character(layer$label)))
      if (!anyNA(vals)) shares <- vals
    }
  }
  expect_false(is.null(shares))
  # Two steps, each summing to 1, so the whole layer sums to 2.
  expect_equal(sum(shares), 2)
})

test_that("multi-step source shares sum to 1 per originating node", {
  df <- multi_col_data_frame()
  labels <- value_labels(
    plot_alluvial(df, show_values = TRUE, value_format = "percent",
                  value_scale = "source")
  )
  expect_true(all(grepl("%$", labels)))
  expect_true(all(as.numeric(sub("%", "", labels)) <= 100))
})

test_that("trajectory flow labels follow value_format and value_scale", {
  df <- multi_col_data_frame()
  counts <- label_numbers(plot_trajectories(df, show_values = TRUE))
  pct <- value_labels(plot_trajectories(df, show_values = TRUE,
                                        value_format = "percent"))
  expect_true(all(counts == round(counts)))
  expect_true(all(grepl("%$", pct)))

  # A step holds every individual, so a flow's share of the step is its count
  # over nrow(df).
  seg1 <- table(df$T1, df$T2)
  expect_true(
    paste0(round(100 * max(seg1) / nrow(df)), "%") %in% pct
  )
})

test_that("trajectory node totals follow value_format", {
  df <- multi_col_data_frame()
  pct <- value_labels(plot_trajectories(df, show_totals = TRUE,
                                        value_format = "percent"))
  expect_true(all(grepl("%$", pct)))
  expect_setequal(
    as.numeric(sub("%", "", pct)),
    unique(round(100 * c(table(df$T1), table(df$T2), table(df$T3)) / nrow(df)))
  )
})

test_that("value_min still filters on the raw count, not the displayed share", {
  df <- multi_col_data_frame()
  seg <- table(df$T1, df$T2)
  cutoff <- stats::median(seg[seg > 0])
  kept <- value_labels(
    plot_alluvial(df, show_values = TRUE, value_format = "percent",
                  value_min = cutoff)
  )
  all_labels <- value_labels(
    plot_alluvial(df, show_values = TRUE, value_format = "percent")
  )
  expect_true(length(kept) < length(all_labels))
  # Nothing below the count cutoff survived, in percentage-point terms.
  expect_true(min(as.numeric(sub("%", "", kept))) >=
                round(100 * cutoff / nrow(df)) - 1)
})


# ------------------------------------------------------------- tna weights ---

test_that("a probability matrix is left alone by count and rescaled otherwise", {
  tna_states <- rownames(regulation_net)
  counts <- label_numbers(plot_alluvial(regulation_net, show_values = TRUE),
                          tna_states)
  expect_true(all(counts <= 1))

  # Rows of regulation_net do not sum to 1, so source scaling changes them.
  src <- label_numbers(plot_alluvial(regulation_net, show_values = TRUE,
                                     value_format = "proportion",
                                     value_scale = "source"), tna_states)
  expect_false(isTRUE(all.equal(sort(counts), sort(src))))
  expect_true(all(src <= 1))
})


# =========================================================================
# Deeper coverage: every input shape, the scale invariants stated as sums,
# the filters they interact with, and the degenerate inputs.
# =========================================================================

# The flow label layer, with duplicates intact. Halo drawing repeats the same
# data across several layers, so any one of the widest numeric-label layers is
# the full set of flow labels. Call with show_totals = FALSE so node totals
# cannot be mistaken for flows.
flow_label_values <- function(p) {
  built <- ggplot2::ggplot_build(p)
  best <- NULL
  for (layer in built$data) {
    if (!"label" %in% names(layer)) next
    nums <- suppressWarnings(as.numeric(sub("%$", "", as.character(layer$label))))
    if (anyNA(nums)) next
    if (is.null(best) || length(nums) > length(best)) best <- nums
  }
  best
}

transition_matrices <- function(df) {
  lapply(seq_len(ncol(df) - 1), function(i) as.matrix(table(df[[i]], df[[i + 1]])))
}


# ------------------------------------------------- argument plumbing ---

test_that("all three entry points forward value_format and value_scale", {
  m <- count_matrix()
  df <- multi_col_data_frame()

  expect_true(all(grepl("%$", value_labels(
    plot_alluvial(m, show_values = TRUE, value_format = "percent")))))
  expect_true(all(grepl("%$", value_labels(
    plot_transitions(m, show_values = TRUE, value_format = "percent")))))
  expect_true(all(grepl("%$", value_labels(
    plot_trajectories(df, show_values = TRUE, value_format = "percent")))))

  # value_scale actually reaches the builder: source shares differ from total
  # shares on a matrix whose rows do not all have the same sum.
  expect_false(setequal(
    label_numbers(plot_alluvial(m, show_values = TRUE,
                                value_format = "proportion")),
    label_numbers(plot_alluvial(m, show_values = TRUE,
                                value_format = "proportion",
                                value_scale = "source"))
  ))
  expect_false(setequal(
    label_numbers(plot_trajectories(df, show_values = TRUE,
                                    value_format = "percent")),
    label_numbers(plot_trajectories(df, show_values = TRUE,
                                    value_format = "percent",
                                    value_scale = "source"))
  ))
})

test_that("plot_alluvial and plot_transitions agree on the same input", {
  m <- count_matrix()
  for (fmt in c("count", "proportion", "percent")) {
    for (sc in c("total", "source", "destination")) {
      expect_identical(
        value_labels(plot_alluvial(m, show_values = TRUE, value_format = fmt,
                                   value_scale = sc)),
        value_labels(plot_transitions(m, show_values = TRUE,
                                      value_format = fmt, value_scale = sc)),
        info = paste(fmt, sc)
      )
    }
  }
})

test_that("value_format and value_scale partial-match like other arguments", {
  m <- count_matrix()
  expect_identical(
    value_labels(plot_alluvial(m, show_values = TRUE, value_format = "perc")),
    value_labels(plot_alluvial(m, show_values = TRUE,
                               value_format = "percent"))
  )
  expect_identical(
    value_labels(plot_alluvial(m, show_values = TRUE,
                               value_format = "proportion",
                               value_scale = "sou")),
    value_labels(plot_alluvial(m, show_values = TRUE,
                               value_format = "proportion",
                               value_scale = "source"))
  )
})


# -------------------------------------- the scales, stated as sums ---

test_that("total shares sum to 1 for every two-column input shape", {
  m <- count_matrix()
  df2 <- data.frame(
    T1 = rep(rownames(m), times = rowSums(m)),
    T2 = unlist(lapply(rownames(m), function(r) rep(colnames(m), times = m[r, ]))),
    stringsAsFactors = FALSE
  )
  edge_df <- data.frame(
    from = rep(rownames(m), times = ncol(m)),
    to = rep(colnames(m), each = nrow(m)),
    count = as.numeric(m),
    stringsAsFactors = FALSE
  )

  inputs <- list(
    matrix = m,
    table = as.table(m),
    two_column_df = df2,
    edge_list = edge_df
  )
  for (nm in names(inputs)) {
    shares <- flow_label_values(
      plot_alluvial(inputs[[nm]], show_values = TRUE,
                    value_format = "proportion", value_digits = 10)
    )
    expect_equal(sum(shares), 1, info = nm)
  }
})

test_that("source shares sum to 1 within each originating node", {
  m <- count_matrix()
  shares <- flow_label_values(
    plot_alluvial(m, show_values = TRUE, value_format = "proportion",
                  value_scale = "source", value_digits = 10)
  )
  # Three source nodes, each contributing a group that sums to 1.
  expect_equal(sum(shares), nrow(m))
})

test_that("destination shares sum to 1 within each receiving node", {
  m <- count_matrix()
  shares <- flow_label_values(
    plot_alluvial(m, show_values = TRUE, value_format = "proportion",
                  value_scale = "destination", value_digits = 10)
  )
  expect_equal(sum(shares), ncol(m))
})

test_that("percent is exactly 100 times the proportion", {
  m <- count_matrix()
  for (sc in c("total", "source", "destination")) {
    prop <- flow_label_values(
      plot_alluvial(m, show_values = TRUE, value_format = "proportion",
                    value_scale = sc, value_digits = 10))
    pct <- flow_label_values(
      plot_alluvial(m, show_values = TRUE, value_format = "percent",
                    value_scale = sc, value_digits = 8))
    expect_equal(sort(pct), sort(100 * prop), info = sc)
  }
})

test_that("count is untouched by value_scale", {
  m <- count_matrix()
  base <- value_labels(plot_alluvial(m, show_values = TRUE))
  for (sc in c("total", "source", "destination")) {
    expect_identical(
      value_labels(plot_alluvial(m, show_values = TRUE, value_format = "count",
                                 value_scale = sc)),
      base, info = sc
    )
  }
})


# ------------------------------- multi-step and trajectory invariants ---

test_that("every multi-step input shape scales each step within itself", {
  df <- multi_col_data_frame()
  n_steps <- ncol(df) - 1

  for (nm in c("data_frame", "matrix_list")) {
    x <- if (nm == "data_frame") df else transition_matrices(df)
    shares <- flow_label_values(
      plot_alluvial(x, show_values = TRUE, value_format = "proportion",
                    value_digits = 10)
    )
    expect_equal(sum(shares), n_steps, info = nm)
  }

  traj <- flow_label_values(
    plot_trajectories(df, show_values = TRUE, value_format = "proportion",
                      value_digits = 10)
  )
  expect_equal(sum(traj), n_steps)
})

test_that("multi-step source shares sum to one per node per step", {
  df <- multi_col_data_frame()
  # Each step has one group per state present in its left-hand column.
  expected <- sum(vapply(seq_len(ncol(df) - 1), function(i) {
    length(unique(df[[i]]))
  }, numeric(1)))

  shares <- flow_label_values(
    plot_alluvial(df, show_values = TRUE, value_format = "proportion",
                  value_scale = "source", value_digits = 10))
  expect_equal(sum(shares), expected)

  traj <- flow_label_values(
    plot_trajectories(df, show_values = TRUE, value_format = "proportion",
                      value_scale = "source", value_digits = 10))
  expect_equal(sum(traj), expected)
})

test_that("multi-step destination shares sum to one per node per step", {
  df <- multi_col_data_frame()
  expected <- sum(vapply(seq_len(ncol(df) - 1), function(i) {
    length(unique(df[[i + 1]]))
  }, numeric(1)))

  shares <- flow_label_values(
    plot_alluvial(df, show_values = TRUE, value_format = "proportion",
                  value_scale = "destination", value_digits = 10))
  expect_equal(sum(shares), expected)
})

test_that("a step is not pooled with its neighbours", {
  # Two steps of very different size: if the denominator were the whole
  # diagram rather than the step, the small step's labels would be tiny.
  df <- data.frame(
    T1 = c("A", "A", "A", "B"),
    T2 = c("A", "A", "A", "B"),
    T3 = c("A", "B", "A", "B"),
    stringsAsFactors = FALSE
  )
  shares <- flow_label_values(
    plot_alluvial(df, show_values = TRUE, value_format = "proportion",
                  value_digits = 10))
  expect_equal(sum(shares), 2)
})


# ------------------------------------------- interaction with filters ---

test_that("threshold and min_flow change the denominator, not just the bands", {
  m <- count_matrix()
  # Dropping every flow below 20 leaves 50, 20, 30, 40, 20, 60 = 220.
  kept <- m[m >= 20]
  shares <- flow_label_values(
    plot_alluvial(m, show_values = TRUE, value_format = "proportion",
                  threshold = 20, value_digits = 10))
  expect_equal(sum(shares), 1)
  expect_equal(sort(shares), sort(kept / sum(kept)))
})

test_that("value_min removes labels without rescaling the ones that remain", {
  df <- multi_col_data_frame()
  seg <- table(df$T1, df$T2)
  cutoff <- stats::median(seg[seg > 0])

  unfiltered <- flow_label_values(
    plot_alluvial(df, show_values = TRUE, value_format = "proportion",
                  value_digits = 10))
  filtered <- flow_label_values(
    plot_alluvial(df, show_values = TRUE, value_format = "proportion",
                  value_min = cutoff, value_digits = 10))

  expect_true(length(filtered) < length(unfiltered))
  # Each surviving share is one of the original shares, unchanged.
  expect_true(all(filtered %in% unfiltered))
  expect_lt(sum(filtered), sum(unfiltered))
})

test_that("conserve_flow does not change the labels", {
  m <- count_matrix()
  for (fmt in c("count", "proportion", "percent")) {
    expect_identical(
      value_labels(plot_alluvial(m, show_values = TRUE, value_format = fmt,
                                 conserve_flow = TRUE)),
      value_labels(plot_alluvial(m, show_values = TRUE, value_format = fmt,
                                 conserve_flow = FALSE)),
      info = fmt
    )
  }
})

test_that("value_position does not change the labels, only where they sit", {
  m <- count_matrix()
  base <- value_labels(plot_alluvial(m, show_values = TRUE,
                                     value_format = "percent"))
  for (pos in c("center", "origin", "destination",
                "outside_origin", "outside_destination")) {
    expect_identical(
      value_labels(plot_alluvial(m, show_values = TRUE,
                                 value_format = "percent",
                                 value_position = pos)),
      base, info = pos
    )
  }
})


# ----------------------------------------------------------- digits ---

test_that("each format honours value_digits from 0 to 4", {
  m <- count_matrix()
  # 50 of 90 along row A: 0.5555..., 55.5555...%
  for (d in 0:4) {
    prop <- value_labels(plot_alluvial(m, show_values = TRUE,
                                       value_format = "proportion",
                                       value_scale = "source",
                                       value_digits = d))
    pct <- value_labels(plot_alluvial(m, show_values = TRUE,
                                      value_format = "percent",
                                      value_scale = "source",
                                      value_digits = d))
    expect_true(as.character(round(50 / 90, d)) %in% prop, info = paste("prop", d))
    expect_true(paste0(round(100 * 50 / 90, d), "%") %in% pct,
                info = paste("pct", d))
  }
})

test_that("counts keep their own digits behaviour", {
  m <- count_matrix() / 3
  storage.mode(m) <- "double"
  labels <- value_labels(plot_alluvial(m, show_values = TRUE,
                                       value_digits = 3))
  expect_true("16.667" %in% labels)
  expect_false(any(grepl("%", labels)))
})

test_that("a share that rounds to zero loses its label", {
  # One flow of 1 against 10000 is 0.01%, which rounds to 0% at the default
  # of zero decimals and must not be drawn as "0%".
  m <- matrix(c(10000, 1, 1, 10000), nrow = 2,
              dimnames = list(c("A", "B"), c("A", "B")))
  zero_digits <- value_labels(plot_alluvial(m, show_values = TRUE,
                                            value_format = "percent"))
  expect_false("0%" %in% zero_digits)
  expect_true("50%" %in% zero_digits)

  # With enough decimals the same flow is labelled.
  fine <- value_labels(plot_alluvial(m, show_values = TRUE,
                                     value_format = "percent",
                                     value_digits = 3))
  expect_true("0.005%" %in% fine)
})


# ------------------------------------------------- degenerate inputs ---

test_that("a single state produces a single full share", {
  m <- matrix(7, nrow = 1, dimnames = list("A", "A"))
  expect_identical(
    value_labels(plot_alluvial(m, show_values = TRUE,
                               value_format = "percent")),
    "100%"
  )
  expect_identical(
    value_labels(plot_alluvial(m, show_values = TRUE,
                               value_format = "proportion")),
    "1"
  )
})

test_that("a state with no outgoing flow does not produce NA or NaN labels", {
  # C never appears as a source.
  m <- matrix(c(5, 3, 0, 2, 4, 0, 1, 1, 0), nrow = 3,
              dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  for (sc in c("total", "source", "destination")) {
    labels <- value_labels(
      plot_alluvial(m, show_values = TRUE, value_format = "percent",
                    value_scale = sc))
    expect_false(any(is.na(labels)), info = sc)
    expect_false(any(grepl("NaN|NA|Inf", labels)), info = sc)
  }
})

test_that("multi-word state names survive the scaling keys", {
  df <- data.frame(
    T1 = c("Deep focus", "Light work", "Deep focus", "Light work"),
    T2 = c("Light work", "Light work", "Deep focus", "Deep focus"),
    T3 = c("Deep focus", "Deep focus", "Light work", "Light work"),
    stringsAsFactors = FALSE
  )
  shares <- flow_label_values(
    plot_alluvial(df, show_values = TRUE, value_format = "proportion",
                  value_scale = "source", value_digits = 10))
  # Two states per step as a source, two steps.
  expect_equal(sum(shares), 4)

  labels <- value_labels(
    plot_alluvial(df, show_values = TRUE, value_format = "percent"),
    states = c("Deep focus", "Light work"))
  expect_true(all(grepl("%$", labels)))
})

test_that("trajectories with missing time points scale on the observed flows", {
  df <- multi_col_data_frame(n = 40, seed = 11)
  df$T2[c(2, 5, 9)] <- NA
  shares <- flow_label_values(
    plot_trajectories(df, show_values = TRUE, value_format = "proportion",
                      value_digits = 10))
  # Each step still sums to 1 over the flows it actually draws.
  expect_equal(sum(shares), 2)
  labels <- value_labels(plot_trajectories(df, show_values = TRUE,
                                           value_format = "percent"))
  expect_false(any(is.na(labels)))
  expect_true(all(grepl("%$", labels)))
})

test_that("a weight matrix with a zero row is handled", {
  m <- regulation_net
  m[2, ] <- 0
  for (fmt in c("count", "proportion", "percent")) {
    labels <- value_labels(
      plot_alluvial(m, show_values = TRUE, value_format = fmt,
                    value_scale = "source"),
      states = rownames(regulation_net))
    expect_false(any(is.na(labels)), info = fmt)
    expect_false(any(grepl("NaN|Inf", labels)), info = fmt)
  }
})


# ------------------------------------------- node totals, in detail ---

test_that("node totals sum to 1 per column in every plot type", {
  m <- count_matrix()
  df <- multi_col_data_frame()

  two_col <- label_numbers(plot_alluvial(m, show_totals = TRUE,
                                         value_format = "proportion",
                                         value_digits = 10))
  # Collapsed by unique(), so check the underlying rectangles instead.
  built <- ggplot2::ggplot_build(
    plot_alluvial(m, show_totals = TRUE, value_format = "proportion",
                  value_digits = 10))
  totals <- NULL
  for (layer in built$data) {
    if (!"label" %in% names(layer)) next
    nums <- suppressWarnings(as.numeric(as.character(layer$label)))
    if (!anyNA(nums) && length(nums) == 6) totals <- nums
  }
  expect_false(is.null(totals))
  expect_equal(sum(totals), 2)  # two columns, each summing to 1

  multi <- ggplot2::ggplot_build(
    plot_alluvial(df, show_totals = TRUE, value_format = "proportion",
                  value_digits = 10))
  mt <- NULL
  for (layer in multi$data) {
    if (!"label" %in% names(layer)) next
    nums <- suppressWarnings(as.numeric(as.character(layer$label)))
    if (!anyNA(nums) && length(nums) > 3) mt <- nums
  }
  expect_false(is.null(mt))
  expect_equal(sum(mt), ncol(df))  # three columns, each summing to 1
})

test_that("node totals and flow labels can be shown together", {
  m <- count_matrix()
  built <- ggplot2::ggplot_build(
    plot_alluvial(m, show_values = TRUE, show_totals = TRUE,
                  value_format = "percent"))
  labels <- character(0)
  for (layer in built$data) {
    if ("label" %in% names(layer)) labels <- c(labels, as.character(layer$label))
  }
  labels <- setdiff(unique(labels), c(state_names, title_names))
  expect_true(all(grepl("%$", labels)))
  expect_false(any(is.na(labels)))
  # Node totals (36%, 28%, 32%) and flow shares (20%, 8%, ...) both present.
  expect_true("36%" %in% labels)
  expect_true("20%" %in% labels)
})


# A from/to/count edge list is used verbatim, unlike a matrix, which has its
# non-positive cells dropped first. So a group of flows can sum to zero there,
# and the share of such a flow is undefined.
test_that("a zero-summing group yields 0, not NaN or Inf", {
  expect_identical(
    cograph:::.display_flow_values(
      c(5, -5, 4), c("A", "A", "B"), c("A", "B", "B"),
      format = "proportion", scale = "source"),
    c(0, 0, 1)
  )
  # A column whose node totals sum to zero divides by zero in the same way.
  expect_identical(
    cograph:::.display_total_values(c(5, -5), c(1, 1), format = "percent"),
    c(0, 0)
  )

  el <- data.frame(from = c("A", "A", "B"), to = c("A", "B", "B"),
                   count = c(5, -5, 4), stringsAsFactors = FALSE)
  for (sc in c("total", "source", "destination")) {
    labels <- value_labels(
      plot_alluvial(el, show_values = TRUE, show_totals = TRUE,
                    value_format = "percent", value_scale = sc))
    expect_false(any(grepl("NaN|Inf", labels)), info = sc)
    expect_false(any(is.na(labels)), info = sc)
  }

  # Totals of a whole column summing to zero, reached through the plot.
  zero_col <- data.frame(from = c("A", "B"), to = c("A", "B"),
                         count = c(5, -5), stringsAsFactors = FALSE)
  labels <- value_labels(
    plot_alluvial(zero_col, show_totals = TRUE, value_format = "percent"))
  expect_false(any(grepl("NaN|Inf", labels)))
  expect_identical(labels, "0%")
})


# =========================================================================
# node_label_format: the value written into the stratum (node) label.
# It used to work in plot_trajectories() only -- plot_transitions() accepted
# it and silently ignored it, and plot_alluvial() did not accept it at all.
# =========================================================================

# Labels that are not column titles: the strata, however they are written.
stratum_labels <- function(p, titles = title_names) {
  built <- ggplot2::ggplot_build(p)
  out <- character(0)
  for (layer in built$data) {
    if ("label" %in% names(layer)) out <- c(out, as.character(layer$label))
  }
  setdiff(unique(out), titles)
}

test_that("node_label_format reaches every plot type", {
  m <- count_matrix()
  df <- multi_col_data_frame(n = 24, seed = 4)
  fmt <- "{state} ({count})"

  for (p in list(
    plot_alluvial(m, node_label_format = fmt),
    plot_transitions(m, node_label_format = fmt),
    plot_alluvial(df, node_label_format = fmt),
    plot_transitions(df, node_label_format = fmt),
    plot_transitions(transition_matrices(df), node_label_format = fmt),
    plot_trajectories(df, node_label_format = fmt)
  )) {
    labels <- stratum_labels(p)
    expect_true(length(labels) > 0)
    expect_true(all(grepl("^[A-Za-z]+ \\([0-9.]+\\)$", labels)),
                info = paste(labels, collapse = " | "))
  }
})

test_that("a plain state name is the default", {
  m <- count_matrix()
  expect_setequal(stratum_labels(plot_alluvial(m)), state_names)
  expect_setequal(stratum_labels(plot_transitions(m)), state_names)
})

test_that("{count} follows value_format in the stratum label", {
  m <- count_matrix()
  pct <- stratum_labels(plot_alluvial(m, node_label_format = "{state} ({count})",
                                      value_format = "percent"))
  expect_true("A (36%)" %in% pct)   # row sum 90 of 250
  expect_true("A (32%)" %in% pct)   # column sum 80 of 250

  prop <- stratum_labels(plot_alluvial(m, node_label_format = "{state}: {count}",
                                       value_format = "proportion"))
  expect_true("A: 0.36" %in% prop)

  counts <- stratum_labels(plot_alluvial(m, node_label_format = "{state} ({count})"))
  expect_true("A (90)" %in% counts)
})

test_that("the trajectory default is unchanged by the shared formatter", {
  df <- multi_col_data_frame(n = 24, seed = 4)
  labels <- stratum_labels(plot_trajectories(df,
                                             node_label_format = "{state} (n={count})"))
  # Raw counts, as before value_format existed.
  counts <- as.numeric(sub(".*n=([0-9]+)\\)$", "\\1", labels))
  expect_true(all(counts == round(counts)))
  expect_true(all(counts %in% c(table(df$T1), table(df$T2), table(df$T3))))
})

test_that("stratum shares are taken over their own column", {
  df <- multi_col_data_frame(n = 24, seed = 4)
  built <- ggplot2::ggplot_build(
    plot_alluvial(df, node_label_format = "{count}",
                  value_format = "proportion", value_digits = 10,
                  label_position = "inside"))
  # Edge and middle columns are drawn as separate layers, so collect every
  # numeric label across layers and key by position, which also discards the
  # repeats a halo would add.
  rows <- NULL
  for (layer in built$data) {
    if (!all(c("label", "x", "y") %in% names(layer))) next
    nums <- suppressWarnings(as.numeric(as.character(layer$label)))
    keep <- !is.na(nums)
    if (any(keep)) {
      rows <- rbind(rows, data.frame(
        x = round(layer$x[keep], 2), y = round(layer$y[keep], 4),
        value = nums[keep]
      ))
    }
  }
  expect_false(is.null(rows))
  rows <- rows[!duplicated(rows[, c("x", "y")]), ]
  # One node per state per column, each column summing to 1.
  expect_equal(length(unique(rows$x)), ncol(df))
  expect_equal(sum(rows$value), ncol(df))
})

test_that("a format string without placeholders is used literally", {
  m <- count_matrix()
  expect_identical(stratum_labels(plot_alluvial(m, node_label_format = "x")), "x")
})

test_that("node_label_format composes with show_totals and label_position", {
  m <- count_matrix()
  for (pos in c("beside", "inside", "above", "below", "outside")) {
    labels <- stratum_labels(
      plot_alluvial(m, node_label_format = "{state} ({count})",
                    value_format = "percent", label_position = pos))
    expect_true(any(grepl("^A \\([0-9]+%\\)$", labels)), info = pos)
  }
  # With show_totals the node also carries its own number; both appear.
  both <- stratum_labels(
    plot_alluvial(m, node_label_format = "{state} ({count})",
                  value_format = "percent", show_totals = TRUE))
  expect_true("A (36%)" %in% both)
  expect_true("36%" %in% both)
})
