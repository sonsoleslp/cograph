# Regression tests for the state-colour specification of the transition plots.
#
# plot_transitions(), plot_alluvial() and plot_trajectories() accept
# `from_colors`/`to_colors` as a named vector keyed by state. Such a palette is
# usually shared between figures, so it may name states that the data at hand
# does not contain, and it may omit states the data does contain. Both cases
# must resolve to one colour per state: names are matched to states, surplus
# names are ignored, and uncovered states fall back to the built-in palette.
#
# The three input shapes reach three different internal builders (two-column,
# multi-step, individual tracks), so each is checked separately.

skip_on_cran()

two_col_matrix <- function() {
  matrix(
    c(5, 2, 1, 3, 4, 2, 1, 1, 6),
    nrow = 3, ncol = 3,
    dimnames = list(c("Light", "Intense", "Resource"),
                    c("Light", "Intense", "Resource"))
  )
}

multi_col_data_frame <- function() {
  data.frame(
    Baseline = c("Light", "Light", "Intense", "Resource"),
    Week4 = c("Light", "Intense", "Intense", "Light"),
    Week8 = c("Resource", "Intense", "Light", "Light"),
    stringsAsFactors = FALSE
  )
}

# The palette names two states that never appear in the data.
wide_palette <- c(
  Light = "#E69F00", Intense = "#56B4E9", Resource = "#009E73",
  Absent = "#CC79A7", AlsoAbsent = "#000000"
)

# Colour of each node, keyed by the state it is labelled with.
#
# Rectangles and labels are drawn in separate layers, so each rectangle is
# matched to the nearest state label in its own column. Multi-step plots label
# only the outer columns, so a rectangle with no label beside it is dropped
# rather than guessed at; `node_fill_tally()` below covers the inner columns.
node_colors_by_state <- function(p, states = names(wide_palette)) {
  built <- ggplot2::ggplot_build(p)

  rects <- NULL
  labels <- NULL
  for (layer in built$data) {
    if (all(c("fill", "xmin", "xmax", "ymin", "ymax") %in% names(layer))) {
      rects <- rbind(rects, layer[, c("fill", "xmin", "xmax", "ymin", "ymax")])
    }
    if (all(c("label", "x", "y") %in% names(layer))) {
      keep <- layer$label %in% states
      if (any(keep)) labels <- rbind(labels, layer[keep, c("label", "x", "y")])
    }
  }
  expect_false(is.null(rects))
  expect_false(is.null(labels))

  matched <- lapply(seq_len(nrow(rects)), function(i) {
    dx <- pmax(rects$xmin[i] - labels$x, labels$x - rects$xmax[i], 0)
    dy <- pmax(rects$ymin[i] - labels$y, labels$y - rects$ymax[i], 0)
    j <- which.min(dx + dy)
    # A label more than a node-width away belongs to another column.
    if (dx[j] > 0.1) return(NULL)
    data.frame(
      state = labels$label[j],
      column = round(rects$xmin[i], 6),
      fill = rects$fill[i],
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, matched)
  expect_false(is.null(out))
  out
}

# How many nodes carry each colour, across every column.
node_fill_tally <- function(p) {
  tally <- table(node_fills(p))
  stats::setNames(as.integer(tally), names(tally))[order(names(tally))]
}

# The same tally derived from the data instead of the plot: every column draws
# one node per distinct state observed in it.
expected_fill_tally <- function(df, palette) {
  states <- unlist(lapply(df, function(col) unique(stats::na.omit(col))))
  tally <- table(unname(palette[as.character(states)]))
  stats::setNames(as.integer(tally), names(tally))[order(names(tally))]
}

node_fills <- function(p) {
  built <- ggplot2::ggplot_build(p)
  fills <- unlist(lapply(built$data, function(layer) {
    if (all(c("fill", "xmin", "ymin") %in% names(layer))) layer$fill else NULL
  }))
  unname(fills)
}

default_palette <- cograph:::.default_transition_palette(8)


# ---------------------------------------------------------------- resolver ---

test_that("a named palette is matched by state, not by position", {
  resolved <- cograph:::.resolve_state_colors(
    c(B = "#222222", A = "#111111"), c("A", "B")
  )
  expect_identical(resolved, c(A = "#111111", B = "#222222"))
})

test_that("names outside the state alphabet are ignored", {
  resolved <- cograph:::.resolve_state_colors(wide_palette, c("Light", "Resource"))
  expect_identical(resolved, c(Light = "#E69F00", Resource = "#009E73"))
  expect_false(any(c("#CC79A7", "#000000") %in% resolved))
})

test_that("states the palette omits fall back to the default palette", {
  resolved <- cograph:::.resolve_state_colors(
    c(Intense = "#56B4E9"), c("Light", "Intense", "Resource")
  )
  expect_identical(unname(resolved[["Intense"]]), "#56B4E9")
  expect_identical(unname(resolved[c("Light", "Resource")]),
                   default_palette[c(1, 3)])
  expect_false(anyNA(resolved))
})

test_that("a palette naming none of the states resolves to the default", {
  resolved <- cograph:::.resolve_state_colors(
    c(Absent = "#CC79A7"), c("Light", "Intense")
  )
  expect_identical(unname(resolved), default_palette[1:2])
})

test_that("an unnamed vector is taken in state order", {
  resolved <- cograph:::.resolve_state_colors(
    c("#111111", "#222222"), c("A", "B")
  )
  expect_identical(resolved, c(A = "#111111", B = "#222222"))
})

test_that("a short unnamed vector is topped up instead of erroring", {
  expect_silent(
    resolved <- cograph:::.resolve_state_colors(c("#111111"), c("A", "B", "C"))
  )
  expect_identical(unname(resolved[1]), "#111111")
  expect_identical(unname(resolved[2:3]), default_palette[2:3])
})

test_that("a long unnamed vector keeps its leading entries", {
  resolved <- cograph:::.resolve_state_colors(
    c("#111111", "#222222", "#333333"), c("A", "B")
  )
  expect_identical(resolved, c(A = "#111111", B = "#222222"))
})

test_that("partially named vectors use names first, then fill in order", {
  resolved <- cograph:::.resolve_state_colors(
    c(C = "#333333", "#111111", "#222222"), c("A", "B", "C")
  )
  expect_identical(resolved, c(A = "#111111", B = "#222222", C = "#333333"))
})

test_that("a duplicated state name takes the last colour given", {
  resolved <- cograph:::.resolve_state_colors(
    c(A = "#111111", A = "#999999"), "A"
  )
  expect_identical(resolved, c(A = "#999999"))
})

test_that("NULL colours and an empty alphabet are handled", {
  expect_identical(
    cograph:::.resolve_state_colors(NULL, c("A", "B")),
    stats::setNames(default_palette[1:2], c("A", "B"))
  )
  expect_length(cograph:::.resolve_state_colors(wide_palette, character(0)), 0)
})

test_that("factor states and factor-valued palettes are coerced to character", {
  resolved <- cograph:::.resolve_state_colors(
    c(A = "#111111", B = "#222222"), factor(c("A", "B"))
  )
  expect_identical(resolved, c(A = "#111111", B = "#222222"))
  expect_type(
    cograph:::.resolve_state_colors(factor(c("#111111", "#222222")), c("A", "B")),
    "character"
  )
})


# ------------------------------------------------------- two-column plots ---

test_that("plot_alluvial() honours a named palette with surplus states", {
  colors <- node_colors_by_state(
    plot_alluvial(two_col_matrix(), from_colors = wide_palette,
                  to_colors = wide_palette)
  )
  expect_true(nrow(colors) > 0)
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})

test_that("plot_alluvial() does not drop a state the palette omits", {
  expect_silent(
    fills <- node_fills(
      plot_alluvial(two_col_matrix(),
                    from_colors = wide_palette[c("Light", "Absent")])
    )
  )
  expect_false(anyNA(fills))
  expect_true("#E69F00" %in% fills)
})

test_that("a short unnamed palette no longer errors on two-column input", {
  expect_silent(
    fills <- node_fills(plot_alluvial(two_col_matrix(),
                                      from_colors = c("#111111", "#222222")))
  )
  expect_false(anyNA(fills))
})

test_that("to_colors defaults to from_colors so both columns agree", {
  colors <- node_colors_by_state(
    plot_alluvial(two_col_matrix(), from_colors = wide_palette)
  )
  per_state <- split(colors$fill, colors$state)
  expect_true(all(vapply(per_state, function(f) length(unique(f)) == 1L, logical(1))))
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})

test_that("an explicit to_colors still overrides the left-hand palette", {
  colors <- node_colors_by_state(
    plot_alluvial(
      two_col_matrix(),
      from_colors = wide_palette,
      to_colors = c(Light = "red", Intense = "blue", Resource = "green")
    )
  )
  left <- colors[colors$column == min(colors$column), ]
  right <- colors[colors$column == max(colors$column), ]
  expect_identical(left$fill, unname(wide_palette[left$state]))
  expect_identical(right$fill,
                   unname(c(Light = "red", Intense = "blue",
                            Resource = "green")[right$state]))
})

test_that("from_colors can be supplied through to_colors alone", {
  colors <- node_colors_by_state(
    plot_alluvial(two_col_matrix(), to_colors = wide_palette)
  )
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})

test_that("default colours agree across columns listing states in any order", {
  # Columns whose states appear in a different order used to be coloured
  # positionally, giving the same state two colours.
  m <- matrix(
    c(0, 1, 4, 3, 2, 0, 5, 0, 2),
    nrow = 3, ncol = 3,
    dimnames = list(c("Light", "Intense", "Resource"),
                    c("Light", "Intense", "Resource"))
  )
  colors <- node_colors_by_state(plot_alluvial(m))
  per_state <- split(colors$fill, colors$state)
  expect_true(all(vapply(per_state, function(f) length(unique(f)) == 1L, logical(1))))
})

test_that("a two-column data frame honours the named palette", {
  df <- multi_col_data_frame()[, c("Baseline", "Week4")]
  colors <- node_colors_by_state(plot_alluvial(df, from_colors = wide_palette))
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})

test_that("from/to/count input honours the named palette", {
  df <- data.frame(
    from = c("Light", "Light", "Intense"),
    to = c("Light", "Intense", "Resource"),
    count = c(5, 2, 3),
    stringsAsFactors = FALSE
  )
  colors <- node_colors_by_state(plot_alluvial(df, from_colors = wide_palette))
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})

test_that("a palette survives threshold filtering that removes a state", {
  m <- two_col_matrix()
  m["Resource", ] <- c(0, 0, 1)
  m[, "Resource"] <- c(0, 0, 1)
  colors <- node_colors_by_state(
    plot_alluvial(m, from_colors = wide_palette, threshold = 2)
  )
  expect_false("Resource" %in% colors$state)
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})


# --------------------------------------------------------- multi-step plots ---

test_that("multi-step plots honour a named palette with surplus states", {
  df <- multi_col_data_frame()
  p <- plot_alluvial(df, from_colors = wide_palette)
  colors <- node_colors_by_state(p)
  expect_true(nrow(colors) > 0)
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
  # The inner column carries no labels, so check it by count: every column
  # draws one node per state it contains, all of them from the palette.
  expect_identical(node_fill_tally(p), expected_fill_tally(df, wide_palette))
})

test_that("multi-step plots no longer fail when the palette omits a state", {
  expect_silent(
    fills <- node_fills(
      plot_alluvial(multi_col_data_frame(),
                    from_colors = wide_palette[c("Light", "Absent")])
    )
  )
  expect_false(anyNA(fills))
  expect_true("#E69F00" %in% fills)
})

test_that("a list of matrices honours the named palette", {
  df <- multi_col_data_frame()
  matrices <- lapply(seq_len(ncol(df) - 1), function(i) {
    as.matrix(table(df[[i]], df[[i + 1]]))
  })
  colors <- node_colors_by_state(
    plot_transitions(matrices, from_colors = wide_palette)
  )
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})

test_that("multi-step colours a state the same way in every column", {
  # A data frame whose columns list the states in a different order: colouring
  # by position instead of by name would give one state several colours.
  df <- data.frame(
    T1 = c("Light", "Intense", "Resource", "Light"),
    T2 = c("Resource", "Light", "Intense", "Resource"),
    T3 = c("Intense", "Resource", "Light", "Intense"),
    stringsAsFactors = FALSE
  )
  p <- plot_alluvial(df, from_colors = wide_palette)
  expect_identical(node_fill_tally(p), expected_fill_tally(df, wide_palette))
  colors <- node_colors_by_state(p)
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
})

test_that("multi-step flow colouring uses the named palette", {
  built <- ggplot2::ggplot_build(
    plot_alluvial(multi_col_data_frame(), from_colors = wide_palette,
                  flow_color_by = "source")
  )
  flow_fills <- unlist(lapply(built$data, function(layer) {
    if (all(c("fill", "group") %in% names(layer)) &&
        !"xmin" %in% names(layer)) layer$fill else NULL
  }))
  expect_true(length(flow_fills) > 0)
  expect_false(anyNA(flow_fills))
  expect_true(all(flow_fills %in% wide_palette))
})


# ------------------------------------------------- individual-track plots ---

test_that("plot_trajectories() honours a named palette with surplus states", {
  df <- multi_col_data_frame()
  p <- plot_trajectories(df, from_colors = wide_palette)
  colors <- node_colors_by_state(p)
  expect_true(nrow(colors) > 0)
  expect_identical(colors$fill, unname(wide_palette[colors$state]))
  expect_identical(node_fill_tally(p), expected_fill_tally(df, wide_palette))
})

test_that("plot_trajectories() no longer fails when the palette omits a state", {
  expect_silent(
    fills <- node_fills(
      plot_trajectories(multi_col_data_frame(),
                        from_colors = wide_palette[c("Light", "Absent")])
    )
  )
  expect_false(anyNA(fills))
})

test_that("trajectory lines are coloured from the named palette", {
  built <- ggplot2::ggplot_build(
    plot_trajectories(multi_col_data_frame(), from_colors = wide_palette,
                      flow_color_by = "first")
  )
  line_colors <- unlist(lapply(built$data, function(layer) {
    if ("colour" %in% names(layer) && !"label" %in% names(layer)) {
      layer$colour
    } else {
      NULL
    }
  }))
  line_colors <- line_colors[!is.na(line_colors)]
  expect_true(any(line_colors %in% wide_palette))
})

test_that("trajectories with missing time points keep the named palette", {
  df <- multi_col_data_frame()
  df$Week4[2] <- NA
  expect_silent(
    fills <- node_fills(plot_trajectories(df, from_colors = wide_palette))
  )
  expect_false(anyNA(fills))
  expect_true(all(fills %in% wide_palette))
})


# ----------------------------------------------------------- tna objects ---

test_that("a packaged weight matrix accepts a partial, over-wide palette", {
  states <- rownames(regulation_net)
  palette <- c(
    stats::setNames(c("#E69F00", "#56B4E9"), states[1:2]),
    NotAState = "#000000"
  )
  p <- plot_alluvial(regulation_net, from_colors = palette)
  expect_silent(fills <- node_fills(p))
  expect_false(anyNA(fills))
  expect_false("#000000" %in% fills)

  colors <- node_colors_by_state(p, states = states)
  named <- colors$state %in% states[1:2]
  expect_true(any(named))
  expect_identical(colors$fill[named], unname(palette[colors$state[named]]))
})

test_that("a full palette colours every node of a weight matrix by state", {
  states <- rownames(regulation_net)
  palette <- stats::setNames(grDevices::rainbow(length(states)), states)
  p <- plot_alluvial(regulation_net, from_colors = palette)

  fills <- node_fills(p)
  expect_true(all(fills %in% palette))

  colors <- node_colors_by_state(p, states = states)
  expect_identical(colors$fill, unname(palette[colors$state]))
  # Both columns list these states in a different order, so a state matching
  # its colour here means the lookup is by name and not by position.
  per_state <- split(colors$fill, colors$state)
  expect_true(all(vapply(per_state, function(f) length(unique(f)) == 1L,
                         logical(1))))
})
