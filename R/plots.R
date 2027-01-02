# Interactive theme-free Vega-Lite v6 plots for `jaspDescriptivesNg` via `jaspGraphsNg`.
# Delegates all standard chart families onto canonical `jaspGraphsNg` builders for 1:1
# Vega-Lite v6 parity with Python `jasp-descriptives` (`jasp_graphs`).

.bin_breaks_jasp <- function(x, bw_type = "sturges", manual_bins = 30L) {
  x <- x[is.finite(x)]
  if (length(x) < 2L || all(x == x[1L])) return(NULL)
  jaspGraphsNg::jg_histogram_bin_edges(
    x,
    bin_width_type = bw_type,
    manual_bins = manual_bins,
    use_pretty = TRUE
  )$edges
}

.plot_distribution <- function(raw_vec, label, is_numeric_var,
                               levels_order = NULL,
                               show_density = FALSE, show_rug = FALSE,
                               bw_type = "sturges", manual_bins = 30L) {
  if (!isTRUE(is_numeric_var)) {
    vals <- as.character(raw_vec[!is.na(raw_vec) & nzchar(as.character(raw_vec))])
    if (length(vals) == 0L) return(NULL)
    ord_lvls <- .ordered_levels_for_col(raw_vec, levels_order = levels_order, observed_only = TRUE, sort_extra = TRUE)
    tbl <- table(factor(vals, levels = ord_lvls))
    tbl <- tbl[tbl > 0L]
    ord_names <- names(tbl)
    return(
      jaspGraphsNg::jg_frequency_bar(
        categories     = ord_names,
        counts         = as.numeric(tbl),
        category_order = ord_names,
        category_label = label,
        y_label        = "Counts",
        width          = 460L,
        height         = 320L
      )
    )
  }

  x <- jaspNg::jasp_to_numeric(raw_vec)
  x <- x[is.finite(x)]
  if (length(x) < 1L) return(NULL)

  brks <- .bin_breaks_jasp(x, bw_type, manual_bins)
  jaspGraphsNg::jg_histogram(
    values       = x,
    breaks       = brks,
    x_label      = label,
    density      = isTRUE(show_density),
    show_density = isTRUE(show_density),
    show_rug     = isTRUE(show_rug),
    width        = 440L,
    height       = 300L
  )
}

.plot_correlation_matrix <- function(df, vars, labels,
                                     show_density = FALSE, show_rug = FALSE,
                                     bw_type = "sturges", manual_bins = 30L) {
  k <- length(vars)
  if (k < 2L) return(NULL)
  num_cols <- lapply(vars, function(v) jaspNg::jasp_to_numeric(df[[v]]))
  if (sum(vapply(num_cols, function(v) sum(is.finite(v)) >= 2L, logical(1L))) < 2L) return(NULL)
  cell_sz <- max(120L, min(200L, as.integer(floor(600L / k))))
  empty_text_cell <- function(txt) {
    jaspGraphsNg::vl_chart(data.frame(t = txt, stringsAsFactors = FALSE)) |>
      jaspGraphsNg::vl_mark_text(size = 11) |>
      jaspGraphsNg::vl_encode(text = jaspGraphsNg::vl_text("t")) |>
      jaspGraphsNg::vl_properties(width = cell_sz, height = cell_sz)
  }
  rows_ui <- vector("list", k)
  for (i in seq_len(k)) {
    row_panels <- vector("list", k)
    yi <- num_cols[[i]]
    for (j in seq_len(k)) {
      xj <- num_cols[[j]]
      col_title <- if (i == 1L) labels[j] else NULL
      if (i == j) {
        xv <- yi[is.finite(yi)]
        p <- if (length(xv) < 1L) {
          empty_text_cell("n < 3")
        } else {
          jaspGraphsNg::jg_histogram(
            values       = xv,
            breaks       = .bin_breaks_jasp(xv, bw_type, manual_bins),
            x_label      = if (i == k) labels[j] else "",
            density      = isTRUE(show_density),
            show_density = isTRUE(show_density),
            show_rug     = isTRUE(show_rug),
            width        = cell_sz,
            height       = cell_sz
          )
        }
        if (!is.null(col_title)) p$title <- col_title
      } else if (j > i) {
        ok <- is.finite(xj) & is.finite(yi)
        p <- if (sum(ok) < 2L) {
          empty_text_cell("n < 3")
        } else {
          jaspGraphsNg::jg_scatter(
            x = xj[ok], y = yi[ok],
            x_label = "", y_label = "",
            selectable = FALSE, show_legend = FALSE,
            regression = TRUE, regression_type = "linear", regression_ci = FALSE,
            plot_above = "none", plot_right = "none",
            width = cell_sz, height = cell_sz
          )
        }
        if (!is.null(col_title)) p$title <- col_title
      } else {
        # Lower triangle: clean blank spacer with row y-label on col 1 (1:1 with Python)
        y_enc <- if (j == 1L) {
          jaspGraphsNg::vl_q(
            "y", title = labels[i],
            axis  = jaspGraphsNg::vl_axis(labels = FALSE, ticks = FALSE, domain = FALSE, grid = FALSE),
            scale = jaspGraphsNg::vl_scale(domain = c(0, 1))
          )
        } else {
          jaspGraphsNg::vl_q("y", title = NULL, axis = NULL, scale = jaspGraphsNg::vl_scale(domain = c(0, 1)))
        }
        p <- jaspGraphsNg::vl_chart(data.frame(x = 0.5, y = 0.5, label = "", stringsAsFactors = FALSE)) |>
          jaspGraphsNg::vl_mark_text(opacity = 0) |>
          jaspGraphsNg::vl_encode(
            x    = jaspGraphsNg::vl_q("x", axis = NULL, scale = jaspGraphsNg::vl_scale(domain = c(0, 1))),
            y    = y_enc,
            text = jaspGraphsNg::vl_text("label")
          ) |>
          jaspGraphsNg::vl_properties(width = cell_sz, height = cell_sz)
      }
      row_panels[[j]] <- p
    }
    rows_ui[[i]] <- jaspGraphsNg::vl_hconcat(row_panels, spacing = 8L)
  }
  jaspGraphsNg::vl_vconcat(rows_ui, spacing = 8L) |>
    jaspGraphsNg::vl_resolve_scale(x = "independent", y = "independent")
}

.plot_box_violin <- function(vals, groups, row_ids, value_label, group_label = "Total",
                             group_order = NULL, color_palette = NULL,
                             show_box = TRUE, show_violin = FALSE, show_jitter = FALSE,
                             label_outliers = FALSE, use_color_palette = FALSE,
                             quantiles_type = 7L) {
  if (length(vals) < 2L) return(NULL)
  want_box <- isTRUE(show_box) || (!isTRUE(show_violin) && !isTRUE(show_jitter))
  jaspGraphsNg::jg_boxplot(
    groups            = as.character(groups),
    values            = as.numeric(vals),
    row_ids           = as.integer(row_ids),
    group_order       = group_order,
    group_label       = if (nzchar(group_label)) group_label else "Total",
    value_label       = value_label,
    show_box          = want_box,
    show_violin       = isTRUE(show_violin),
    show_jitter       = isTRUE(show_jitter),
    label_outliers    = isTRUE(label_outliers),
    use_color_palette = isTRUE(use_color_palette),
    color_palette     = color_palette,
    quantiles_type    = as.integer(quantiles_type),
    selectable        = TRUE,
    width             = 460L,
    height            = 320L
  )
}

#' Customizable Frequency plots (`densityPlot` section in `Descriptives.qml`):
#' handles scale (`density` filled KDE or `histogram` with `stack`/`dodge`/`identity`)
#' AND categorical (`count` / `prop` / `condProp` via `jg_frequency_bar`), unseparated or separated.
.plot_custom_frequency <- function(raw_vec, label, is_numeric_var,
                                   levels_order = NULL,
                                   sep_vec = NULL, sep_label = "",
                                   sep_order = NULL,
                                   scale_type = "density",
                                   hist_position = "stack",
                                   cat_type = "count",
                                   transparency = 0.2,
                                   color_palette = "colorblind") {
  tr <- as.numeric(transparency)[1L]
  if (is.finite(tr) && tr > 1.0) tr <- tr / 100.0
  alpha <- max(0.05, min(1.0, 1.0 - if (is.finite(tr)) tr else 0.2))
  has_sep <- !is.null(sep_vec)
  sep_title <- if (nzchar(sep_label)) sep_label else "Group"
  sv_raw <- if (has_sep) as.character(sep_vec) else NULL
  sep_ok <- if (has_sep) (!is.na(sv_raw) & nzchar(sv_raw)) else rep(TRUE, length(raw_vec))
  color_scale_sep <- function(lvls) jaspGraphsNg::jg_discrete_color_scale(lvls, palette_name = color_palette)

  if (!isTRUE(is_numeric_var)) {
    vals <- as.character(raw_vec)
    ok <- !is.na(vals) & nzchar(vals) & sep_ok
    vals <- vals[ok]
    if (length(vals) < 2L) return(NULL)
    order_lvls <- .ordered_levels_for_col(vals, levels_order = levels_order %||% jaspNg::jasp_factor_levels(raw_vec), observed_only = TRUE, sort_extra = TRUE)
    y_title <- switch(as.character(cat_type), condProp = "Conditional proportion", prop = "Proportion", "Counts")
    if (has_sep) {
      sv <- sv_raw[ok]
      sep_lvls <- .ordered_levels_for_col(sv, levels_order = sep_order %||% jaspNg::jasp_factor_levels(sep_vec), observed_only = TRUE, sort_extra = TRUE)
      grid <- expand.grid(sep = sep_lvls, cat = order_lvls, stringsAsFactors = FALSE)
      cnts <- mapply(function(lv, sl) sum(vals == lv & sv == sl), grid$cat, grid$sep)
      row_tots <- pmax(1L, as.integer(table(factor(vals, levels = order_lvls))[grid$cat]))
      y_out <- switch(as.character(cat_type),
        condProp = cnts / row_tots,
        prop     = cnts / max(1L, length(vals)),
        as.numeric(cnts)
      )
      return(
        jaspGraphsNg::jg_frequency_bar(
          categories     = grid$cat,
          counts         = y_out,
          groups         = grid$sep,
          category_order = order_lvls,
          group_order    = sep_lvls,
          category_label = label,
          y_label        = y_title,
          group_label    = sep_title,
          position       = "dodge",
          color_palette  = color_palette,
          width          = 460L,
          height         = 320L
        )
      )
    }
    tbl <- table(factor(vals, levels = order_lvls))
    tbl <- tbl[tbl > 0L]
    y_vals <- if (identical(cat_type, "count")) as.numeric(tbl) else as.numeric(tbl) / max(1L, length(vals))
    return(
      jaspGraphsNg::jg_frequency_bar(
        categories     = names(tbl),
        counts         = y_vals,
        category_order = names(tbl),
        category_label = label,
        y_label        = y_title,
        width          = 460L,
        height         = 320L
      )
    )
  }

  # Scale variable
  x <- jaspNg::jasp_to_numeric(raw_vec)
  ok <- is.finite(x) & sep_ok
  x <- x[ok]
  if (length(x) < 2L) return(NULL)
  sv <- if (has_sep) sv_raw[ok] else NULL
  sep_lvls <- if (has_sep) {
    .ordered_levels_for_col(sv, levels_order = sep_order %||% jaspNg::jasp_factor_levels(sep_vec), observed_only = TRUE, sort_extra = TRUE)
  } else {
    "__all__"
  }

  if (identical(scale_type, "density")) {
    dfs <- list()
    for (sl in sep_lvls) {
      sub <- if (has_sep) x[sv == sl] else x
      if (length(sub) < 2L || all(sub == sub[1L])) next
      d <- jaspGraphsNg::jg_fft_kde(sub, n_grid = 256L)
      p_df <- data.frame(x = as.numeric(d$x), density = as.numeric(d$y), stringsAsFactors = FALSE)
      if (has_sep) p_df$sep <- sl
      dfs[[length(dfs) + 1L]] <- p_df
    }
    if (length(dfs) == 0L) return(NULL)
    ddf <- do.call(rbind, dfs)
    tt <- list(
      jaspGraphsNg::vl_tooltip("x:Q", format = ".3f", title = label),
      jaspGraphsNg::vl_tooltip("density:Q", format = ".4f", title = "Density")
    )
    if (has_sep) tt <- c(list(jaspGraphsNg::vl_tooltip("sep:N", title = sep_title)), tt)
    enc <- list(
      x = jaspGraphsNg::vl_q("x", title = label, scale = jaspGraphsNg::vl_scale(zero = FALSE)),
      y = jaspGraphsNg::vl_q("density", title = "Density", stack = NULL),
      tooltip = tt
    )
    if (has_sep) enc$color <- jaspGraphsNg::vl_n("sep", title = sep_title, sort = sep_lvls, scale = color_scale_sep(sep_lvls))
    return(
      do.call(
        jaspGraphsNg::vl_encode,
        c(list(jaspGraphsNg::vl_chart(ddf) |> jaspGraphsNg::vl_mark_area(opacity = alpha, clip = TRUE, line = list(strokeWidth = 1.8))), enc)
      ) |> jaspGraphsNg::vl_properties(width = 480L, height = 320L)
    )
  }

  # Scale histogram (Sturges bins, matching Python & Classic)
  edges <- .bin_breaks_jasp(x, "sturges")
  if (is.null(edges)) return(NULL)
  if (!has_sep) {
    return(jaspGraphsNg::jg_histogram(values = x, breaks = edges, x_label = label, width = 480L, height = 320L))
  }

  n_sep <- length(sep_lvls)
  h_parts <- list()
  for (si in seq_along(sep_lvls)) {
    sl <- sep_lvls[si]
    sub <- x[sv == sl]
    if (length(sub) == 0L) next
    h <- graphics::hist(sub, breaks = edges, plot = FALSE)
    b0 <- edges[-length(edges)]
    b1 <- edges[-1L]
    if (identical(hist_position, "dodge")) {
      bw <- (b1 - b0) / max(1L, n_sep)
      x0 <- b0 + (si - 1L) * bw
      x1 <- x0 + bw
    } else {
      x0 <- b0
      x1 <- b1
    }
    h_parts[[length(h_parts) + 1L]] <- data.frame(
      b0 = as.numeric(x0), b1 = as.numeric(x1),
      sep = rep(sl, length(x0)), count = as.integer(h$counts),
      stringsAsFactors = FALSE
    )
  }
  if (length(h_parts) == 0L) return(NULL)
  hdf <- do.call(rbind, h_parts)
  y_stack <- if (identical(hist_position, "stack")) "zero" else NULL
  bar_op <- if (identical(hist_position, "identity")) alpha else 0.85

  jaspGraphsNg::vl_chart(hdf) |>
    jaspGraphsNg::vl_mark_bar(opacity = bar_op) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("b0", title = label, bin = list(binned = TRUE)),
      x2    = jaspGraphsNg::vl_field("b1"),
      y     = jaspGraphsNg::vl_q("count", title = "Counts", stack = y_stack),
      color = jaspGraphsNg::vl_n("sep", title = sep_title, sort = sep_lvls, scale = color_scale_sep(sep_lvls)),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("sep:N", title = sep_title),
        jaspGraphsNg::vl_tooltip("b0:Q", format = ".3f", title = "Bin start"),
        jaspGraphsNg::vl_tooltip("b1:Q", format = ".3f", title = "Bin end"),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Count")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

.plot_pie <- function(raw_vec, label, levels_order = NULL, color_palette = "colorblind") {
  vals <- as.character(raw_vec[!is.na(raw_vec) & nzchar(as.character(raw_vec))])
  if (length(vals) == 0L) return(NULL)
  ord_lvls <- .ordered_levels_for_col(raw_vec, levels_order = levels_order, observed_only = TRUE, sort_extra = TRUE)
  tbl <- table(factor(vals, levels = ord_lvls))
  tbl <- tbl[tbl > 0L]
  jaspGraphsNg::jg_pie(
    categories = names(tbl),
    counts = as.numeric(tbl),
    category_order = names(tbl),
    category_label = label,
    color_palette = color_palette,
    show_labels = TRUE,
    width = 420L,
    height = 320L
  )
}

.plot_pareto <- function(raw_vec, label, count_vec = NULL,
                         show_rule = FALSE, rule_ci = 0.8,
                         shift_line = FALSE, tilt_labels = FALSE) {
  vals <- as.character(raw_vec)
  ok <- !is.na(vals) & nzchar(vals)
  if (!is.null(count_vec)) {
    cv <- jaspNg::jasp_to_numeric(count_vec)
    ok <- ok & is.finite(cv) & cv >= 0
    if (sum(ok) == 0L) return(NULL)
    agg <- tapply(cv[ok], vals[ok], sum)
    tbl <- agg[is.finite(agg) & agg >= 0]
  } else {
    vals <- vals[ok]
    if (length(vals) == 0L) return(NULL)
    tbl <- table(vals)
  }
  cnts <- as.numeric(tbl)
  cats <- names(tbl)
  tot <- sum(cnts)
  if (!is.finite(tot) || tot <= 0) return(NULL)

  ord <- order(cnts, decreasing = TRUE)
  cats <- cats[ord]
  cnts <- cnts[ord]
  cum_pct <- 100.0 * cumsum(cnts) / tot

  df <- data.frame(
    category = cats,
    count    = cnts,
    cum_pct  = cum_pct,
    rank     = seq_along(cats) - 1L,
    stringsAsFactors = FALSE
  )

  x_ax <- if (isTRUE(tilt_labels)) jaspGraphsNg::vl_axis(labelAngle = -45) else jaspGraphsNg::vl_axis()
  x_enc <- jaspGraphsNg::vl_n("category", title = label, sort = cats, axis = x_ax)
  y_cnt_enc <- jaspGraphsNg::vl_q(
    "count", title = "Counts",
    scale = jaspGraphsNg::vl_scale(domain = c(0, tot), nice = FALSE),
    axis  = jaspGraphsNg::vl_axis(orient = "left")
  )
  y_pct_enc <- jaspGraphsNg::vl_q(
    "cum_pct", title = "Percentage (%)",
    scale = jaspGraphsNg::vl_scale(domain = c(0, 100), nice = FALSE),
    axis  = jaspGraphsNg::vl_axis(orient = "right", grid = FALSE, values = c(0, 20, 40, 60, 80, 100))
  )

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(color = "#999999", opacity = 0.65, strokeWidth = 0.8, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc,
      y = y_cnt_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Counts"),
        jaspGraphsNg::vl_tooltip("cum_pct:Q", title = "Cumulative %", format = ".1f")
      )
    )

  right_layers <- list()
  if (isTRUE(show_rule)) {
    rule_pct <- max(0.0, min(100.0, as.numeric(rule_ci)[1L] * 100.0))
    right_layers[[length(right_layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(cum_pct = rule_pct)) |>
      jaspGraphsNg::vl_mark_rule(color = "#D55E00", strokeDash = c(5L, 4L), opacity = 0.75, strokeWidth = 1.4, clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = y_pct_enc)
  }
  right_layers[[length(right_layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(color = "#D55E00", strokeWidth = 2.0, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc,
      y = y_pct_enc,
      order = jaspGraphsNg::vl_q("rank"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("cum_pct:Q", title = "Cumulative %", format = ".1f")
      )
    )
  right_layers[[length(right_layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, color = "#D55E00", size = 55, clip = FALSE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc,
      y = y_pct_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Counts"),
        jaspGraphsNg::vl_tooltip("cum_pct:Q", title = "Cumulative %", format = ".1f")
      )
    )

  jaspGraphsNg::vl_layer(bars, do.call(jaspGraphsNg::vl_layer, right_layers)) |>
    jaspGraphsNg::vl_resolve_scale(y = "independent") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

.plot_dot <- function(raw_vec, label, is_numeric_var = TRUE, row_ids = NULL, levels_order = NULL) {
  rids <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length(raw_vec) - 1L)
  if (isTRUE(is_numeric_var)) {
    x <- jaspNg::jasp_to_numeric(raw_vec)
    ok <- is.finite(x)
    x <- x[ok]; rids <- rids[ok]
    if (length(x) < 1L) return(NULL)
    lo <- min(x); hi <- max(x)
    n_bins <- min(30L, max(5L, as.integer(round(sqrt(length(x))))))
    bcenters <- if (lo == hi) {
      rep(lo, length(x))
    } else {
      edges <- seq(lo, hi, length.out = n_bins + 1L)
      idx <- pmin(pmax(findInterval(x, edges, rightmost.closed = TRUE), 1L), n_bins)
      (0.5 * (edges[-length(edges)] + edges[-1L]))[idx]
    }
    stack_pos <- as.integer(stats::ave(seq_along(x), sprintf("%.12g", bcenters), FUN = seq_along))
    df <- data.frame(`_row_id` = rids, x = bcenters, value = x, stack = stack_pos, check.names = FALSE)
    x_enc <- jaspGraphsNg::vl_q("x", title = label, scale = jaspGraphsNg::vl_scale(zero = FALSE))
    tt_val <- jaspGraphsNg::vl_tooltip("value:Q", format = ".3f", title = label)
  } else {
    vals <- as.character(raw_vec)
    ok <- !is.na(vals) & nzchar(vals)
    vals <- vals[ok]; rids <- rids[ok]
    if (length(vals) == 0L) return(NULL)
    order_lvls <- .ordered_levels_for_col(raw_vec, levels_order = levels_order, observed_only = TRUE, sort_extra = TRUE)
    stack_pos <- as.integer(stats::ave(seq_along(vals), vals, FUN = seq_along))
    df <- data.frame(`_row_id` = rids, category = vals, stack = stack_pos, check.names = FALSE, stringsAsFactors = FALSE)
    compact_lbls <- length(order_lvls) <= 8L && max(nchar(order_lvls)) <= 14L
    x_enc <- if (compact_lbls) {
      jaspGraphsNg::vl_n("category", title = label, sort = order_lvls, axis = jaspGraphsNg::vl_axis(labelAngle = 0))
    } else {
      jaspGraphsNg::vl_n("category", title = label, sort = order_lvls)
    }
    tt_val <- jaspGraphsNg::vl_tooltip("category:N", title = label)
  }
  max_stack <- max(stack_pos, na.rm = TRUE)
  y_top <- as.numeric(max_stack + max(1.5, ceiling(max_stack * 0.12)))
  step_px <- 300.0 / y_top
  max_diam <- max(4.0, 0.80 * step_px)
  base_size <- min(44L, max(12L, as.integer(floor(pi * (max_diam / 2.0)^2))))
  sel_size <- min(70L, max(base_size + 12L, as.integer(floor(base_size * 1.55))))

  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_circle(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = jaspGraphsNg::vl_q("stack", title = NULL, axis = NULL, scale = jaspGraphsNg::vl_scale(domain = c(0.0, y_top))),
      opacity = jaspGraphsNg::vl_cond("jasp_select", 0.90, 0.25),
      size    = jaspGraphsNg::vl_cond("jasp_select", sel_size, base_size),
      tooltip = list(jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"), tt_val)
    ) |>
    jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE)) |>
    jaspGraphsNg::vl_properties(width = 460L, height = 300L)
}

.plot_likert <- function(df, vars, labels, levels_map = NULL,
                         font_size_opt = "normal",
                         assume_same_level = FALSE,
                         color_palette = NULL) {
  all_lvls <- character(0)
  for (i in seq_along(vars)) {
    raw_v <- df[[vars[i]]]
    lvls_i <- if (!is.null(levels_map) && vars[i] %in% names(levels_map)) {
      levels_map[[vars[i]]]
    } else {
      jaspNg::jasp_factor_levels(raw_v)
    }
    all_lvls <- c(all_lvls, setdiff(lvls_i, all_lvls))
  }
  n_lvls <- length(all_lvls)
  if (n_lvls < 2L) return(NULL)

  valid_items <- character(0)
  pct_rows <- list()
  for (i in seq_along(vars)) {
    raw_v <- df[[vars[i]]]
    v <- as.character(raw_v)
    v <- v[!is.na(v) & nzchar(v)]
    if (length(v) == 0L) next
    tbl <- table(factor(v, levels = all_lvls))
    tot <- sum(tbl)
    if (tot <= 0) next
    valid_items <- c(valid_items, labels[i])
    pct_rows[[length(pct_rows) + 1L]] <- 100.0 * as.numeric(tbl) / tot
  }
  if (length(valid_items) == 0L) return(NULL)

  has_center <- (n_lvls %% 2L) == 1L
  mid_idx <- (n_lvls %/% 2L) + 1L
  neg_idx <- seq_len(n_lvls %/% 2L)
  pos_idx <- if (has_center) seq.int(mid_idx + 1L, n_lvls) else seq.int(mid_idx, n_lvls)

  bar_parts <- list()
  left_parts <- list()
  center_parts <- list()
  right_parts <- list()

  for (r_i in seq_along(valid_items)) {
    it <- valid_items[r_i]
    pcts <- pct_rows[[r_i]]
    c_half <- if (has_center) 0.5 * pcts[mid_idx] else 0.0
    neg_sum <- sum(pcts[neg_idx])
    pos_sum <- sum(pcts[pos_idx])
    cursor <- -(neg_sum + c_half)
    for (c_i in seq_len(n_lvls)) {
      w <- pcts[c_i]
      x0 <- cursor
      x1 <- cursor + w
      cursor <- x1
      bar_parts[[length(bar_parts) + 1L]] <- data.frame(
        item = it, category = all_lvls[c_i], order = c_i - 1L,
        pct = w, x0 = x0, x1 = x1, stringsAsFactors = FALSE
      )
    }
    left_parts[[length(left_parts) + 1L]] <- data.frame(item = it, x = -104.0, label = sprintf("%.0f%%", round(neg_sum)), stringsAsFactors = FALSE)
    right_parts[[length(right_parts) + 1L]] <- data.frame(item = it, x = 104.0, label = sprintf("%.0f%%", round(pos_sum)), stringsAsFactors = FALSE)
    if (has_center) {
      center_parts[[length(center_parts) + 1L]] <- data.frame(item = it, x = 0.0, label = sprintf("%.0f%%", round(pcts[mid_idx])), stringsAsFactors = FALSE)
    }
  }

  fsize <- switch(tolower(trimws(as.character(font_size_opt %||% "normal"))), small = 10L, large = 13L, 11L)
  h_px <- max(180L, as.integer(48L * length(valid_items) + 80L))
  x_sc <- jaspGraphsNg::vl_scale(domain = c(-120, 120), nice = FALSE)
  x_ax <- jaspGraphsNg::vl_axis(values = c(-100, -50, 0, 50, 100), labelExpr = "abs(datum.value)")
  x_bar_enc <- jaspGraphsNg::vl_q("x0", title = "Percentage", scale = x_sc, axis = x_ax)
  x_pt_enc  <- jaspGraphsNg::vl_q("x", title = "Percentage", scale = x_sc, axis = x_ax)
  y_enc     <- jaspGraphsNg::vl_n("item", title = "", sort = valid_items)
  c_scale   <- jaspGraphsNg::jg_discrete_color_scale(all_lvls, palette_name = color_palette %||% "ggplot2")

  # Layer 0: dashed zero reference line BEHIND opaque bars so it never collides with center % label
  zero_l <- jaspGraphsNg::vl_chart(data.frame(x = 0.0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4L, 4L), opacity = 0.65, clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = x_pt_enc)

  bars_l <- jaspGraphsNg::vl_chart(do.call(rbind, bar_parts)) |>
    jaspGraphsNg::vl_mark_bar(opacity = 1.0, strokeWidth = 0.6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_bar_enc,
      x2 = jaspGraphsNg::vl_field("x1"),
      y = y_enc,
      color = jaspGraphsNg::vl_n(
        "category", title = NULL, sort = all_lvls, scale = c_scale,
        legend = jaspGraphsNg::vl_legend(orient = "bottom")
      ),
      order = jaspGraphsNg::vl_q("order"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("item:N", title = "Item"),
        jaspGraphsNg::vl_tooltip("category:N", title = "Response"),
        jaspGraphsNg::vl_tooltip("pct:Q", title = "Percentage", format = ".1f")
      )
    )

  left_l <- jaspGraphsNg::vl_chart(do.call(rbind, left_parts)) |>
    jaspGraphsNg::vl_mark_text(align = "right", fontSize = fsize, clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = x_pt_enc, y = y_enc, text = jaspGraphsNg::vl_text("label"))
  right_l <- jaspGraphsNg::vl_chart(do.call(rbind, right_parts)) |>
    jaspGraphsNg::vl_mark_text(align = "left", fontSize = fsize, clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = x_pt_enc, y = y_enc, text = jaspGraphsNg::vl_text("label"))

  layers <- list(zero_l, bars_l, left_l, right_l)
  if (length(center_parts) > 0L) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(do.call(rbind, center_parts)) |>
      jaspGraphsNg::vl_mark_text(align = "center", fontSize = fsize, fontWeight = "bold", clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = x_pt_enc, y = y_enc, text = jaspGraphsNg::vl_text("label"))
  }

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(width = 520L, height = h_px)
}

.heatmap_color_scheme <- function(color_palette) {
  p <- tolower(trimws(as.character(color_palette %||% "colorblind")[1L]))
  if (identical(p, "viridis")) return("viridis")
  if (p %in% c("gray", "grey")) return("greys")
  "blues"
}

.plot_heatmap <- function(raw_vec, horiz_vec, vert_vec, val_label, h_label, v_label,
                          is_numeric_var, stat = "mean",
                          val_levels = NULL, h_levels = NULL, v_levels = NULL,
                          display_value = FALSE, show_legend = FALSE,
                          tile_ratio = 1.0, text_rel_size = 1.0,
                          color_palette = "colorblind") {
  hv <- as.character(horiz_vec); vv <- as.character(vert_vec)
  ok <- !is.na(hv) & nzchar(hv) & !is.na(vv) & nzchar(vv)
  if (isTRUE(is_numeric_var)) {
    xv <- jaspNg::jasp_to_numeric(raw_vec)
    ok <- ok & is.finite(xv)
    xv <- xv[ok]
  } else {
    val_ord <- if (!is.null(val_levels) && length(val_levels) > 0L) as.character(val_levels) else jaspNg::jasp_factor_levels(raw_vec)
    xv <- as.character(raw_vec)
    ok <- ok & !is.na(xv) & nzchar(xv)
    xv <- xv[ok]
  }
  hv <- hv[ok]; vv <- vv[ok]
  if (length(hv) == 0L) return(NULL)

  hlvls <- .ordered_levels_for_col(hv, levels_order = h_levels %||% jaspNg::jasp_factor_levels(horiz_vec), observed_only = TRUE, sort_extra = TRUE)
  vlvls <- .ordered_levels_for_col(vv, levels_order = v_levels %||% jaspNg::jasp_factor_levels(vert_vec), observed_only = TRUE, sort_extra = TRUE)

  ratio <- max(0.2, min(5.0, as.numeric(tile_ratio)))
  n_h <- max(1L, length(hlvls)); n_v <- max(1L, length(vlvls))
  base_cell <- 70.0
  w_px <- max(220L, min(640L, as.integer(floor(n_h * base_cell * ratio + 0.5))))
  h_px <- max(180L, min(560L, as.integer(floor(n_v * base_cell + 0.5))))
  fsize <- max(7L, min(24L, as.integer(floor(11.0 * as.numeric(text_rel_size) + 0.5))))

  is_discrete_val <- (!isTRUE(is_numeric_var)) && (!identical(stat, "length"))

  if (!is_discrete_val) {
    mat <- matrix(NA_real_, nrow = length(vlvls), ncol = length(hlvls))
    has_any <- FALSE
    for (ri in seq_along(vlvls)) {
      v <- vlvls[ri]
      for (ci in seq_along(hlvls)) {
        h <- hlvls[ci]
        sub <- xv[hv == h & vv == v]
        if (length(sub) == 0L) next
        cell_val <- if (identical(stat, "length")) {
          as.numeric(length(sub))
        } else if (identical(stat, "median")) {
          stats::median(sub)
        } else if (identical(stat, "identity")) {
          sub[1L]
        } else {
          mean(sub)
        }
        mat[ri, ci] <- cell_val
        has_any <- TRUE
      }
    }
    if (!has_any) return(NULL)
    scheme <- .heatmap_color_scheme(color_palette)
    if (isTRUE(display_value) && identical(scheme, "viridis")) {
      # Viridis runs dark purple (low) -> bright yellow (high), requiring inverted adaptive contrast.
      fin_vals <- mat[is.finite(mat)]
      vmin <- if (length(fin_vals) > 0L) min(fin_vals) else 0
      vmax <- if (length(fin_vals) > 0L) max(fin_vals) else 1
      span <- if (vmax > vmin) (vmax - vmin) else 1
      fmt_str <- if (identical(stat, "length")) "%.0f" else "%.2f"
      v_rows <- list()
      for (ri in seq_along(vlvls)) {
        for (ci in seq_along(hlvls)) {
          vv <- mat[ri, ci]
          if (!is.finite(vv)) next
          t_norm <- (vv - vmin) / span
          v_rows[[length(v_rows) + 1L]] <- data.frame(
            row = vlvls[ri], col = hlvls[ci], value = vv, plot_val = vv,
            text = sprintf(fmt_str, vv),
            text_color = if (t_norm >= 0.62) "#0f172a" else "#ffffff",
            stringsAsFactors = FALSE
          )
        }
      }
      vdf <- do.call(rbind, v_rows)
      x_enc_v <- jaspGraphsNg::vl_n("col", title = h_label, sort = hlvls)
      y_enc_v <- jaspGraphsNg::vl_n("row", title = v_label, sort = vlvls)
      tiles_v <- jaspGraphsNg::vl_chart(vdf) |>
        jaspGraphsNg::vl_mark_rect() |>
        jaspGraphsNg::vl_encode(
          x = x_enc_v,
          y = y_enc_v,
          color = jaspGraphsNg::vl_q(
            "plot_val", title = val_label,
            scale = jaspGraphsNg::vl_scale(scheme = "viridis"),
            legend = if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = val_label) else NULL
          ),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("row:N", title = v_label),
            jaspGraphsNg::vl_tooltip("col:N", title = h_label),
            jaspGraphsNg::vl_tooltip("value:Q", title = val_label, format = if (identical(stat, "length")) ".0f" else ".2f")
          )
        )
      txt_v <- jaspGraphsNg::vl_chart(vdf) |>
        jaspGraphsNg::vl_mark_text(baseline = "middle", fontSize = fsize) |>
        jaspGraphsNg::vl_encode(
          x = x_enc_v,
          y = y_enc_v,
          text = jaspGraphsNg::vl_text("text"),
          color = jaspGraphsNg::vl_field("text_color", type = "nominal", scale = NULL, legend = NULL)
        )
      return(
        jaspGraphsNg::vl_layer(list(tiles_v, txt_v)) |>
          jaspGraphsNg::vl_resolve_scale(color = "independent") |>
          jaspGraphsNg::vl_properties(width = w_px, height = h_px)
      )
    }
    return(
      jaspGraphsNg::jg_heatmap(
        row_labels      = vlvls,
        col_labels      = hlvls,
        values          = mat,
        value_label     = val_label,
        x_label         = h_label,
        y_label         = v_label,
        annotate        = isTRUE(display_value),
        value_format    = if (identical(stat, "length")) ".0f" else ".2f",
        color_scheme    = scheme,
        domain_mid      = NULL,
        auto_text_color = TRUE,
        font_size       = fsize,
        width           = w_px,
        height          = h_px
      )
    )
  }

  # Discrete modal / identity heatmap
  rows <- list()
  for (h in hlvls) {
    for (v in vlvls) {
      sub <- xv[hv == h & vv == v]
      if (length(sub) == 0L) next
      cval <- if (identical(stat, "identity")) {
        as.character(sub[1L])
      } else {
        .mode_discrete(sub, levels_order = val_ord)$value
      }
      rows[[length(rows) + 1L]] <- data.frame(
        h = h, v = v, val = cval, lbl = cval, stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0L) return(NULL)
  hdf <- do.call(rbind, rows)
  leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = val_label) else NULL
  val_dom <- c(intersect(val_ord, unique(hdf$val)), sort(setdiff(unique(hdf$val), val_ord)))
  c_scale <- jaspGraphsNg::jg_discrete_color_scale(val_dom, palette_name = color_palette)
  tiles <- jaspGraphsNg::vl_chart(hdf) |>
    jaspGraphsNg::vl_mark_rect() |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_n("h", title = h_label, sort = hlvls),
      y     = jaspGraphsNg::vl_n("v", title = v_label, sort = vlvls),
      color = jaspGraphsNg::vl_n("val", title = val_label, sort = val_dom, scale = c_scale, legend = leg),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("h:N", title = h_label),
        jaspGraphsNg::vl_tooltip("v:N", title = v_label),
        jaspGraphsNg::vl_tooltip("val:N", title = val_label)
      )
    )

  if (isTRUE(display_value)) {
    txt <- jaspGraphsNg::vl_chart(hdf) |>
      jaspGraphsNg::vl_mark_text(fontSize = fsize) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_n("h", sort = hlvls),
        y = jaspGraphsNg::vl_n("v", sort = vlvls),
        text = jaspGraphsNg::vl_text("lbl")
      )
    return(jaspGraphsNg::vl_layer(list(tiles, txt)) |> jaspGraphsNg::vl_properties(width = w_px, height = h_px))
  }
  tiles |> jaspGraphsNg::vl_properties(width = w_px, height = h_px)
}

#' Pairwise scatter plot wrapper adding nice padded domains (so no scatter point sits
#' below rangeframe axis spines and CI ribbons aren't clipped) and Dark-mode-safe CI ribbon opacity.
.plot_descriptives_scatter <- function(x, y,
                                       row_ids = NULL,
                                       groups = NULL,
                                       group_order = NULL,
                                       color_palette = NULL,
                                       x_label = "X",
                                       y_label = "Y",
                                       group_label = "Group",
                                       selectable = TRUE,
                                       show_legend = TRUE,
                                       regression = TRUE,
                                       regression_type = "linear",
                                       regression_ci = TRUE,
                                       ci_level = 0.95,
                                       plot_above = "density",
                                       plot_right = "density",
                                       width = 460L,
                                       height = 340L) {
  spec <- jaspGraphsNg::jg_scatter(
    x               = x,
    y               = y,
    row_ids         = row_ids,
    groups          = groups,
    group_order     = group_order,
    color_palette   = color_palette,
    x_label         = x_label,
    y_label         = y_label,
    group_label     = group_label,
    selectable      = selectable,
    show_legend     = show_legend,
    regression      = regression,
    regression_type = regression_type,
    regression_ci   = regression_ci,
    ci_level        = ci_level,
    plot_above      = plot_above,
    plot_right      = plot_right,
    width           = width,
    height          = height
  )

  xv <- as.numeric(x)
  yv <- as.numeric(y)
  ok <- is.finite(xv) & is.finite(yv)
  if (!is.null(groups)) ok <- ok & !is.na(groups)
  xc <- xv[ok]
  yc <- yv[ok]
  if (length(xc) < 2L) return(spec)

  # Collect finite CI ribbon bounds from the generated area layer (if present)
  ci_lo_vals <- numeric(0)
  ci_hi_vals <- numeric(0)
  collect_ci <- function(node) {
    if (!is.list(node)) return(invisible(NULL))
    if (is.list(node$mark) && identical(node$mark$type, "area") &&
        is.list(node$encoding) && identical(node$encoding$y$field, "lo") &&
        identical(node$encoding$y2$field, "hi") &&
        is.list(node$data) && is.data.frame(node$data$values)) {
      df_ci <- node$data$values
      if ("lo" %in% names(df_ci)) ci_lo_vals <<- c(ci_lo_vals, as.numeric(df_ci$lo))
      if ("hi" %in% names(df_ci)) ci_hi_vals <<- c(ci_hi_vals, as.numeric(df_ci$hi))
    }
    if (is.list(node$layer)) lapply(node$layer, collect_ci)
    if (is.list(node$vconcat)) lapply(node$vconcat, collect_ci)
    if (is.list(node$hconcat)) lapply(node$hconcat, collect_ci)
    invisible(NULL)
  }
  collect_ci(spec)

  x_min <- min(xc); x_max <- max(xc)
  y_min_pt <- min(yc); y_max_pt <- max(yc)
  y_span_pt <- max(y_max_pt - y_min_pt, 1e-6)
  y_lo_all <- y_min_pt
  y_hi_all <- y_max_pt
  ci_lo_fin <- ci_lo_vals[is.finite(ci_lo_vals)]
  ci_hi_fin <- ci_hi_vals[is.finite(ci_hi_vals)]
  if (length(ci_lo_fin) > 0L) y_lo_all <- min(y_lo_all, max(y_min_pt - 0.5 * y_span_pt, min(ci_lo_fin)))
  if (length(ci_hi_fin) > 0L) y_hi_all <- max(y_hi_all, min(y_max_pt + 0.5 * y_span_pt, max(ci_hi_fin)))

  x_pad <- max((x_max - x_min) * 0.05, 1e-6)
  y_pad <- max((y_hi_all - y_lo_all) * 0.05, 1e-6)
  x_sc <- jaspGraphsNg::vl_scale(domain = c(x_min - x_pad, x_max + x_pad), zero = FALSE, nice = TRUE)
  y_sc <- jaspGraphsNg::vl_scale(domain = c(y_lo_all - y_pad, y_hi_all + y_pad), zero = FALSE, nice = TRUE)

  patch_node <- function(node) {
    if (!is.list(node)) return(node)
    if (is.list(node$encoding)) {
      xf <- node$encoding$x$field
      yf <- node$encoding$y$field
      if (!is.null(xf) && xf %in% c("x", "v", "b0")) {
        node$encoding$x$scale <- x_sc
      }
      if (!is.null(yf) && yf %in% c("y", "lo", "v", "b0")) {
        node$encoding$y$scale <- y_sc
      }
      if (is.list(node$mark) && identical(node$mark$type, "area") &&
          identical(yf, "lo") && identical(node$encoding$y2$field, "hi")) {
        node$mark$opacity <- 0.30
      }
    }
    if (is.list(node$layer)) node$layer <- lapply(node$layer, patch_node)
    if (is.list(node$vconcat)) node$vconcat <- lapply(node$vconcat, patch_node)
    if (is.list(node$hconcat)) node$hconcat <- lapply(node$hconcat, patch_node)
    node
  }
  patch_node(spec)
}
