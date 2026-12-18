# Interactive theme-free Vega-Lite v6 plots for `jaspDescriptivesNg` via `jaspGraphsNg`.
# Visual and option parity with Python `jasp-descriptives/plots.py`.

.bin_breaks_jasp <- function(x, bw_type = "sturges", manual_bins = 30L) {
  x <- x[is.finite(x)]
  if (length(x) < 2L || stats::sd(x) == 0) return(NULL)
  n <- length(x)
  nb <- switch(as.character(bw_type),
    scott  = max(2L, as.integer(grDevices::nclass.scott(x))),
    fd     = max(2L, min(200L, as.integer(grDevices::nclass.FD(x)))),
    doane  = {
      g1 <- .skewness_jasp(x)$val
      sg1 <- sqrt(6 * (n - 2) / ((n + 1) * (n + 3)))
      max(2L, as.integer(ceiling(1 + log2(n) + log2(1 + abs(if (is.finite(g1)) g1 else 0) / max(sg1, 1e-9)))))
    },
    manual = max(2L, min(200L, as.integer(round(manual_bins)))),
    max(2L, as.integer(grDevices::nclass.Sturges(x)))
  )
  seq(min(x), max(x), length.out = nb + 1L)
}

.plot_distribution <- function(raw_vec, label, is_numeric_var,
                               levels_order = NULL,
                               show_density = FALSE, show_rug = FALSE,
                               bw_type = "sturges", manual_bins = 30L) {
  if (!isTRUE(is_numeric_var)) {
    lvls <- if (!is.null(levels_order) && length(levels_order) > 0L) {
      as.character(levels_order)
    } else {
      jaspNg::jasp_factor_levels(raw_vec)
    }
    vals <- as.character(raw_vec[!is.na(raw_vec) & nzchar(as.character(raw_vec))])
    if (length(vals) == 0L) return(NULL)
    if (length(lvls) > 0L) {
      extra <- setdiff(unique(vals), lvls)
      lvls_all <- c(lvls, extra)
      tbl <- table(factor(vals, levels = lvls_all))
      tbl <- tbl[tbl > 0L]
    } else {
      tbl <- table(vals)
    }
    ord_names <- names(tbl)
    total <- max(1L, length(vals))
    df <- data.frame(
      category = ord_names,
      count    = as.integer(tbl),
      percent  = 100.0 * as.numeric(tbl) / total,
      stringsAsFactors = FALSE
    )
    return(
      jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_bar(opacity = 0.82, stroke = "#1e293b", strokeWidth = 0.6) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_n("category", title = label, sort = ord_names),
          y = jaspGraphsNg::vl_q("count", title = "Counts"),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("category:N", title = label),
            jaspGraphsNg::vl_tooltip("count:Q", title = "Count"),
            jaspGraphsNg::vl_tooltip("percent:Q", format = ".2f", title = "Percent (%)")
          )
        ) |>
        jaspGraphsNg::vl_properties(width = 480L, height = 320L)
    )
  }

  x <- suppressWarnings(as.numeric(raw_vec))
  x <- x[is.finite(x)]
  if (length(x) < 1L) return(NULL)

  brks <- .bin_breaks_jasp(x, bw_type, manual_bins)
  jaspGraphsNg::jg_histogram(
    values       = x,
    breaks       = brks,
    x_label      = label,
    show_density = isTRUE(show_density),
    show_rug     = isTRUE(show_rug),
    width        = 480L,
    height       = 320L
  )
}

.plot_correlation_matrix <- function(df, vars, labels,
                                     show_density = FALSE, show_rug = FALSE,
                                     bw_type = "sturges", manual_bins = 30L) {
  k <- length(vars)
  if (k < 2L) return(NULL)
  n_fin_per_var <- vapply(vars, function(v) sum(is.finite(suppressWarnings(as.numeric(df[[v]])))), integer(1L))
  if (sum(n_fin_per_var >= 2L) < 2L) return(NULL)
  cell_sz <- max(120L, min(200L, as.integer(floor(600L / k))))
  rows_ui <- list()
  for (i in seq_len(k)) {
    row_panels <- list()
    yi <- suppressWarnings(as.numeric(df[[vars[i]]]))
    for (j in seq_len(k)) {
      xj <- suppressWarnings(as.numeric(df[[vars[j]]]))
      col_title <- if (i == 1L) labels[j] else NULL
      if (i == j) {
        xv <- yi[is.finite(yi)]
        if (length(xv) < 1L) {
          p <- jaspGraphsNg::vl_chart(data.frame(lbl = "N/A")) |>
            jaspGraphsNg::vl_mark_text() |>
            jaspGraphsNg::vl_encode(text = jaspGraphsNg::vl_text("lbl")) |>
            jaspGraphsNg::vl_properties(width = cell_sz, height = cell_sz)
        } else {
          brks <- .bin_breaks_jasp(xv, bw_type, manual_bins)
          p <- jaspGraphsNg::jg_histogram(
            values = xv, breaks = brks,
            x_label = if (i == k) labels[j] else "",
            show_density = isTRUE(show_density),
            show_rug = isTRUE(show_rug),
            width = cell_sz, height = cell_sz
          )
        }
        if (!is.null(col_title)) p$title <- col_title
      } else if (j > i) {
        # Upper triangle: scatter + linear regression (matching Classic & Python NG)
        ok <- is.finite(xj) & is.finite(yi)
        if (sum(ok) < 2L) {
          p <- jaspGraphsNg::vl_chart(data.frame(x = 0, y = 0)) |>
            jaspGraphsNg::vl_mark_text(text = "N/A") |>
            jaspGraphsNg::vl_properties(width = cell_sz, height = cell_sz)
        } else {
          p <- jaspGraphsNg::jg_scatter(
            x = xj[ok], y = yi[ok],
            x_label = "",
            y_label = "",
            selectable = FALSE, show_legend = FALSE,
            regression = TRUE, regression_type = "linear", regression_ci = FALSE,
            plot_above = "none", plot_right = "none",
            width = cell_sz, height = cell_sz
          )
        }
        if (!is.null(col_title)) p$title <- col_title
      } else {
        # Lower triangle: clean blank placeholder with row y-label on col 1
        p <- jaspGraphsNg::vl_chart(data.frame(lbl = "")) |>
          jaspGraphsNg::vl_mark_text(opacity = 0) |>
          jaspGraphsNg::vl_encode(
            text = jaspGraphsNg::vl_text("lbl")
          ) |>
          jaspGraphsNg::vl_properties(width = cell_sz, height = cell_sz)
        if (j == 1L) p$title <- list(text = labels[i], orient = "left", fontSize = 11L, fontWeight = "bold")
      }
      row_panels[[j]] <- p
    }
    rows_ui[[i]] <- do.call(jaspGraphsNg::vl_hconcat, c(row_panels, list(spacing = 8L)))
  }
  do.call(jaspGraphsNg::vl_vconcat, c(rows_ui, list(spacing = 8L))) |>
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
    height            = 340L
  )
}

#' Customizable Frequency plots (`densityPlot` section in `Descriptives.qml`):
#' handles scale (`density` filled KDE or `histogram` with `stack`/`dodge`/`identity`)
#' AND categorical (`count` / `prop` / `condProp`), unseparated or separated.
.plot_custom_frequency <- function(raw_vec, label, is_numeric_var,
                                   levels_order = NULL,
                                   sep_vec = NULL, sep_label = "",
                                   sep_order = NULL,
                                   scale_type = "density",
                                   hist_position = "stack",
                                   cat_type = "count",
                                   transparency = 20,
                                   color_palette = "colorblind") {
  alpha <- max(0.05, min(1.0, 1.0 - as.numeric(transparency) / 100.0))
  has_sep <- !is.null(sep_vec)
  sep_title <- if (nzchar(sep_label)) sep_label else "Group"
  pal <- jaspGraphsNg::jg_palette(color_palette)
  color_scale_sep <- function(lvls) {
    if (!is.null(pal) && length(pal) > 0L) {
      jaspGraphsNg::vl_scale(domain = as.list(lvls), range = as.list(rep_len(pal, max(1L, length(lvls)))))
    } else {
      jaspGraphsNg::waiver()
    }
  }

  if (!isTRUE(is_numeric_var)) {
    raw_lvls <- if (!is.null(levels_order) && length(levels_order) > 0L) as.character(levels_order) else jaspNg::jasp_factor_levels(raw_vec)
    vals <- as.character(raw_vec)
    ok <- !is.na(vals) & nzchar(vals)
    if (has_sep) {
      sep_lvls_full <- if (!is.null(sep_order) && length(sep_order) > 0L) as.character(sep_order) else jaspNg::jasp_factor_levels(sep_vec)
      sv <- as.character(sep_vec)
      ok <- ok & !is.na(sv) & nzchar(sv)
      sv <- sv[ok]
    }
    vals <- vals[ok]
    if (length(vals) < 2L) return(NULL)
    order_lvls <- c(intersect(raw_lvls, unique(vals)), setdiff(unique(vals), raw_lvls))
    y_title <- switch(as.character(cat_type),
      condProp = "Conditional proportion",
      prop     = "Proportion",
      "Counts"
    )
    if (has_sep) {
      sep_lvls <- c(intersect(sep_lvls_full, unique(sv)), setdiff(unique(sv), sep_lvls_full))
      rows <- list()
      grand <- max(1L, length(vals))
      for (lv in order_lvls) {
        row_tot <- max(1L, sum(vals == lv))
        for (sl in sep_lvls) {
          c_ij <- sum(vals == lv & sv == sl)
          yv <- switch(as.character(cat_type),
            condProp = c_ij / row_tot,
            prop     = c_ij / grand,
            as.numeric(c_ij)
          )
          rows[[length(rows) + 1L]] <- data.frame(category = lv, sep = sl, y = yv, stringsAsFactors = FALSE)
        }
      }
      df <- do.call(rbind, rows)
      return(
        jaspGraphsNg::vl_chart(df) |>
          jaspGraphsNg::vl_mark_bar(stroke = "#1e293b", strokeWidth = 0.5) |>
          jaspGraphsNg::vl_encode(
            x       = jaspGraphsNg::vl_n("category", title = label, sort = order_lvls),
            xOffset = jaspGraphsNg::vl_n("sep", sort = sep_lvls),
            y       = jaspGraphsNg::vl_q("y", title = y_title),
            color   = jaspGraphsNg::vl_n("sep", title = sep_title, sort = sep_lvls, scale = color_scale_sep(sep_lvls)),
            tooltip = list(
              jaspGraphsNg::vl_tooltip("category:N", title = label),
              jaspGraphsNg::vl_tooltip("sep:N", title = sep_title),
              jaspGraphsNg::vl_tooltip("y:Q", format = if (identical(cat_type, "count")) ".0f" else ".3f", title = y_title)
            )
          ) |>
          jaspGraphsNg::vl_properties(width = 480L, height = 320L)
      )
    }
    tbl <- table(factor(vals, levels = order_lvls))
    grand <- max(1L, length(vals))
    df <- data.frame(
      category = names(tbl),
      y = if (identical(cat_type, "count")) as.numeric(tbl) else as.numeric(tbl) / grand,
      stringsAsFactors = FALSE
    )
    return(
      jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_bar(opacity = 0.85, stroke = "#1e293b", strokeWidth = 0.5) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_n("category", title = label, sort = order_lvls),
          y = jaspGraphsNg::vl_q("y", title = y_title),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("category:N", title = label),
            jaspGraphsNg::vl_tooltip("y:Q", format = if (identical(cat_type, "count")) ".0f" else ".3f", title = y_title)
          )
        ) |>
        jaspGraphsNg::vl_properties(width = 480L, height = 320L)
    )
  }

  # Scale variable
  x <- suppressWarnings(as.numeric(raw_vec))
  ok <- is.finite(x)
  if (has_sep) {
    sep_lvls_full <- if (!is.null(sep_order) && length(sep_order) > 0L) as.character(sep_order) else jaspNg::jasp_factor_levels(sep_vec)
    sv <- as.character(sep_vec)
    ok <- ok & !is.na(sv) & nzchar(sv)
    sv <- sv[ok]
  }
  x <- x[ok]
  if (length(x) < 2L) return(NULL)

  if (identical(scale_type, "density")) {
    sep_lvls <- if (has_sep) c(intersect(sep_lvls_full, unique(sv)), setdiff(unique(sv), sep_lvls_full)) else "__all__"
    dfs <- list()
    for (sl in sep_lvls) {
      sub <- if (has_sep) x[sv == sl] else x
      if (length(sub) < 2L || stats::sd(sub) == 0) next
      d <- stats::density(sub, n = 200L)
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

  sep_lvls <- c(intersect(sep_lvls_full, unique(sv)), setdiff(unique(sv), sep_lvls_full))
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
    jaspGraphsNg::vl_mark_bar(opacity = bar_op, stroke = "#1e293b", strokeWidth = 0.5) |>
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
  lvls <- if (!is.null(levels_order) && length(levels_order) > 0L) as.character(levels_order) else jaspNg::jasp_factor_levels(raw_vec)
  vals <- as.character(raw_vec[!is.na(raw_vec) & nzchar(as.character(raw_vec))])
  if (length(vals) == 0L) return(NULL)
  ord_lvls <- c(intersect(lvls, unique(vals)), setdiff(unique(vals), lvls))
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
    cv <- suppressWarnings(as.numeric(count_vec))
    ok <- ok & is.finite(cv) & cv >= 0
    if (sum(ok) == 0L) return(NULL)
    agg <- tapply(cv[ok], vals[ok], sum)
    tbl <- sort(agg, decreasing = TRUE)
  } else {
    vals <- vals[ok]
    if (length(vals) == 0L) return(NULL)
    tbl <- sort(table(vals), decreasing = TRUE)
  }
  cnts <- as.numeric(tbl)
  tot <- sum(cnts)
  if (!is.finite(tot) || tot <= 0) return(NULL)
  ordered_cats <- names(tbl)
  n_cats <- length(ordered_cats)
  cum_pct <- 100.0 * cumsum(cnts) / tot
  idx_vals <- as.numeric(seq.int(0L, n_cats - 1L))
  line_idx <- idx_vals + (if (isTRUE(shift_line)) 0.45 else 0.0)
  df <- data.frame(
    idx      = idx_vals,
    line_idx = line_idx,
    category = ordered_cats,
    count    = cnts,
    cum_pct  = cum_pct,
    stringsAsFactors = FALSE
  )

  tick_vals <- seq.int(0L, n_cats - 1L)
  label_expr <- paste(
    vapply(seq_len(n_cats), function(i) {
      sprintf("(datum.value == %d ? %s : '')", i - 1L, jsonlite::toJSON(ordered_cats[i], auto_unbox = TRUE))
    }, character(1L)),
    collapse = " || "
  )
  x_axis <- jaspGraphsNg::vl_axis(
    values = tick_vals, labelExpr = label_expr,
    labelAngle = if (isTRUE(tilt_labels)) -45 else 0,
    grid = FALSE, title = label
  )
  x_scale <- jaspGraphsNg::vl_scale(domain = c(-0.5, n_cats - 0.5))
  bar_w <- max(10L, as.integer(floor(480 * 0.72 / max(1L, n_cats))))

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(width = bar_w, opacity = 0.78, stroke = "#1e293b") |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("idx", axis = x_axis, scale = x_scale),
      y = jaspGraphsNg::vl_q(
        "count", title = "Counts",
        scale = jaspGraphsNg::vl_scale(domain = c(0, if (isTRUE(shift_line)) tot else max(cnts) * 1.05))
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Count"),
        jaspGraphsNg::vl_tooltip("cum_pct:Q", format = ".1f", title = "Cumulative (%)")
      )
    )

  pct_scale <- jaspGraphsNg::vl_scale(domain = c(0, 100))
  cum_line <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = "#0f172a") |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("line_idx", scale = x_scale),
      y = jaspGraphsNg::vl_q("cum_pct", title = "Percentage (%)", axis = jaspGraphsNg::vl_axis(orient = "right"), scale = pct_scale)
    )
  cum_pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_circle(size = 55, color = "#2563eb") |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("line_idx", scale = x_scale),
      y = jaspGraphsNg::vl_q("cum_pct", scale = pct_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("cum_pct:Q", format = ".1f", title = "Cumulative (%)")
      )
    )
  pct_layers <- list(cum_line, cum_pts)

  if (isTRUE(show_rule)) {
    target <- 100.0 * .norm_ci_d(rule_ci)
    k_hit <- which(cum_pct >= target)
    k <- if (length(k_hit) > 0L) k_hit[1L] else n_cats
    if (k == 1L) {
      x_pos <- if (isTRUE(shift_line)) 0.45 else 0.0
    } else {
      p0 <- cum_pct[k - 1L]; p1 <- cum_pct[k]
      frac <- (target - p0) / max(p1 - p0, 1e-12)
      x_pos <- (k - 2L) + frac + (if (isTRUE(shift_line)) 0.45 else 0.0)
    }
    v_df <- data.frame(x = c(x_pos, x_pos), y = c(0.0, target))
    h_df <- data.frame(x = c(x_pos, n_cats - 0.5), y = c(target, target))
    pct_layers[[length(pct_layers) + 1L]] <- jaspGraphsNg::vl_chart(v_df) |>
      jaspGraphsNg::vl_mark_line(strokeDash = c(5, 4), strokeWidth = 1.8, color = "#ea580c") |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", scale = x_scale), y = jaspGraphsNg::vl_q("y", scale = pct_scale))
    pct_layers[[length(pct_layers) + 1L]] <- jaspGraphsNg::vl_chart(h_df) |>
      jaspGraphsNg::vl_mark_line(strokeDash = c(5, 4), strokeWidth = 1.8, color = "#ea580c") |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", scale = x_scale), y = jaspGraphsNg::vl_q("y", scale = pct_scale))
  }

  right_group <- jaspGraphsNg::vl_layer(pct_layers)
  jaspGraphsNg::vl_layer(list(bars, right_group)) |>
    jaspGraphsNg::vl_resolve_scale(y = "independent") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 340L)
}

.plot_dot <- function(raw_vec, label, is_numeric_var = TRUE, row_ids = NULL, levels_order = NULL) {
  rids <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length(raw_vec) - 1L)
  if (isTRUE(is_numeric_var)) {
    x <- suppressWarnings(as.numeric(raw_vec))
    ok <- is.finite(x)
    x <- x[ok]; rids <- rids[ok]
    if (length(x) < 1L) return(NULL)
    lo <- min(x); hi <- max(x)
    n_bins <- min(30L, max(5L, as.integer(round(sqrt(length(x))))))
    if (lo == hi) {
      bcenters <- rep(lo, length(x))
    } else {
      edges <- seq(lo, hi, length.out = n_bins + 1L)
      idx <- pmin(pmax(findInterval(x, edges, rightmost.closed = TRUE), 1L), n_bins)
      mids <- 0.5 * (edges[-length(edges)] + edges[-1L])
      bcenters <- mids[idx]
    }
    stack_pos <- integer(length(x))
    cnt_env <- new.env(hash = TRUE, parent = emptyenv())
    for (i in seq_along(x)) {
      key <- sprintf("%.12g", bcenters[i])
      cval <- if (exists(key, envir = cnt_env, inherits = FALSE)) get(key, envir = cnt_env) + 1L else 1L
      assign(key, cval, envir = cnt_env)
      stack_pos[i] <- cval
    }
    df <- data.frame(`_row_id` = rids, x = bcenters, value = x, stack = stack_pos, check.names = FALSE)
    return(
      jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_circle(stroke = "#0f172a", strokeWidth = 0.5) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_q("x", title = label, scale = jaspGraphsNg::vl_scale(zero = FALSE)),
          y = jaspGraphsNg::vl_q("stack", title = NULL, axis = jaspGraphsNg::vl_axis(labels = FALSE, ticks = FALSE, grid = FALSE)),
          opacity = jaspGraphsNg::vl_cond("jasp_select", 0.90, 0.25),
          size    = jaspGraphsNg::vl_cond("jasp_select", 70, 44),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
            jaspGraphsNg::vl_tooltip("value:Q", format = ".3f", title = label)
          )
        ) |>
        jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE)) |>
        jaspGraphsNg::vl_properties(width = 460L, height = 300L)
    )
  }

  lvls <- if (!is.null(levels_order) && length(levels_order) > 0L) as.character(levels_order) else jaspNg::jasp_factor_levels(raw_vec)
  vals <- as.character(raw_vec)
  ok <- !is.na(vals) & nzchar(vals)
  vals <- vals[ok]; rids <- rids[ok]
  if (length(vals) == 0L) return(NULL)
  order_lvls <- c(intersect(lvls, unique(vals)), setdiff(unique(vals), lvls))
  stack_pos <- integer(length(vals))
  cnt_env <- new.env(hash = TRUE, parent = emptyenv())
  for (i in seq_along(vals)) {
    k <- vals[i]
    cval <- if (exists(k, envir = cnt_env, inherits = FALSE)) get(k, envir = cnt_env) + 1L else 1L
    assign(k, cval, envir = cnt_env)
    stack_pos[i] <- cval
  }
  df <- data.frame(`_row_id` = rids, category = vals, stack = stack_pos, check.names = FALSE, stringsAsFactors = FALSE)
  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_circle(stroke = "#0f172a", strokeWidth = 0.5) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_n("category", title = label, sort = order_lvls),
      y = jaspGraphsNg::vl_q("stack", title = NULL, axis = jaspGraphsNg::vl_axis(labels = FALSE, ticks = FALSE, grid = FALSE)),
      opacity = jaspGraphsNg::vl_cond("jasp_select", 0.90, 0.25),
      size    = jaspGraphsNg::vl_cond("jasp_select", 70, 44),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
        jaspGraphsNg::vl_tooltip("category:N", title = label)
      )
    ) |>
    jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE)) |>
    jaspGraphsNg::vl_properties(width = 460L, height = 300L)
}

.plot_likert <- function(df, vars, labels, levels_map = NULL,
                         font_size_opt = "normal",
                         assume_same_level = FALSE,
                         color_palette = NULL) {
  items_vec <- character(0)
  cats_vec <- character(0)
  pcts_vec <- numeric(0)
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

  for (i in seq_along(vars)) {
    raw_v <- df[[vars[i]]]
    v <- as.character(raw_v)
    v <- v[!is.na(v) & nzchar(v)]
    if (length(v) == 0L) next
    lvls_i <- if (isTRUE(assume_same_level) && length(all_lvls) > 0L) {
      all_lvls
    } else if (!is.null(levels_map) && vars[i] %in% names(levels_map)) {
      levels_map[[vars[i]]]
    } else {
      jaspNg::jasp_factor_levels(raw_v)
    }
    lvls_use <- c(lvls_i, setdiff(unique(v), lvls_i))
    tbl <- table(factor(v, levels = lvls_use))
    tot <- sum(tbl)
    if (tot <= 0) next
    for (lv in names(tbl)) {
      items_vec <- c(items_vec, labels[i])
      cats_vec  <- c(cats_vec, lv)
      pcts_vec  <- c(pcts_vec, 100.0 * as.numeric(tbl[[lv]]) / tot)
    }
  }
  if (length(items_vec) == 0L) return(NULL)
  if (length(all_lvls) == 0L) all_lvls <- unique(cats_vec)

  h <- max(180L, as.integer(60L + 56L * length(unique(items_vec))))
  spec <- jaspGraphsNg::jg_likert(
    items          = items_vec,
    categories     = cats_vec,
    percentages    = pcts_vec,
    item_order     = labels,
    category_order = all_lvls,
    color_palette  = color_palette,
    show_labels    = TRUE,
    x_label        = "Percentage",
    y_label        = "",
    width          = 540L,
    height         = h
  )
  spec
}

.plot_heatmap <- function(raw_vec, horiz_vec, vert_vec, val_label, h_label, v_label,
                          is_numeric_var, stat = "mean",
                          val_levels = NULL, h_levels = NULL, v_levels = NULL,
                          display_value = FALSE, show_legend = FALSE,
                          tile_ratio = 1.0, text_rel_size = 1.0,
                          color_palette = "colorblind") {
  h_all <- if (!is.null(h_levels) && length(h_levels) > 0L) as.character(h_levels) else jaspNg::jasp_factor_levels(horiz_vec)
  v_all <- if (!is.null(v_levels) && length(v_levels) > 0L) as.character(v_levels) else jaspNg::jasp_factor_levels(vert_vec)
  hv <- as.character(horiz_vec); vv <- as.character(vert_vec)
  ok <- !is.na(hv) & nzchar(hv) & !is.na(vv) & nzchar(vv)
  if (isTRUE(is_numeric_var)) {
    xv <- suppressWarnings(as.numeric(raw_vec))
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

  hlvls <- c(intersect(h_all, unique(hv)), setdiff(unique(hv), h_all))
  vlvls <- c(intersect(v_all, unique(vv)), setdiff(unique(vv), v_all))

  ratio <- max(0.2, min(5.0, as.numeric(tile_ratio)))
  n_h <- max(1L, length(hlvls)); n_v <- max(1L, length(vlvls))
  base_cell <- 70.0
  w_px <- max(220L, min(640L, as.integer(round(n_h * base_cell * ratio))))
  h_px <- max(180L, min(560L, as.integer(round(n_v * base_cell))))
  fsize <- max(7L, min(24L, as.integer(round(11.0 * as.numeric(text_rel_size)))))

  is_discrete_val <- (!isTRUE(is_numeric_var)) && (!identical(stat, "length"))

  rows <- list()
  for (h in hlvls) {
    for (v in vlvls) {
      sub <- xv[hv == h & vv == v]
      if (length(sub) == 0L) next
      if (is_discrete_val) {
        cval <- if (identical(stat, "identity")) {
          as.character(sub[1L])
        } else {
          .mode_discrete(sub, levels_order = val_ord)$value
        }
        rows[[length(rows) + 1L]] <- data.frame(
          h = h, v = v, val = cval, lbl = cval, stringsAsFactors = FALSE
        )
      } else {
        cell_val <- if (identical(stat, "length")) {
          as.numeric(length(sub))
        } else if (identical(stat, "median")) {
          stats::median(sub)
        } else if (identical(stat, "identity")) {
          sub[1L]
        } else {
          mean(sub)
        }
        lbl_str <- if (identical(stat, "length")) sprintf("%d", as.integer(round(cell_val))) else sprintf("%.2f", cell_val)
        rows[[length(rows) + 1L]] <- data.frame(
          h = h, v = v, val = cell_val, lbl = lbl_str, stringsAsFactors = FALSE
        )
      }
    }
  }
  if (length(rows) == 0L) return(NULL)
  hdf <- do.call(rbind, rows)
  leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = val_label) else NULL

  if (is_discrete_val) {
    val_dom <- c(intersect(val_ord, unique(hdf$val)), setdiff(unique(hdf$val), val_ord))
    pal <- jaspGraphsNg::jg_palette(color_palette)
    c_scale <- if (!is.null(pal) && length(pal) > 0L) {
      jaspGraphsNg::vl_scale(domain = as.list(val_dom), range = as.list(rep_len(pal, max(1L, length(val_dom)))))
    } else {
      jaspGraphsNg::waiver()
    }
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
  } else {
    scheme_name <- switch(as.character(color_palette),
      viridis = "viridis",
      gray    = "greys",
      "blues"
    )
    tiles <- jaspGraphsNg::vl_chart(hdf) |>
      jaspGraphsNg::vl_mark_rect() |>
      jaspGraphsNg::vl_encode(
        x     = jaspGraphsNg::vl_n("h", title = h_label, sort = hlvls),
        y     = jaspGraphsNg::vl_n("v", title = v_label, sort = vlvls),
        color = jaspGraphsNg::vl_q("val", title = val_label, scale = jaspGraphsNg::vl_scale(scheme = scheme_name), legend = leg),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("h:N", title = h_label),
          jaspGraphsNg::vl_tooltip("v:N", title = v_label),
          jaspGraphsNg::vl_tooltip("val:Q", format = ".3f", title = val_label)
        )
      )
  }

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
