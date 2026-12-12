# methods of `check_outliers()` that flag values of single variables
.univariate_outlier_methods <- c(
  "zscore",
  "zscore_robust",
  "iqr",
  "ci",
  "eti",
  "hdi",
  "bci"
)


# collects the observations of all variables, with a flag for outliers and the
# label (ID, or row number) used for the outliers
.outlier_violin_data <- function(x) {
  att <- attributes(x)
  raw <- as.data.frame(att$raw_data, stringsAsFactors = FALSE)
  vars <- att$variables
  if (!all(vars %in% names(raw))) {
    if (ncol(raw) != length(vars)) {
      insight::format_error(
        "Could not match the variables of the outlier check to the data."
      )
    }
    names(raw) <- vars
  }

  # grouped data frames store the outliers of each group
  grouped <- isTRUE(att$grouped)
  if (grouped) {
    group_name <- names(att$data)[2]
    group <- as.character(raw[[group_name]])
    # one list per group and method, each with the flagged rows by variable
    methods_list <- unlist(att$outlier_var, recursive = FALSE)
  } else {
    group_name <- NULL
    group <- rep("All data", nrow(raw))
    methods_list <- att$outlier_var
  }

  # rows flagged for each variable, by at least one method
  flagged <- lapply(vars, function(v) {
    rows <- lapply(methods_list, function(m) m[[v]])
    rows <- do.call(rbind, lapply(rows, function(r) {
      if (is.null(r)) {
        return(NULL)
      }
      r[intersect(c("Row", "ID"), names(r))]
    }))
    if (is.null(rows)) {
      return(data.frame(Row = integer(0), Label = character(0), stringsAsFactors = FALSE))
    }
    rows <- rows[!duplicated(rows$Row), , drop = FALSE]
    label <- rows$ID %||% rows$Row
    data.frame(Row = rows$Row, Label = as.character(label), stringsAsFactors = FALSE)
  })
  names(flagged) <- vars

  d <- do.call(rbind, lapply(vars, function(v) {
    out <- data.frame(
      Row = seq_len(nrow(raw)),
      Variable = v,
      Group = group,
      Value = raw[[v]],
      stringsAsFactors = FALSE
    )
    out$Outlier <- out$Row %in% flagged[[v]]$Row
    out$Label <- flagged[[v]]$Label[match(out$Row, flagged[[v]]$Row)]
    out[!is.na(out$Value), , drop = FALSE]
  }))
  d$Variable <- factor(d$Variable, levels = vars)
  d$Group <- factor(d$Group, levels = unique(group))
  attr(d, "group_name") <- group_name
  d
}


.plot_outliers_violin <- function(
  x,
  methods,
  size_text = 3.5,
  size_axis_title = base_size,
  size_title = 12,
  base_size = 10,
  alpha_dot = 0.8,
  show_labels = TRUE,
  theme = NULL,
  colors = c("#3aaf85", "#1b6ca8", "#cd201f"),
  ...
) {
  insight::check_if_installed("ggdist")
  if (!all(methods %in% .univariate_outlier_methods)) {
    insight::format_error(
      paste0(
        "`type = \"violin\"` is only available for univariate outlier methods (",
        toString(paste0("`", .univariate_outlier_methods, "`")),
        ")."
      )
    )
  }

  theme <- .set_default_theme(
    x,
    theme,
    base_size,
    size_axis_title,
    size_title,
    default_theme = theme_lucid()
  )

  d <- .outlier_violin_data(x)
  group_name <- attr(d, "group_name")
  n_group <- nlevels(d$Group)

  # dots are drawn left of the half violin, with a deterministic jitter, so
  # that the labels match the position of the dots
  d$x <- as.numeric(d$Group) -
    0.18 +
    ((rank(d$Value, ties.method = "first") %% 7) - 3) * 0.02
  d$Status <- factor(
    ifelse(d$Outlier, "Outlier", "Non-outlier"),
    levels = c("Non-outlier", "Outlier")
  )

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(x = as.numeric(.data$Group), y = .data$Value)
  ) +
    geom_violinhalf(
      ggplot2::aes(group = .data$Group),
      fill = colors[2],
      colour = NA,
      alpha = 0.4
    ) +
    ggplot2::geom_point(
      ggplot2::aes(x = .data$x, colour = .data$Status),
      alpha = alpha_dot,
      size = 1.5
    ) +
    ggplot2::scale_colour_manual(
      values = c("Non-outlier" = "grey50", Outlier = colors[3]),
      drop = FALSE
    ) +
    ggplot2::scale_x_continuous(
      breaks = seq_len(n_group),
      labels = levels(d$Group)
    ) +
    ggplot2::facet_wrap(ggplot2::vars(.data$Variable), scales = "free_y") +
    ggplot2::labs(x = group_name, y = NULL, colour = NULL) +
    theme

  label_data <- d[d$Outlier, , drop = FALSE]
  if (isTRUE(show_labels) && nrow(label_data) > 0) {
    insight::check_if_installed("ggrepel")
    p <- p +
      ggrepel::geom_text_repel(
        data = label_data,
        ggplot2::aes(x = .data$x, label = .data$Label),
        colour = colors[3],
        size = size_text,
        min.segment.length = 0,
        direction = "y",
        nudge_x = -0.15,
        max.overlaps = Inf,
        show.legend = FALSE
      )
  }
  p
}
