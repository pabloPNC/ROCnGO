
add_roi <- function(fpr = NULL, tpr = NULL, show_boundary = TRUE) {

  # ratio validation
  if (is.null(fpr) && is.null(tpr)) {
    cli::cli_abort(
      "At least one of {.arg fpr} or {.arg tpr} must be supplied."
    )
  }

  ratios <- list(fpr = fpr, tpr = tpr)
  invalid_type_ratios <- c()
  invalid_interval_ratios <- c()
  invalid_length_ratios <- c()

  for (ratio in names(ratios)) {

    value <- ratios[[ratio]]

    if (is.null(value)) {
      next
    }

    if (!is.numeric(value)) {
      invalid_type_ratios <- c(invalid_type_ratios, ratio)
    }

    if (!(length(value) %in% c(1, 2))) {
      invalid_length_ratios <- c(invalid_length_ratios, ratio)
    }

    if (!all(is.finite(value) & value >= 0 & value <= 1)) {
      invalid_interval_ratios <- c(invalid_interval_ratios, ratio)
    }
  }

  if (length(invalid_type_ratios) > 0 ||
        length(invalid_interval_ratios) > 0 ||
        length(invalid_length_ratios) > 0) {

    cli::cli_abort(c(
      "Invalid ratios supplied.",
      if (length(invalid_type_ratios) > 0)
        "{.val {invalid_type_ratios}} must be numeric.",
      if (length(invalid_length_ratios) > 0)
        "{.val {invalid_length_ratios}} must be length 1 or 2.",
      if (length(invalid_interval_ratios) > 0)
        "{.val {invalid_interval_ratios}} must contain
        values between 0 and 1."
    ))
  }

  # transform to length two
  if (!is.null(fpr) && length(fpr) == 1) {
    cli::cli_inform(
      "A single {.arg fpr} value was supplied.
      It has been expanded to {.code c(0, fpr)}."
    )
    fpr <- c(0, fpr)
  }

  if (!is.null(tpr) && length(tpr) == 1) {
    cli::cli_inform(
      "A single {.arg tpr} value was supplied.
      It has been expanded to {.code c(tpr, 1)}."
    )
    tpr <- c(tpr, 1)
  }

  # complementary intervals
  fpr_intervals <- if (is.null(fpr)) {
    list(c(0, 1))
  } else {
    list(c(0, fpr[1]), c(fpr[2], 1))
  }

  tpr_intervals <- if (is.null(tpr)) {
    list(c(0, 1))
  } else {
    list(c(0, tpr[1]), c(tpr[2], 1))
  }

  rects <- expand.grid(
    x = seq_along(fpr_intervals),
    y = seq_along(tpr_intervals)
  )

  # calculate polygons
  polygons <- lapply(seq_len(nrow(rects)), function(i) {

    x <- fpr_intervals[[rects$x[i]]]
    y <- tpr_intervals[[rects$y[i]]]

    if (x[1] >= x[2] || y[1] >= y[2]) {
      return(NULL)
    }

    data.frame(
      x = c(x[1], x[2], x[2], x[1]),
      y = c(y[1], y[1], y[2], y[2]),
      group = i
    )

  })

  polygons <- Filter(Negate(is.null), polygons)

  if (length(polygons) == 0) {
    return(NULL)
  }

  # draw layers
  polygons <- do.call(rbind, polygons)

  polygons <- geom_polygon(
    data = polygons,
    mapping = aes(x = x, y = y, group = group),
    inherit.aes = FALSE,
    fill = "grey70",
    alpha = 0.7,
    show.legend = FALSE
  )

  fpr_threshold <- NULL
  tpr_threshold <- NULL

  if (show_boundary) {

    if (!is.null(fpr) && any(fpr > 0 & fpr < 1)) {
      fpr_threshold <- geom_vline(
        xintercept = fpr[fpr > 0 & fpr < 1],
        colour = "black",
        linetype = "dashed",
        linewidth = 0.5
      )
    }

    if (!is.null(tpr) && any(tpr > 0 & tpr < 1)) {
      tpr_threshold <- geom_hline(
        yintercept = tpr[tpr > 0 & tpr < 1],
        colour = "black",
        linetype = "dashed",
        linewidth = 0.5
      )
    }
  }

  list(polygons, fpr_threshold, tpr_threshold)
}
