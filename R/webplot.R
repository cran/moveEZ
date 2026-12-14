#' webplot
#'
#' @description Static summary of \code{movegpa()} in one plot. Each item is drawn
#'   at its position in the target configuration: the centre of its web. An arm
#'   joins the centre to the position of the item at each level of \code{time.var},
#'   after alignment. Short arms show an item that is stable. Long arms show an
#'   item that changes.
#'
#' @param bp object returned by \code{movegpa()}
#' @param item.var optional name of a column that identifies an item in a time slice
#'   (e.g. \code{"Month"}). It gives the centre labels, and \code{which.item} selects
#'   by these labels. If \code{NULL} (default), the label is the level of
#'   \code{group.var}.
#' @param which.group levels of \code{group.var} to display. Default \code{NULL} (all).
#' @param which.item item labels to display. Default \code{NULL} (all). Use it
#'   together with \code{item.var}.
#' @param hulls whether to draw a convex hull around the arm ends of each item
#' @param label.time whether to label each arm end with its level of \code{time.var}
#' @param label.item whether to label each centre with its item label
#'
#' @details
#' An item is one row position in a time slice. \code{movegpa()} matches rows by
#' position: row j of one time slice is fitted to row j of every other time slice.
#' The rows must therefore be in the same order in every time slice. For the
#' \code{Africa_climate} data an item is one Region-Month, and each web has one arm
#' per Year.
#'
#' The three variables have different functions:
#' \itemize{
#'   \item \code{time.var} gives the arms: one arm per level.
#'   \item \code{group.var} gives the colour only.
#'   \item \code{item.var} gives the centre labels only.
#' }
#'
#' The centre of a web is the target used in \code{movegpa()}. With
#' \code{target = NULL}, the target is the centroid: the mean position of the item
#' across the levels of \code{time.var}. With a \code{target} supplied, it is the
#' position of the item in the biplot of the target data.
#'
#' An arm is the distance between an item and the target in the aligned
#' two-dimensional biplots. It is not a distance in the full variable space.
#'
#' The display follows Arnold et al. (2007, Fig. 3) and Coetzer et al. (2014, Fig. 5).
#'
#' @returns The object \code{bp} with these elements added:
#' \item{web.plot}{The ggplot object.}
#' \item{web.data}{One row per item per level of \code{time.var}: aligned coordinates
#'   (V1, V2), target coordinates (G1, G2) and squared arm length (res2).}
#' \item{web.ss.time}{Sum of squared arm lengths per level of \code{time.var}. A large
#'   value shows a time level that is far from the target.}
#' \item{web.ss.item}{Sum of squared arm lengths per item. A large value shows an
#'   item that changes much across the levels of \code{time.var}.}
#'
#' @references
#' Arnold GM, Gower JC, Gardner-Lubbe S, le Roux NJ (2007). Biplots of free-choice
#' profile data in generalized orthogonal Procrustes analysis. Applied Statistics,
#' 56(4), 445-458.
#'
#' Coetzer RLJ, Rossouw RF, le Roux NJ (2014). Reference set selection with generalized
#' orthogonal Procrustes analysis for multivariate statistical process monitoring of
#' multiple production processes. Chemometrics and Intelligent Laboratory Systems,
#' 132, 52-62.
#'
#' @seealso \code{\link{movegpa}}, \code{\link{evaluation}}
#'
#' @export
#'
#' @examples
#' data(Africa_climate)
#' bp <- biplot(Africa_climate, scaled = TRUE) |> PCA()
#' res <- bp |> movegpa(time.var = "Year", group.var = "Region", move = FALSE)
#'
#' # One region: 12 webs (months), 8 arms each (years)
#' res |> webplot(item.var = "Month", which.group = "ARP")
#'
#' # Two regions, two months, with hulls
#' wb <- res |> webplot(item.var = "Month", which.group = c("ARP", "MED"),
#'                      which.item = c("January", "July"), hulls = TRUE)
#' wb$web.ss.time
webplot <- function(bp, item.var = NULL,
                    which.group = NULL, which.item = NULL,
                    hulls = FALSE, label.time = TRUE, label.item = TRUE)
{
  raw <- bp$raw.X
  times <- bp$iter_levels
  time.var <- bp$time.var
  group.var <- bp$group.var

  # 1. Describe the items (the rows of one time slice)
  first <- raw[raw[[time.var]] == times[1], ]
  group <- as.character(first[[group.var]])
  if (is.null(item.var)) {
    label <- group
  } else {
    label <- as.character(interaction(first[item.var], sep = " "))
  }
  n <- length(group)

  # 2. Centres: the average configuration (one point per item)
  G <- as.matrix(bp$G.target)[1:n, 1:2, drop = FALSE]
  centres <- data.frame(item = 1:n, group = group, label = label,
                        G1 = G[, 1], G2 = G[, 2])

  # 3. Arms: a line from each centre to where the item sits at each time
  legs <- NULL
  for (i in seq_along(times)) {
    Z <- as.matrix(bp$GPA_list[[i]])[1:n, 1:2, drop = FALSE]
    legs <- rbind(legs, data.frame(centres, time = times[i],
                                   V1 = Z[, 1], V2 = Z[, 2]))
  }
  legs$time <- factor(legs$time, levels = times)

  # Squared length of each arm
  legs$res2 <- (legs$V1 - legs$G1)^2 + (legs$V2 - legs$G2)^2

  # 4. Residual sums of squares (all items)
  ss.time <- stats::aggregate(res2 ~ time, data = legs, FUN = sum)
  ss.item <- stats::aggregate(res2 ~ item + group + label, data = legs, FUN = sum)
  ss.item <- ss.item[order(ss.item$item), ]
  all_legs <- legs

  # 5. Keep only the groups / items asked for
  if (!is.null(which.group)) {
    legs <- legs[legs$group %in% which.group, ]
    centres <- centres[centres$group %in% which.group, ]
  }
  if (!is.null(which.item)) {
    legs <- legs[legs$label %in% which.item, ]
    centres <- centres[centres$label %in% which.item, ]
  }

  # One fixed colour per group, so colours don't change when filtering
  # Use the colours of the biplot object (biplot() |> samples()), so the web
  # plot matches bp |> plot(); hue palette only when there are no usable colours
  all_groups <- levels(factor(raw[[group.var]]))
  samp_col <- bp$samples$col
  k <- length(all_groups)
  if (is.null(samp_col) || length(samp_col) < k) {
    colours <- stats::setNames(scales::hue_pal()(k), all_groups)
  } else {
    colours <- stats::setNames(samp_col[1:k], all_groups)
  }

  # 6. Plot
  p <- ggplot() +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3)

  if (hulls) {
    hull <- do.call(rbind, lapply(split(legs, legs$item),
                                  function(d) d[grDevices::chull(d$V1, d$V2), ]))
    p <- p +
      ggplot2::geom_polygon(data = hull, aes(x = V1, y = V2, group = item, fill = group),
                   alpha = 0.15) +
      ggplot2::scale_fill_manual(values = colours, name = group.var)
  }

  p <- p +
    ggplot2::geom_segment(data = legs, aes(x = G1, y = G2, xend = V1, yend = V2, colour = group),
                 linewidth = 0.3, alpha = 0.6) +
    ggplot2::geom_point(data = centres, aes(x = G1, y = G2, colour = group), size = 1.5) +
    ggplot2::scale_colour_manual(values = colours, name = group.var)

  if (label.time)
    p <- p + ggplot2::geom_text(data = legs, aes(x = V1, y = V2, label = time, colour = group),
                       size = 2.2, hjust = "outward", vjust = "outward",
                       show.legend = FALSE)
  if (label.item)
    p <- p + ggplot2::geom_text(data = centres, aes(x = G1, y = G2, label = label, colour = group),
                       size = 3, fontface = "bold", vjust = -0.6, show.legend = FALSE)

  p <- p +
    ggplot2::coord_equal() +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_void()

  # 7. Return results
  bp$web.plot <- p
  bp$web.data <- all_legs
  bp$web.ss.time <- ss.time
  bp$web.ss.item <- ss.item
  print(p)
  bp
}
