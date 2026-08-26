moveplot_func <- function(bp, time.var, group.var, which = NULL,
                          group.col = NULL, move = TRUE,
                          hulls = TRUE, scale.var = 5, shadow = FALSE,
                          label.vars = NULL,
                          join.dots = FALSE, close.loop = TRUE)
{
  if (!is.null(group.var))
    bp$group.aes <- bp$raw.X[, base::which(colnames(bp$raw.X) == group.var)] else 
      bp$group.aes <- NULL
    
    tvi         <- base::which(colnames(bp$raw.X) == time.var)
    gvi         <- base::which(colnames(bp$raw.X) == group.var)
    iterations  <- nlevels(bp$raw.X[[tvi]])
    iter_levels <- levels(bp$raw.X[[tvi]])
    group_levels_all <- levels(bp$raw.X[[gvi]])
    group_levels     <- group_levels_all
    
    # which: integer index into group_levels selecting groups to display.
    # Default (NULL) shows all groups.  All internal which() calls use
    # base::which() to avoid shadowing this argument.
    if (is.null(which)) which <- seq_along(group_levels_all)
    group_levels <- group_levels_all[which]
    
    # Point shape and opacity still come from biplotEZ's samples() (or defaults).
    # The group palette defaults to ggplot's standard hue_pal() colours; supply
    # group.col (handled below) to override.
    if (is.null(bp$samples)) {
      samp_pch  <- rep(19, bp$n)
      samp_opac <- 0.8
    } else {
      samp_pch  <- rep(bp$samples$pch, length(group_levels))
      samp_opac <- bp$samples$opacity
    }
    
    group_palette <- stats::setNames(
      scales::hue_pal()(length(group_levels)), group_levels)
    
    # ---- user-supplied group colours -----------------------------------------
    # group.col overrides the default ggplot palette for group.var. Accepts:
    #   * a named vector  -> matched to group levels by name (most robust)
    #   * a single colour -> recycled across all displayed groups
    #   * an unnamed vector of length = total number of group levels
    #                       -> subset by `which` to the displayed groups
    #   * an unnamed vector of length = number of displayed groups
    #                       -> used in the order of group_levels
    # Point shape (pch) and opacity still come from bp$samples / defaults.
    if (!is.null(group.col)) {
      if (!is.null(names(group.col))) {
        group_palette <- group.col[group_levels]
      } else if (length(group.col) == 1L) {
        group_palette <- rep(group.col, length(group_levels))
      } else if (length(group.col) == length(group_levels_all)) {
        group_palette <- group.col[which]
      } else {
        group_palette <- group.col[seq_along(group_levels)]
      }
      group_palette <- stats::setNames(unname(group_palette), group_levels)
      
      if (anyNA(group_palette))
        warning("group.col has no colour for: ",
                paste(group_levels[is.na(group_palette)], collapse = ", "))
    }
    
    Z <- bp$Z
    Z <- suppressMessages(dplyr::bind_cols(Z, bp$Xcat))
    colnames(Z)[1:2] <- c("V1", "V2")
    Z_tbl <- dplyr::as_tibble(Z)
    
    # Filter rows to selected groups; drop unused levels so the palette
    Z_tbl          <- dplyr::filter(Z_tbl, .data[[group.var]] %in% group_levels)
    Z_tbl[[group.var]] <- factor(Z_tbl[[group.var]], levels = group_levels)
    
    # pre-compute label column: paste one or more label.vars together
    if (!is.null(label.vars))
      Z_tbl$.label <- apply(
        Z_tbl[, label.vars, drop = FALSE], 1, paste, collapse = ":")
    
    # Pre-compute path data connecting group.var levels in numeric order
    # (e.g. months 1-12) within each time.var level for the orbit layer.
    if (join.dots) {
      Z_tbl_path <- Z_tbl |>
        dplyr::mutate(.sort_key = suppressWarnings(
          as.numeric(as.character(.data[[group.var]])))) |>
        dplyr::arrange(.data[[time.var]], .sort_key)
      if (close.loop) {
        Z_tbl_path <- Z_tbl_path |>
          dplyr::group_by(.data[[time.var]]) |>
          dplyr::group_modify(~ dplyr::bind_rows(.x, .x[1L, ])) |>
          dplyr::ungroup()
      }
    }
    
    if (is.null(bp$axes$label.cex) ||
        bp$axes$label.cex[1] == formals(biplotEZ::axes)$label.cex[1]) {
      text_size <- 4
    } else {
      text_size <- bp$axes$label.cex[1] * 2
    }
    
    axes_info <- axes_moveEZ(bp)
    Vr <- bp$Vr
    colnames(Vr) <- c("V1", "V2")
    Vr <- dplyr::as_tibble(Vr)
    Vr_tbl <- dplyr::mutate(
      dplyr::mutate(
        dplyr::mutate(Vr, var = colnames(bp$X)),
        slope = sign(axes_info$slope)),
      hadj = -slope, vadj = -1)
    
    # Hull computation iterates only over the selected group_levels
    chull_reg <- vector("list", iterations)
    for (i in seq_len(iterations)) {
      idx <- base::which(bp$raw.X[[tvi]] == iter_levels[i])
      Y   <- Z[idx, ]
      chull_reg_iter <- vector("list", length(group_levels))
      for (j in seq_along(group_levels)) {
        temp <- base::which(Y[[group.var]] == group_levels[j])
        if (length(temp) >= 1)
          chull_reg_iter[[j]] <- Y[temp, ][grDevices::chull(Y[temp, ]), ]
        else
          chull_reg_iter[[j]] <- Y[temp, ]
      }
      chull_reg[[i]] <- do.call(rbind, chull_reg_iter)
    }
    chull_reg <- do.call(rbind, chull_reg)
    chull_reg <- dplyr::as_tibble(chull_reg)
    chull_reg[[group.var]] <- factor(chull_reg[[group.var]], levels = group_levels)
    
    tvi_chull <- base::which(colnames(chull_reg) == time.var)
    no_hulls  <- as.numeric(names(base::which(
      table(chull_reg[[tvi_chull]]) < 4)))
    Z_tbl_sub <- dplyr::filter(Z_tbl, Z_tbl[[tvi_chull]] %in% no_hulls)
    
    bp$plot <- ggplot() +
      geom_segment(data = Vr_tbl,
                   aes(x = 0, y = 0, xend = V1 * scale.var, yend = V2 * scale.var,
                       group = var),
                   arrow = arrow(length = unit(0.1, "inches"))) +
      geom_text(data = Vr_tbl,
                aes(x = V1 * scale.var, y = V2 * scale.var,
                    label = var, hjust = "outward", vjust = "outward",
                    group = var),
                colour = "black", size = text_size) +
      {
        if (join.dots)
          geom_path(data      = Z_tbl_path,
                    aes(x = V1, y = V2, group = 1),   # was group = .data[[time.var]]
                    colour    = "grey40",
                    linewidth = 0.5,
                    alpha     = 0.6)
      } +
      {
        if (hulls) {
          list(
            geom_polygon(data = chull_reg,
                         aes(x = V1, y = V2,
                             group = .data[[group.var]],
                             fill  = .data[[group.var]]),
                         alpha = 0.5),
            ggplot2::scale_fill_manual(values = group_palette,
                                       breaks = group_levels))
        } else {
          list(
            geom_point(data = Z_tbl,
                       aes(x = V1, y = V2,
                           group  = .data[[group.var]],
                           fill   = .data[[group.var]],
                           colour = .data[[group.var]],
                           shape  = .data[[group.var]]),
                       size = 2, alpha = samp_opac),
            ggplot2::scale_colour_manual(values = group_palette,
                                         breaks = group_levels),
            ggplot2::scale_fill_manual(
              values = scales::alpha(group_palette, samp_opac),
              breaks = group_levels),
            ggplot2::scale_shape_manual(values = samp_pch,
                                        breaks = group_levels))
        }
      } +
      {
        if (!is.null(label.vars))
          geom_text(data  = Z_tbl,
                    aes(x      = V1,
                        y      = V2,
                        label  = .label,
                        colour = .data[[group.var]]),
                    size = 3, vjust = -0.6, show.legend = FALSE)
      } +
      {
        if (move) {
          gganimate::transition_states(.data[[time.var]],
                                       transition_length = 2, state_length = 1)
        } else {
          facet_wrap(~.data[[time.var]])
        }
      } +
      {
        if (move)
          ggplot2::labs(title = paste0(time.var, ": {closest_state}"),
                        x = "", y = "")
      } +
      {
        if (hulls && length(no_hulls) > 0) {
          list(
            geom_point(data = Z_tbl_sub,
                       aes(x = V1, y = V2,
                           group  = .data[[group.var]],
                           fill   = .data[[group.var]],
                           colour = .data[[group.var]],
                           shape  = .data[[group.var]]),
                       size = 2, alpha = 0.8, show.legend = FALSE),
            ggplot2::scale_colour_manual(values = group_palette,
                                         breaks = group_levels),
            ggplot2::scale_fill_manual(
              values = scales::alpha(group_palette, samp_opac),
              breaks = group_levels),
            ggplot2::scale_shape_manual(values = samp_pch,
                                        breaks = group_levels))
        }
      } +
      {
        if (!hulls && shadow)
          gganimate::shadow_mark(alpha = 0.3)
      } +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      theme_classic() +
      theme(
        axis.ticks      = element_blank(),
        axis.text.x     = element_blank(),
        axis.text.y     = element_blank(),
        axis.title.x    = element_blank(),
        axis.title.y    = element_blank(),
        plot.title      = ggplot2::element_text(size = 30, face = "bold"),
        legend.position = if (length(group_levels) == 1) "none" else "right"
      )
    
    if (move) {
      anim <- gganimate::animate(bp$plot, duration = 15, fps = 10, end_pause = 20)
      print(anim)
    } else {
      print(bp$plot)
    }

    # Recorded so evaluation_func() can pick up time.var/group.var/which (and
    # the resolved group colours) from a moveplot_func() call it's chained
    # after, the way moveEZ::evaluation() reads its state off moveplot3()
    # rather than needing it passed again.
    bp$time.var <- time.var
    bp$group.var <- group.var
    bp$which <- which
    bp$group.col <- group_palette
    invisible(bp)
}
