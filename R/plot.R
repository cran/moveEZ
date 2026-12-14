#' @importFrom biplotEZ biplot
#' @export
biplotEZ::biplot

#' @importFrom biplotEZ PCA
#' @export
biplotEZ::PCA

#' @importFrom biplotEZ samples
#' @export
biplotEZ::samples

#' @importFrom biplotEZ axes
#' @export
biplotEZ::axes

#' @importFrom biplotEZ fit.measures
#' @export
biplotEZ::fit.measures

#' @importFrom biplotEZ CVA
#' @export
biplotEZ::CVA

#' movefixed
#'
#' @description Create animated biplots of the samples, with a fixed frame used to visualise the variables.
#'
#' @param bp biplot object from biplotEZ
#' @param time.var name of the time variable, given as a character string. Must be a factor column of the data
#'   supplied to \code{biplot()}; the order of its levels gives the order of the time slices and levels
#'   without observations are dropped. A numeric (e.g. integer year) or character column stops with an
#'   error, see Details.
#' @param group.var name of the group variable, given as a character string. Must be a factor column of the
#'   data supplied to \code{biplot()}.
#' @param move whether to animate (TRUE) or facet (FALSE) samples, according to time.var
#' @param hulls whether to display sample points or convex hulls. A hull requires at least three
#'   non-collinear observations per group per level of \code{time.var}; groups with fewer are
#'   displayed as points instead.
#' @param scale.var scaling the vectors representing the variables
#' @param shadow whether the animation will keep past states (only when hulls = FALSE)
#' @param which integer index into the levels of group.var selecting which groups to display. Default (NULL) shows all groups.
#' @param label.vars character vector of column name(s) used to label sample points, pasted together when more than one is supplied. Default (NULL) omits point labels.
#'
#' @details
#' \code{time.var} and \code{group.var} must both be factors. \code{biplot()} treats every numeric
#' column as a variable of the biplot, so a time variable stored as a number (e.g. an integer year)
#' has to be converted with \code{factor()} before \code{biplot()} is called, not afterwards.
#'
#' Missing values are handled by \code{biplot()}, which removes every row containing an \code{NA}
#' in any column (including \code{time.var} and \code{group.var}) with a warning. The plot is
#' constructed from the remaining rows.
#'
#' @returns
#' \item{bp}{Returns the elements of the biplot object \code{bp} from \code{biplotEZ}.}
#' \item{plot}{An animated or a facet of biplots based on the dynamic frame.}
#' \item{time.var, group.var}{The names of the time and group variables, used by \code{\link{evaluation}()}.}
#'
#' @aliases moveplot
#' @export
#'
#' @examples
#' data(Africa_climate)
#' bp <- biplot(Africa_climate, scaled = TRUE) |> PCA()
#'
#' # Convex hulls facet plot
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE)
#'
#' # Samples facet plot
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = FALSE, move = FALSE)
#'
#' # Specifying colours with colour palette in biplotEZ
#' \donttest{
#' if(interactive()) {
#' bp <- biplot(Africa_climate, scaled = TRUE, group.aes = Africa_climate$Region) |>
#' PCA() |> samples(col = RColorBrewer::brewer.pal(10, "Paired"))
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE)}}
#'
#' # Specifying plotting characters for grouping variable in biplotEZ
#' \donttest{
#' if(interactive()) {
#' bp <- biplot(Africa_climate, scaled = TRUE, group.aes = Africa_climate$Region) |>
#' PCA() |> samples(pch = c(19, 21, 3))
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = FALSE, move = FALSE)}}
#'
#' # Specifying opacity of plotting characters and size of variable lables
#' \donttest{
#' if(interactive()) {
#' bp <- biplot(Africa_climate, scaled = TRUE, group.aes = Africa_climate$Region) |>
#' PCA() |> samples(opacity = 0.4) |> axes(label.cex = 1.2)
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = FALSE, move = FALSE)}}
#'
#' # Specifying colours manually in biplotEZ
#' \donttest{
#' if(interactive()) {
#' bp <- biplot(Africa_climate, scaled = TRUE, group.aes = Africa_climate$Region) |>
#' PCA() |> samples(col = c("firebrick4", "indianred3", "tomato", "sandybrown",
#'  "khaki1", "palegreen1", "darkseagreen2", "mediumaquamarine", "deepskyblue4", "mediumpurple4"))
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE)}}
#'
#' # Extracting measures of fit of PCA
#' bp <- biplot(Africa_climate, scaled = TRUE) |> PCA() |> fit.measures()
#' bp <- bp |> movefixed(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE)
#' bp$quality
#' bp$axis.predictivity
#'
#' # Convex hulls move plot
#' \donttest{
#' if(interactive()) {
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = TRUE, move = TRUE)}}
#'
#' # Samples move plot with shadows
#' \donttest{
#' if(interactive()) {
#' bp |> movefixed(time.var = "Year", group.var = "Region", hulls = FALSE, move = TRUE, shadow = TRUE)}}
#'
#' # CVA biplot
#' bp <- biplot(Africa_climate, scaled = TRUE) |> CVA(class = Africa_climate$Region)
#' bp <- bp |> movedynamic(group.var = "Region", time.var = "Year", move = FALSE)
#'
#' # Extracting measures of fit of CVA
#' bp <- biplot(Africa_climate, scaled = TRUE) |>
#'   CVA(classes = Africa_climate$Region) |> fit.measures()
#' bp <- bp |> moveplot(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE)
#' bp$quality
#' bp$axis.predictivity
#' bp$within.class.axis.predictivity
#' bp$within.class.sample.predictivity
movefixed <- function(bp, time.var, group.var, move = TRUE, hulls = TRUE,
                    scale.var = 5, shadow = FALSE, which = NULL, label.vars = NULL)
{

  bp <- check_vars_moveEZ(bp, time.var, group.var)

  if(!is.null(group.var)) bp$group.aes <- bp$raw.X[,base::which(colnames(bp$raw.X) == group.var)] else
    bp$group.aes = NULL

  tvi <- base::which(colnames(bp$raw.X) == time.var)
  gvi <- base::which(colnames(bp$raw.X) == group.var)

  iterations <- nlevels(bp$raw.X[[tvi]])
  iter_levels <- levels(bp$raw.X[[tvi]])

  group_levels_all <- levels(bp$raw.X[[gvi]])

  # which: integer index into group_levels_all selecting groups to display.
  # Default (NULL) shows all groups.  All internal which() calls use
  # base::which() to avoid shadowing this argument.
  if(is.null(which)) which <- seq_along(group_levels_all)
  group_levels <- group_levels_all[which]

  # Group colours

  #biplotEZ default colour palette
  EZcols <- c("#0000FFFF", "#00FF00FF", "#FFD700FF", "#00FFFFFF", "#FF00FFFF",
              "#000000FF", "#FF0000FF", "#BEBEBEFF", "#A020F0FF", "#FA8072FF")

  if(is.null(bp$samples))
  { #biplotEZ::samples() not utilised
    samp_pch <- c(rep(19,bp$n))
    samp_opac <- 0.8
    group_palette <- stats::setNames(scales::hue_pal()(length(group_levels)), group_levels)
  } else {
    samp_pch <- c(rep(bp$samples$pch, length(group_levels)))
    samp_opac <- bp$samples$opacity
    if(length(bp$samples$col) == 1 | (sum(bp$samples$col == grDevices::adjustcolor(EZcols[1:length(group_levels_all)], samp_opac)) == length(group_levels_all))) {
      group_palette <- stats::setNames(scales::hue_pal()(length(group_levels)), group_levels)}
    else  group_palette <- stats::setNames(bp$samples$col[which], group_levels)
  }

  # Samples
  Z <- bp$Z
  Z <- suppressMessages(dplyr::bind_cols(Z, bp$Xcat))
  colnames(Z)[1:2] <- c("V1","V2")
  Z_tbl <- dplyr::as_tibble(Z)

  # Filter rows to the selected groups
  Z_tbl <- dplyr::filter(Z_tbl, .data[[group.var]] %in% group_levels)
  Z_tbl[[group.var]] <- factor(Z_tbl[[group.var]], levels = group_levels)

  # pre-compute label column: paste one or more label.vars together
  if(!is.null(label.vars))
    Z_tbl$.label <- apply(Z_tbl[, label.vars, drop = FALSE], 1, paste, collapse = ":")

  # Group means for CVA | per time slice
  Zmeans_tbl <- Z_tbl |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(time.var, group.var)))) |>
    dplyr::summarise(
      V1_mean = mean(V1, na.rm = TRUE),
      V2_mean = mean(V2, na.rm = TRUE),
      .groups = "drop"
    )

  # Variables

  #conversion of 1:1.5 between cex of pch base R:ggplot2
  #conversion of 1:2 between cex of text base R:ggplot2
  if(is.null(bp$axes$label.cex) || bp$axes$label.cex[1] == formals(biplotEZ::axes)$label.cex[1]) {
    text_size = 4
  } else {
    text_size <- bp$axes$label.cex[1] * 2
  }

  axes_info <- axes_moveEZ(bp)

  if(inherits(bp, "PCA")) Vr <- bp$Vr
  if(inherits(bp, "CVA")) Vr <- bp$Mr

  colnames(Vr) <- c("V1","V2")
  Vr <- dplyr::as_tibble(Vr)
  Vr_tbl <- Vr |> dplyr::mutate(var = colnames(bp$X)) |>
    dplyr::mutate(slope = sign(axes_info$slope)) |>
    dplyr::mutate(hadj = -slope, vadj = -1)


  # C Hulls for points
  chull_reg <- vector("list", iterations)
  no_hulls <- vector("list", iterations)
  for(i in 1:iterations)
  {
    idx <- base::which(bp$raw.X[[tvi]] == iter_levels[i])
    Y <- Z[idx,]
    chull_iter <- chull_moveEZ(Y, group.var, group_levels)
    chull_reg[[i]] <- chull_iter$hull
    no_hulls[[i]] <- chull_iter$points
  }

  chull_reg <- do.call(rbind,chull_reg)
  chull_reg <- dplyr::as_tibble(chull_reg)
  chull_reg[[group.var]] <- factor(chull_reg[[group.var]], levels = group_levels)

  # Subset of samples for which hulls cannot be constructed
  Z_tbl_sub <- do.call(rbind,no_hulls)

  # Plotting
  # move – TRUE --- Animated sliced Z
  # move – FALSE  --- Facet on sliced Z
  bp$plot <- ggplot() +
    # Axes
    geom_segment(data = Vr_tbl,aes(x=0, y=0, xend = V1*scale.var, yend = V2*scale.var, group = var),
                 arrow = arrow(length = unit(0.1, "inches"))) +
    geom_text(data = Vr_tbl, aes(x=V1*scale.var, y=V2*scale.var,
                                 label = var, hjust = "outward", vjust = "outward", group = var),
              colour = "black", size = text_size) +
    # Sample polygons or points
    {if(hulls){
      list(
        geom_polygon(data = chull_reg,
                     aes(x=V1, y=V2,
                         group = .data[[group.var]],
                         fill = .data[[group.var]]), alpha = 0.5),
        ggplot2::scale_fill_manual(values = group_palette))
    } else {
      list(
        geom_point(data = Z_tbl,
                   aes(x=V1, y=V2,
                       group = .data[[group.var]],
                       fill = .data[[group.var]],
                       colour = .data[[group.var]],
                       shape = .data[[group.var]]),
                   size = 2, alpha = samp_opac),
        ggplot2::scale_colour_manual(values = group_palette),
        ggplot2::scale_fill_manual(values = scales::alpha(group_palette, samp_opac)),
        ggplot2::scale_shape_manual(values = samp_pch))
    }} +
    {if(!is.null(label.vars)){
      geom_text(data = Z_tbl,
                aes(x = V1, y = V2,
                    label = .label,
                    colour = .data[[group.var]]),
                size = 3, vjust = -0.6, show.legend = FALSE)
    }} +
    {if(inherits(bp,"CVA")){
      geom_point(data = Zmeans_tbl,
                 aes(x = V1_mean, y = V2_mean,
                     colour = .data[[group.var]]),
                 size = 3,shape = 15,alpha = 1,show.legend = FALSE)
    }} +
    {if(move) { gganimate::transition_states(.data[[time.var]],
                                             transition_length = 2,
                                             state_length = 1, wrap = FALSE) } else {
                                               facet_wrap(~.data[[time.var]]) }} +
    {if(move) { ggplot2::labs(title = '{time.var}: {closest_state}',x="",y="")}} +
    # Sample points for hulls that cannot be constructed
    {if(hulls & (nrow(Z_tbl_sub) > 0)) {
      list(
        geom_point(data = Z_tbl_sub,
                   aes(x=V1, y=V2,
                       group = .data[[group.var]],
                       fill = .data[[group.var]],
                       colour = .data[[group.var]], shape = .data[[group.var]]),
                   size = 2, alpha = 0.8, show.legend = FALSE),
        ggplot2::scale_colour_manual(values = group_palette, drop = FALSE),
        ggplot2::scale_fill_manual(values = scales::alpha(group_palette, samp_opac), drop = FALSE),
        ggplot2::scale_shape_manual(values = samp_pch, drop = FALSE))
    }} +
    {if(!hulls & shadow) { gganimate::shadow_mark(alpha=0.3) }} +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.2)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.2)) +
    theme_classic() +
    theme(axis.ticks = element_blank(),
          axis.text.x = element_blank(),
          axis.text.y = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          plot.title = ggplot2::element_text(size=30, face ="bold"),
          legend.position = if (length(group_levels) == 1) "none" else "right")

  # time.var and group.var are kept for evaluation()
  bp$time.var <- time.var
  bp$group.var <- group.var
  if(!inherits(bp, "movefixed")) class(bp) <- append(class(bp), "movefixed")

  if(move==TRUE)
    print(gganimate::animate(bp$plot, duration = 15, fps = 10, end_pause = 20)) else
      print(bp$plot)
  bp
}

#' @rdname movefixed
#' @export
moveplot <- movefixed

#' movedynamic
#'
#' @description The samples are animated as in \code{movefixed} with the addition of a dynamic frame to animate the variables.
#'
#' @param bp biplot object from biplotEZ
#' @param time.var name of the time variable, given as a character string. Must be a factor column of the data
#'   supplied to \code{biplot()}; the order of its levels gives the order of the time slices and levels
#'   without observations are dropped. A numeric (e.g. integer year) or character column stops with an
#'   error, see Details.
#' @param group.var name of the group variable, given as a character string. Must be a factor column of the
#'   data supplied to \code{biplot()}.
#' @param move whether to animate (TRUE) or facet (FALSE) samples and variables, according to time.var
#' @param hulls whether to display sample points or convex hulls. A hull requires at least three
#'   non-collinear observations per group per level of \code{time.var}; groups with fewer are
#'   displayed as points instead.
#' @param scale.var scaling the vectors representing the variables
#' @param auto.align whether to align the sign of the biplot vectors of every time slice to the biplot of all the data
#'   (\code{bp}) automatically. Default (TRUE). See Details.
#' @param align.time a vector specifying the levels of time.var for which the biplots should be reflected, to override
#'   \code{auto.align} where it does not give the desired orientation. The reflections are applied after \code{auto.align};
#'   set \code{auto.align = FALSE} to reflect the unaligned biplots instead. Default (NA) reflects none.
#' @param reflect a character vector, of the same length as align.time, specifying the reflection to apply at each corresponding
#'   time point in align.time. One of "x" to reverse the direction of the x-axis (horizontal flip), "y" to reverse the direction
#'   of the y-axis (vertical flip) and "xy" for both. This follows \code{reflect.axis} of \code{biplotEZ::reflect()}. Default (NA)
#'   applies no reflection.
#'
#' @details
#' \code{time.var} and \code{group.var} must both be factors. \code{biplot()} treats every numeric
#' column as a variable of the biplot, so a time variable stored as a number (e.g. an integer year)
#' has to be converted with \code{factor()} before \code{biplot()} is called, not afterwards.
#'
#' The eigenvectors (PCA) or canonical vectors (CVA) of each time slice are only determined up to sign, so
#' the biplot of one time slice can be a reflection of that of the next, which makes comparisons over time
#' meaningless. With \code{auto.align = TRUE} each of the two dimensions of a time slice is reflected
#' whenever its inner product with the corresponding dimension of the biplot of all the data in \code{bp}
#' is negative. Reflections do not change the fit measures.
#'
#' The sign of a dimension is decided by a small inner product when that dimension is nearly orthogonal to
#' the corresponding dimension of \code{bp}, and the automatic alignment may then not give the desired
#' orientation. \code{align.time} and \code{reflect} override it for the given levels of \code{time.var}.
#' Time slices whose dimensions swap order or rotate cannot be aligned by reflections, see
#' \code{\link{movegpa}()} instead.
#'
#' Missing values are handled by \code{biplot()}, which removes every row containing an \code{NA}
#' in any column (including \code{time.var} and \code{group.var}) with a warning. The plot is
#' constructed from the remaining rows.
#'
#' @returns
#' \item{bp}{Returns the elements of the biplot object \code{bp} from \code{biplotEZ}.}
#' \item{plot}{An animated or a facet of biplots based on the dynamic frame.}
#'
#' @export
#'
#' @examples
#' data(Africa_climate)
#' bp <- biplot(Africa_climate, scaled = TRUE) |> PCA()
#' \donttest{
#' if(interactive()) {
#' bp <- bp |> movedynamic(time.var = "Year", group.var = "Region", hulls = TRUE, move = TRUE)}}
#'
#' # Extracting measures of fit for PCA
#' bp <- bp |> movedynamic(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE)
#'
#' # Manual alignment instead of auto.align, reflect the x-axis at 1950
#' \donttest{
#' bp2 <- biplot(Africa_climate, scaled = TRUE) |> PCA() |>
#'   movedynamic(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE,
#'             auto.align = FALSE, align.time = "1950", reflect = "x")}
#' bp$quality
#' bp$axis.predictivity
#'
#' # Extracting measures of fit for CVA
#' bp <- biplot(Africa_climate) |> CVA(classes = Africa_climate$Region)
#' bp <- bp |> movedynamic(time.var = "Year", group.var = "Region", hulls = TRUE, move = FALSE)
#' bp$quality
#' bp$axis.predictivity
#' bp$within.class.axis.predictivity
#' bp$within.class.sample.predictivity
movedynamic <- function(bp, time.var, group.var, move = TRUE,hulls = TRUE,
                      scale.var = 5, auto.align = TRUE, align.time = NA, reflect = NA)
{

  bp <- check_vars_moveEZ(bp, time.var, group.var)

  if(!is.null(group.var)) bp$group.aes <- bp$raw.X[,which(colnames(bp$raw.X) == group.var)] else
    bp$group.aes = NULL

  tvi <- which(colnames(bp$raw.X) == time.var)
  gvi <- which(colnames(bp$raw.X) == group.var)

  if(any(table(bp$raw.X[[tvi]]) < 4)) stop("Number of observations per time slice not enough to construct a biplot. \n Use moveplot()")

  iterations <- nlevels(bp$raw.X[[tvi]])
  iter_levels <- levels(bp$raw.X[[tvi]])

  group_levels <- levels(bp$raw.X[[gvi]])

  # Group colours

  #biplotEZ default colour palette
  EZcols <- c("#0000FFFF", "#00FF00FF", "#FFD700FF", "#00FFFFFF", "#FF00FFFF",
              "#000000FF", "#FF0000FF", "#BEBEBEFF", "#A020F0FF", "#FA8072FF")

  if(is.null(bp$samples))
  { #biplotEZ::samples() not utilised
    samp_pch <- c(rep(19, bp$n))
    samp_opac <- 0.8
    group_palette <- stats::setNames(scales::hue_pal()(length(group_levels)), group_levels)
  } else {
    samp_opac <- bp$samples$opacity
    samp_pch <- c(rep(bp$samples$pch, length(group_levels)))
    if(length(bp$samples$col) == 1 | (sum(bp$samples$col == grDevices::adjustcolor(EZcols[1:length(group_levels)], bp$samples$opacity)) == length(group_levels)))
    {
      group_palette <- stats::setNames(scales::hue_pal()(length(group_levels)), group_levels)
    } else {
      group_palette <- bp$samples$col}
  }

  # position of each align.time among the time levels, kept in the order supplied to line up with reflect
  if(!all(is.na(align.time)))
  {
    if(!all(align.time %in% iter_levels))
      stop("align.time must contain levels of time.var: ", paste(iter_levels, collapse = ", "), ".")
    if(length(reflect) != length(align.time) || !all(reflect %in% c("x", "y", "xy", "FALSE")))
      stop("reflect must be one of \"x\", \"y\" or \"xy\" for each level in align.time.")
  }
  align_levels <- match(align.time, iter_levels)

  # Reference for auto.align: the biplot of all the data
  V_ref <- if(inherits(bp, "CVA")) bp$Mr else bp$Vr

  # Samples

  Z <- bp$Z
  Z <- suppressMessages(dplyr::bind_cols(Z, bp$Xcat))
  colnames(Z)[1:2] <- c("V1","V2")
  Z_tbl <- dplyr::as_tibble(Z)

  # Basis extraction
  bp_list <- vector("list", iterations)
  axes_info <- vector("list", iterations)
  Z_list <- vector("list", iterations)
  Vr_list <- vector("list", iterations)
  chull_reg <- vector("list", iterations)
  no_hulls <- vector("list", iterations)
  temp_qual <- vector("list", iterations)
  temp_predix <- vector("list", iterations)

  if(class(bp)[2] == "CVA"){
    Zm_list <- vector("list", iterations)
    temp_Wpredix <- vector("list", iterations)   #within.class.axis.predictivity
    temp_Zpredix <- vector("list", iterations)    #within.class.sample.predictivity
    }

  temp_qual <- vector("list", iterations)
  temp_predix <- vector("list", iterations)

  for (i in 1:iterations)
  {
    # Filter data by custom years

    temp <- bp$raw.X |> dplyr::filter(bp$raw.X[[tvi]] == iter_levels[i])

    if(inherits(bp,"PCA")) {
      bp_list[[i]] <- biplotEZ::biplot(temp,scaled=bp$scaled) |> biplotEZ::PCA(group.aes = temp[[gvi]]) |>
        biplotEZ::fit.measures()

      bp_list[[i]]$Vr <- bp_list[[i]]$Vr
      temp_qual[[i]] <- bp_list[[i]]$quality
      temp_predix[[i]] <- bp_list[[i]]$axis.predictivity
    }

    if(inherits(bp,"CVA")) {
      bp_list[[i]] <- biplotEZ::biplot(temp,scaled=bp$scaled) |> biplotEZ::CVA(classes = temp[[gvi]]) |>
        biplotEZ::fit.measures()

      bp_list[[i]]$Vr <- bp_list[[i]]$Mr
      temp_qual[[i]] <- bp_list[[i]]$quality
      temp_predix[[i]] <- bp_list[[i]]$axis.predictivity
      temp_Wpredix[[i]] <- bp_list[[i]]$within.class.axis.predictivity
      temp_Zpredix[[i]] <- bp_list[[i]]$within.class.sample.predictivity
    }

    # Sign indeterminacy: reflect the dimensions pointing away from the reference
    reflect.mat <- diag(2)
    if (auto.align) diag(reflect.mat) <- ifelse(colSums(bp_list[[i]]$Vr * V_ref[, 1:2]) < 0, -1, 1)

    if (i %in% align_levels) {
      if (reflect[which(align_levels == i)] %in% c("x", "xy")) reflect.mat[1, 1] <- -reflect.mat[1, 1]
      if (reflect[which(align_levels == i)] %in% c("y", "xy")) reflect.mat[2, 2] <- -reflect.mat[2, 2]
    }

    bp_list[[i]]$Z <- bp_list[[i]]$Z %*% reflect.mat
    bp_list[[i]]$Vr <- bp_list[[i]]$Vr %*% reflect.mat
    bp_list[[i]]$ax.one.unit <- bp_list[[i]]$ax.one.unit %*% reflect.mat
    if(class(bp)[2] == "CVA") bp_list[[i]]$Zmeans <- bp_list[[i]]$Zmeans %*% reflect.mat

    # Fit measures
    names(temp_qual) <- levels(bp$raw.X[[tvi]])
    names(temp_predix) <- levels(bp$raw.X[[tvi]])

      bp$axis.predictivity <-  temp_predix |> purrr::compact() |>
        purrr::map_dfr(~ as.data.frame(t(.x)), .id = "Time slice") |>
        dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3))) |>
        knitr::kable(align = "c", caption = "Axis predictivities per time slice")

      bp$quality <-  temp_qual |> purrr::compact() |>
        purrr::map_dfr(~ data.frame(Quality =.x), .id = "Time slice") |>
        dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3))) |>
        knitr::kable(align = "c", caption = "Biplot qualities per time slice")

      if(class(bp)[2]=="CVA"){
        names(temp_Wpredix) <- levels(bp$raw.X[[tvi]])
        names(temp_Zpredix) <- levels(bp$raw.X[[tvi]])

        bp$within.class.axis.predictivity <- temp_Wpredix |> purrr::compact() |>
          purrr::map_dfr(~ as.data.frame(t(.x)), .id = "Time slice") |>
          dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3))) |>
          knitr::kable(align = "c", caption = "Class axis predictivities per time slice")

        bp$within.class.sample.predictivity <- temp_Zpredix
      }

    colnames(bp_list[[i]]$Z) <- c("V1","V2")
    Z_list[[i]] <- dplyr::as_tibble(bp_list[[i]]$Z)
    Z_list[[i]] <- suppressMessages(dplyr::bind_cols(Z_list[[i]], bp_list[[i]]$Xcat))

    if(class(bp)[2] == "CVA")
    {
      colnames(bp_list[[i]]$Zmeans) <- c("V1","V2")
      Zm_list[[i]] <- dplyr::as_tibble(bp_list[[i]]$Zmeans)
      Zm_list[[i]] <- suppressMessages(dplyr::bind_cols(Zm_list[[i]], time.var = iter_levels[i], group_levels))
    }

    # Variables

    if(is.null(bp$axes$label.cex) || bp$axes$label.cex[1] == formals(biplotEZ::axes)$label.cex[1]) {
      text_size = 4
    } else {
      text_size <- bp$axes$label.cex[1] * 2
    }

    axes_info[[i]] <- axes_moveEZ(bp_list[[i]])
    colnames(bp_list[[i]]$Vr) <- c("V1","V2")
    Vr_list[[i]] <- dplyr::as_tibble(bp_list[[i]]$Vr)
    Vr_list[[i]] <- Vr_list[[i]] |> dplyr::mutate(var = colnames(bp$X)) |>
      dplyr::mutate(slope = sign(axes_info[[i]]$slope)) |>
      dplyr::mutate(hadj = -slope, vadj = -1) |>
      dplyr::mutate(time.var = iter_levels[i]) |>
      dplyr::mutate(time.var = as.factor(time.var))


    #idx <- which(temp[[tvi]] == iter_levels[i])
    Y <- Z_list[[i]] #[idx,]
    chull_iter <- chull_moveEZ(Y, group.var, group_levels)
    chull_reg[[i]] <- chull_iter$hull
    no_hulls[[i]] <- chull_iter$points

  }

  Z_tbl <- do.call(rbind,Z_list)
  Vr_tbl <- do.call(rbind,Vr_list)
  names(Vr_tbl)[7] <- time.var
  if(class(bp)[2] == "CVA") {
    Zm_tbl <- do.call(rbind,Zm_list)
  names(Zm_tbl)[3] <- time.var
  names(Zm_tbl)[4] <- group.var }

  chull_reg <- do.call(rbind,chull_reg)
  chull_reg <- dplyr::as_tibble(chull_reg)

  # Subset of samples for which hulls cannot be constructed
  Z_tbl_sub <- do.call(rbind,no_hulls)

  # Plotting

  # Move – TRUE Animated separate Z,V
  # Move – FALSE Facet separate Z,V
  if(move==TRUE)
  {
    bp$plot <- ggplot() +
      # Axes
      geom_segment(data = Vr_tbl, aes(x=0, y=0, xend = V1*scale.var, yend = V2*scale.var, group = var),
                   arrow = arrow(length = unit(0.1, "inches"))) +
      geom_text(data = Vr_tbl, aes(x=V1*scale.var, y=V2*scale.var,
                                   label = var, hjust = "outward", vjust = "outward", group = var),
                colour = "black", size = text_size) +
      gganimate::transition_states(.data[[time.var]],
                                   transition_length = 2, state_length = 1, wrap = FALSE) +
      # Sample polygons or points
      {if(hulls){
        list(
          geom_polygon(data = chull_reg, aes(x=V1, y=V2,group = .data[[group.var]],
                                             fill = .data[[group.var]]), alpha = 0.5),
          ggplot2::scale_fill_manual(values = group_palette))
      } else {
        list(
          geom_point(data = Z_tbl, aes(x=V1, y=V2, group = .data[[group.var]],
                                       fill = .data[[group.var]], colour = .data[[group.var]], shape = .data[[group.var]]),
                     size = 2, alpha = samp_opac),
          ggplot2::scale_colour_manual(values = group_palette),
          ggplot2::scale_shape_manual(values = samp_pch),
          ggplot2::scale_fill_manual(values = scales::alpha(group_palette, samp_opac))) #,
        #if(shadow) { gganimate::shadow_mark(alpha=0.3) })
      }} +
      gganimate::transition_states(.data[[time.var]],
                                   transition_length = 2,
                                   state_length = 1, wrap = FALSE) +
      {if(class(bp)[2] == "CVA"){
        geom_point(data = Zm_tbl,
                   aes(x = V1, y = V2, group = .data[[group.var]],
                       colour = .data[[group.var]],fill = .data[[group.var]]),
                   size = 3,shape = 15,alpha = 1,show.legend = FALSE)
      }} +
      # Sample points for hulls that cannot be constructed
      {if(hulls & (nrow(Z_tbl_sub) > 0)) {
        list(
          geom_point(data = Z_tbl_sub,
                     aes(x=V1, y=V2, group = .data[[group.var]],
                         fill = .data[[group.var]], colour = .data[[group.var]], shape = .data[[group.var]]),
                     size = 2, alpha = 0.8, show.legend = FALSE),
          ggplot2::scale_colour_manual(values = group_palette, drop = FALSE),
          ggplot2::scale_shape_manual(values = samp_pch, drop = FALSE))
      }} +
      gganimate::transition_states(.data[[time.var]],
                                   transition_length = 2,
                                   state_length = 1, wrap = FALSE) +
      ggplot2::labs(title = '{time.var}: {closest_state}',x="",y="") +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      theme_classic() +
      theme(axis.ticks = element_blank(),
            axis.text.x = element_blank(),
            axis.text.y = element_blank(),
            axis.title.x = element_blank(),
            axis.title.y = element_blank(),
            plot.title = ggplot2::element_text(size=30,face ="bold"),
            legend.position = if (length(group_levels) == 1) "none" else "right")

  } else {

    bp$plot <- ggplot() +
      # Axes
      geom_segment(data = Vr_tbl, aes(x=0, y=0, xend = V1*scale.var, yend = V2*scale.var, group = var),
                   arrow = arrow(length = unit(0.1, "inches"))) +
      geom_text(data = Vr_tbl, aes(x=V1*scale.var, y=V2*scale.var,
                                   label = var, hjust = "outward", vjust = "outward", group = var),
                colour = "black", size = text_size) +
      # Sample polygons or points
      {if(hulls){
        list(
          geom_polygon(data = chull_reg,
                       aes(x=V1, y=V2, group = .data[[group.var]],
                           fill = .data[[group.var]]), alpha = 0.5),
          ggplot2::scale_fill_manual(values = group_palette))
      } else {
        list(
          geom_point(data = Z_tbl,
                     aes(x=V1, y=V2,
                         group = .data[[group.var]],
                         fill = .data[[group.var]],
                         colour = .data[[group.var]],
                         shape = .data[[group.var]]),
                     size = 2, alpha = samp_opac),
          ggplot2::scale_colour_manual(values = group_palette),
          ggplot2::scale_fill_manual(values = scales::alpha(group_palette, samp_opac)),
          ggplot2::scale_shape_manual(values = samp_pch))
      }} +
      {if(class(bp)[2] == "CVA"){
        geom_point(data = Zm_tbl,
                   aes(x = V1, y = V2, group = .data[[group.var]],
                       colour = .data[[group.var]],fill = .data[[group.var]]),
                   size = 3,shape = 15,alpha = 1,show.legend = FALSE)
      }} +
      # Sample points for hulls that cannot be constructed
      {if(hulls & (nrow(Z_tbl_sub) > 0)) {
        list(
          geom_point(data = Z_tbl_sub,
                     aes(x=V1, y=V2, group = .data[[group.var]],
                         fill = .data[[group.var]], colour = .data[[group.var]], shape = .data[[group.var]]),
                     size = 2, alpha = 0.8, show.legend = FALSE),
          ggplot2::scale_colour_manual(values = group_palette, drop = FALSE),
          ggplot2::scale_shape_manual(values = samp_pch, drop = FALSE))
      }} +
      facet_wrap(~.data[[time.var]]) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      theme_classic() +
      theme(axis.ticks = element_blank(),
            axis.text.x = element_blank(),
            axis.text.y = element_blank(),
            axis.title.x = element_blank(),
            axis.title.y = element_blank(),
            legend.position = if (length(group_levels) == 1) "none" else "right")

  }

  if(move==TRUE)
    print(gganimate::animate(bp$plot,duration = 15,fps=10)) else
      print(bp$plot)
  bp
}

#' @rdname movedynamic
#' @export
moveplot2 <- movedynamic

#' movegpa
#'
#' @description Create animated biplot on samples and variables in a biplot with a given target
#'
#' @param bp biplot object from biplotEZ
#' @param time.var name of the time variable, given as a character string. Must be a factor column of the data
#'   supplied to \code{biplot()}; the order of its levels gives the order of the time slices and levels
#'   without observations are dropped. A numeric (e.g. integer year) or character column stops with an
#'   error, see Details.
#' @param group.var name of the group variable, given as a character string. Must be a factor column of the
#'   data supplied to \code{biplot()}.
#' @param move whether to animate (TRUE) or facet (FALSE) samples and variables, according to time.var
#' @param hulls whether to display sample points or convex hulls. A hull requires at least three
#'   non-collinear observations per group per level of \code{time.var}; groups with fewer are
#'   displayed as points instead.
#' @param scale.var scaling the vectors representing the variables
#' @param target Target data set to which all biplots should be matched consisting of the the same dimensions. If not specified, the centroid of all available biplot sample coordinates from \code{time.var} will be used. Default `NULL`.
#'
#' @details
#' \code{time.var} and \code{group.var} must both be factors. \code{biplot()} treats every numeric
#' column as a variable of the biplot, so a time variable stored as a number (e.g. an integer year)
#' has to be converted with \code{factor()} before \code{biplot()} is called, not afterwards.
#'
#' Missing values are handled by \code{biplot()}, which removes every row containing an \code{NA}
#' in any column (including \code{time.var} and \code{group.var}) with a warning. The plot is
#' constructed from the remaining rows. Since \code{movegpa()} requires the same number of
#' observations at every level of \code{time.var}, removed rows will usually cause it to stop;
#' impute the missing values, or remove the affected samples at every time level, beforehand.
#' The same applies to \code{target}, which may not contain missing values.
#'
#' A biplot of the same type as \code{bp} is fitted to every level of \code{time.var} (and to
#' \code{target}): a PCA biplot for a PCA \code{bp} and a CVA biplot, with \code{group.var} as the
#' classes, for a CVA \code{bp}.
#'
#' The sign of a principal component or canonical variate is arbitrary. When \code{target = NULL}, the dimensions of
#' every time slice are therefore sign-aligned to the biplot of all the data before GPA, as
#' \code{auto.align} does in \code{\link{movedynamic}()}; samples and variables are reflected together.
#' A supplied \code{target} fixes the orientation itself and the time slices are left as they are.
#'
#' @returns
#' \item{bp}{Returns the elements of the biplot object \code{bp} from \code{biplotEZ}.}
#' \item{iter_levels}{The levels of the time variable.}
#' \item{coord_set}{The coordinates of the configurations before applying Generalised Orthogonal Procrustes Analysis
#'   (after the sign alignment when \code{target = NULL}).}
#' \item{GPA_list}{The coordinates of the configurations after applying Generalised Orthogonal Procrustes Analysis.}
#' \item{plot}{An animated or a facet of biplots based on the dynamic frame.}
#' \item{target.plot}{PCA or CVA biplot of the target data set plotted in a separate figure.}
#'
#' @export
#'
#' @examples
#' data(Africa_climate)
#' data(Africa_climate_target)
#' bp <- biplot(Africa_climate, scaled = TRUE) |> PCA()
#' bp |> movegpa(time.var = "Year", group.var = "Region", hulls = TRUE,
#' move = FALSE, target = NULL)
#' \donttest{
#' if(interactive()) {
#' bp |> movegpa(time.var = "Year", group.var = "Region", hulls = TRUE,
#' move = TRUE, target = NULL)}}
#' bp |> movegpa(time.var = "Year", group.var = "Region", hulls = TRUE,
#' move = FALSE, target = Africa_climate_target)
#' # CVA biplot
#' bp <- biplot(Africa_climate, scaled = TRUE) |> CVA(classes = Africa_climate$Region)
#' bp |> movegpa(time.var = "Year", group.var = "Region", hulls = TRUE,
#' move = FALSE, target = NULL)
movegpa <- function(bp, time.var, group.var, move = TRUE, hulls = TRUE,
                      scale.var = 5, target = NULL)
{
  bp <- check_vars_moveEZ(bp, time.var, group.var)

  if(!is.null(group.var)) bp$group.aes <- bp$raw.X[,which(colnames(bp$raw.X) == group.var)] else
    bp$group.aes = NULL

  tvi <- which(colnames(bp$raw.X) == time.var)
  gvi <- which(colnames(bp$raw.X) == group.var)
  tviT <- which(colnames(target) == time.var)
  gviT <- which(colnames(target) == group.var)

  iterations <- nlevels(bp$raw.X[[tvi]])
  iter_levels <- levels(bp$raw.X[[tvi]])

  bp$iter_levels <- iter_levels

  group_levels <- levels(bp$raw.X[[gvi]])

  # Group colours

  #biplotEZ default colour palette
  EZcols <- c("#0000FFFF", "#00FF00FF", "#FFD700FF", "#00FFFFFF", "#FF00FFFF",
              "#000000FF", "#FF0000FF", "#BEBEBEFF", "#A020F0FF", "#FA8072FF")

  if(length(bp$samples$col) == 1 | is.null(bp$samples$col) |
     (sum(bp$samples$col == EZcols[1:length(group_levels)])==length(group_levels))) {
    group_palette <- stats::setNames(scales::hue_pal()(length(group_levels)), group_levels)}
  else group_palette <- bp$samples$col

  # Stop if levels of time.var are unequal, GPA cannot be performed
  if(dplyr::n_distinct(table(bp$raw.X[[tvi]])) != 1)
    stop("To apply GPA, the number of observations per time.var level should be equal.",
         if(length(bp$na.action) > 0) paste0("\n biplot() removed ", length(bp$na.action), " row(s) with missing values, see Details in ?movegpa."))
  if(!is.null(target) && anyNA(target)) stop("Target contains missing values. Remove or impute these first.")

  # Samples
  if(is.null(bp$samples$pch)) samp_pch = c(rep(19,bp$n)) else {
    samp_pch <- bp$samples$pch }
  if(is.null(bp$samples$opacity)) samp_opac = 0.8 else {
    samp_opac <- bp$samples$opacity }

  Z <- bp$Z
  Z <- suppressMessages(dplyr::bind_cols(Z, bp$Xcat))
  colnames(Z)[1:2] <- c("V1","V2")
  Z_tbl <- dplyr::as_tibble(Z)

  # Basis extraction
  bp_list <- vector("list", iterations)
  axes_info <- vector("list", iterations)
  Z_list <- vector("list", iterations)
  Vr_list <- vector("list", iterations)
  chull_reg <- vector("list", iterations)

  for (i in 1:iterations)
  {
    # Filter data by custom years

    temp <- bp$raw.X |> dplyr::filter(bp$raw.X[[tvi]] == iter_levels[i])
    # the same type of biplot as bp; for CVA the canonical vectors (Mr) take the place of Vr
    if(inherits(bp, "CVA")) {
      bp_list[[i]] <- biplotEZ::biplot(temp,scaled=bp$scaled) |> biplotEZ::CVA(classes = temp[[gvi]])
      bp_list[[i]]$Vr <- bp_list[[i]]$Mr
    } else
      bp_list[[i]] <- biplotEZ::biplot(temp,scaled=bp$scaled) |> biplotEZ::PCA(group.aes = temp[[gvi]])
    colnames(bp_list[[i]]$Z) <- c("V1","V2")
    Z_list[[i]] <- dplyr::as_tibble(bp_list[[i]]$Z)
    Z_list[[i]] <- suppressMessages(dplyr::bind_cols(Z_list[[i]], bp_list[[i]]$Xcat))

    colnames(bp_list[[i]]$Vr) <- c("V1","V2")
    Vr_list[[i]] <- dplyr::as_tibble(bp_list[[i]]$Vr)
    Vr_list[[i]] <- Vr_list[[i]] |> dplyr::mutate(var = colnames(bp$X)) |>
      dplyr::mutate(time.var = iter_levels[i])
  }
  Z_tbl <- do.call(rbind,Z_list)
  Vr_tbl <- do.call(rbind,Vr_list)
  names(Vr_tbl)[4] <- time.var #don't want to hard code this

  # GPA preparation

  bp$target <- target #appending original target
  tviGZ <- which(colnames(Z_tbl) == time.var)
  tviGVr <- which(colnames(Vr_tbl) == time.var)

  # creating lists of row combined coordinates (Z and V)
  coord_set <- vector("list", iterations)
  for (i in 1:iterations)
  {
    Z_temp <- Z_tbl |> dplyr::filter(Z_tbl[[tviGZ]] == iter_levels[i])
    Vr_temp <- Vr_tbl |> dplyr::filter(Vr_tbl[[tviGVr]] == iter_levels[i])
    coord_set[[i]] <- dplyr::bind_rows(Z_temp[c("V1","V2")], Vr_temp[c("V1","V2")])
  }

  # Sign indeterminacy: with the group average as target, reflect the dimensions of every time
  # slice pointing away from the biplot of all the data (as auto.align in movedynamic()).
  # Samples and vectors are reflected together. A supplied target fixes the orientation itself.
  if(is.null(target))
  {
    V_ref <- if(inherits(bp, "CVA")) bp$Mr[, 1:2] else bp$Vr[, 1:2]
    for (i in 1:iterations)
    {
      signs <- ifelse(colSums(as.matrix(bp_list[[i]]$Vr[, 1:2]) * V_ref) < 0, -1, 1)
      aligned <- as.matrix(coord_set[[i]]) %*% diag(signs)
      colnames(aligned) <- c("V1","V2")
      coord_set[[i]] <- dplyr::as_tibble(aligned)
    }
  }

  # determine sizes after final coord_set
  Z_split <- nrow(Z_temp)
  Vr_split <- nrow(Vr_temp)
  t_rows <- nrow(coord_set[[1]])

  if(!is.null(target))
  {
    temp <- biplotEZ::biplot(target,scaled=bp$scaled)
    if(inherits(bp, "CVA")) {
      temp <- temp |> biplotEZ::CVA(classes = target[[gviT]])
      temp$Vr <- temp$Mr
    } else temp <- temp |> biplotEZ::PCA(group.aes = target[[gviT]])

    G.target <- rbind(temp$Z, temp$Vr)

    # check that target is the same length as single time slice,
    # since rbind(Z,Vr), both dimensions included
    if(!all(vapply(coord_set, nrow, integer(1))==nrow(G.target)))
      stop("movegpa() can only be performed when the dimensions (rows and columns) of the target matches the dimensions per time slice.")

    GPA.out <- GPAbin::GPA(coord_set, G.target=G.target)

    #printing biplot of target
    bp$target.plot <- biplotEZ::biplot(target,scaled=bp$scaled)
    bp$target.plot <- if(inherits(bp, "CVA")) bp$target.plot |> biplotEZ::CVA(classes = target[[gviT]]) else
      bp$target.plot |> biplotEZ::PCA()
    bp$target.plot <- bp$target.plot |>
      movefixed(time.var = colnames(target)[tviT], group.var = colnames(target)[gviT], move = FALSE, hulls = TRUE)
  } else {
    GPA.out <- GPAbin::GPA(coord_set, G.target=NULL)
  }

  G.target <- GPA.out[[4]] # centroid configuration
  Q.list <- GPA.out[[3]] # rotation matrix
  s.list <- GPA.out[[2]] # scaling factor
  # translation not used, since biplots are centred
  GPA_list <- GPA.out[[1]]

  bp$G.target <- G.target
  bp$coord_set <- coord_set
  bp$GPA_list <- GPA_list
  #added to test JNS
  bp$GPA_scal <- s.list
  bp$GPA_rot <- Q.list

  Z_GPA_list <- vector("list", iterations)
  Vr_GPA_list <- vector("list", iterations)
  chull_reg <- vector("list", iterations)
  no_hulls <- vector("list", iterations)

  # now bind_rows() of Z_GPA_list and Vr_GPA_list and adding columns of Z_tbl and Vr_tbl
  for (i in 1:iterations)
  {
    colnames(GPA_list[[i]]) <- c("V1","V2")
    Z_GPA_list[[i]] <- dplyr::as_tibble(GPA_list[[i]][1:Z_split,])
    Z_GPA_list[[i]] <- suppressMessages(dplyr::bind_cols(Z_GPA_list[[i]], bp_list[[i]]$Xcat))
    Vr_GPA_list[[i]] <- dplyr::as_tibble(GPA_list[[i]][((Z_split+1):t_rows),])
    Vr_GPA_list[[i]] <- Vr_GPA_list[[i]] |> dplyr::mutate(var = colnames(bp$X)) |>
      dplyr::mutate(time.var = iter_levels[i])
    names(Vr_GPA_list[[i]])[4] <- time.var

    Y <- Z_GPA_list[[i]]

    chull_iter <- chull_moveEZ(Y, group.var, group_levels)
    chull_reg[[i]] <- chull_iter$hull
    no_hulls[[i]] <- chull_iter$points

  }

  Z_GPA_tbl <- do.call(rbind,Z_GPA_list)
  Vr_GPA_tbl <- do.call(rbind,Vr_GPA_list)
  chull_reg_GPA <- do.call(rbind,chull_reg)

  # Subset of samples for which hulls cannot be constructed
  Z_GPA_tbl_sub <- do.call(rbind,no_hulls)

  if(is.null(bp$axes$label.cex) || bp$axes$label.cex[1] == formals(biplotEZ::axes)$label.cex[1]) {
    text_size = 4
  } else {
    text_size <- bp$axes$label.cex[1] * 2
  }

  # Plotting

  # Move – TRUE Animated separate Z,V
  # Move – FALSE Facet separate Z,V
  if(move==TRUE)
  {
    bp$plot <- ggplot() +
      # Axes
      geom_segment(data=Vr_GPA_tbl, aes(x=0, y=0, xend=V1*scale.var, yend=V2*scale.var, group=var),
                   arrow=arrow(length=unit(0.1,"inches"))) +
      geom_text(data=Vr_GPA_tbl, aes(x=V1*scale.var, y=V2*scale.var,
                                     label = var,
                                     hjust="outward", vjust="outward",group=var),colour="black",size=text_size) +
      gganimate::transition_states(.data[[time.var]],
                                   transition_length = 2,
                                   state_length = 1, wrap = FALSE) +
      # Sample polygons or points
      {if(hulls){
        list(
        geom_polygon(data = chull_reg_GPA,
                     aes(x=V1, y=V2,group = .data[[group.var]],
                         fill = .data[[group.var]]), alpha=0.5),
        ggplot2::scale_fill_manual(values = group_palette))
      } else {
        list(
        geom_point(data = Z_GPA_tbl,
                   aes(x=V1, y=V2,
                       group = .data[[group.var]],
                       fill =.data[[group.var]],
                       colour = .data[[group.var]]),size=2, alpha=samp_opac),
        ggplot2::scale_colour_manual(values = group_palette))
      }} +
      # Sample points for hulls that cannot be constructed
      {if(hulls & (nrow(Z_GPA_tbl_sub) > 0)) {
        list(
        geom_point(data = Z_GPA_tbl_sub,
                   aes(x=V1, y=V2,
                       group = .data[[group.var]],
                       fill =.data[[group.var]],
                       colour = .data[[group.var]]),size=2, alpha=0.8, show.legend = FALSE),
        ggplot2::scale_colour_manual(values = group_palette, drop = FALSE))
      }} +
      gganimate::transition_states(.data[[time.var]],
                                   transition_length = 2,
                                   state_length = 1, wrap = FALSE) +
      ggplot2::labs(title = '{time.var}: {closest_state}',x="",y="") +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      theme_classic() +
      theme(axis.ticks = element_blank(),
            axis.text.x = element_blank(),
            axis.text.y = element_blank(),
            axis.title.x = element_blank(),
            axis.title.y = element_blank(),
            plot.title = ggplot2::element_text(size=30,face ="bold"),
            legend.position = if (length(group_levels) == 1) "none" else "right")

  } else {

    bp$plot <- ggplot() +
      # Axes
      geom_segment(data=Vr_GPA_tbl,aes(x=0,y=0,xend=V1*scale.var,yend=V2*scale.var,group=var),
                   arrow=arrow(length=unit(0.1,"inches"))) +
      geom_text(data=Vr_GPA_tbl,aes(x=V1*scale.var, y=V2*scale.var,
                                    label = var,
                                    hjust="outward", vjust="outward",group=var),colour="black",size=text_size) +
      # Sample polygons or points
      {if(hulls){
        list(
        geom_polygon(data = chull_reg_GPA,
                     aes(x=V1, y=V2,group = .data[[group.var]],
                         fill = .data[[group.var]]), alpha=0.5),
        ggplot2::scale_fill_manual(values = group_palette))
      } else {
        list(
        geom_point(data = Z_GPA_tbl,
                   aes(x=V1, y=V2,
                       group = .data[[group.var]],
                       fill =.data[[group.var]],
                       colour = .data[[group.var]]),size=2, alpha=samp_opac),
        ggplot2::scale_colour_manual(values = group_palette))
      }} +
      # Sample points for hulls that cannot be constructed
      {if(hulls & (nrow(Z_GPA_tbl_sub) > 0)) {
        list(
        geom_point(data = Z_GPA_tbl_sub,
                   aes(x=V1, y=V2,
                       group = .data[[group.var]],
                       fill =.data[[group.var]],
                       colour = .data[[group.var]]),size=2, alpha=0.8, show.legend = FALSE),
        ggplot2::scale_colour_manual(values = group_palette, drop = FALSE))
      }} +
      facet_wrap(~.data[[time.var]]) +
      #xlim(xlim) +
      #ylim(ylim) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.2)) +
      theme_classic() +
      theme(axis.ticks = element_blank(),
            axis.text.x = element_blank(),
            axis.text.y = element_blank(),
            axis.title.x = element_blank(),
            axis.title.y = element_blank(),
            legend.position = if (length(group_levels) == 1) "none" else "right")
  }

  # time.var and group.var are kept for evaluation()
  bp$time.var <- time.var
  bp$group.var <- group.var

  class(bp) <- append(class(bp), "movegpa")

  if(move==TRUE)
    print(gganimate::animate(bp$plot,duration = 15,fps=10)) else
      print(bp$plot)
  bp
}

#' @rdname movegpa
#' @export
moveplot3 <- movegpa
