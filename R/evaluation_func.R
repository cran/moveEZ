#' Evaluation measures
#'
#' For \code{movefixed}, the function evaluates whether the fixed frame of \code{movefixed()}, where the variable
#' vectors are computed once on all the data, is adequate, or whether a biplot should be constructed for each time
#' slice with \code{movedynamic()} or \code{movegpa()}. A PCA (or CVA) biplot is fitted to each level of the time
#' variable and compared with the biplot of all the data, see Details.
#'
#' This function calculates measures of comparison after generalised orthogonal Procrustes Analysis
#' is performed in \code{movegpa}. Orthogonal Procrustes Analysis is used to compare a target to a testee configuration.
#' The following measures are calculate: Procrustes Statistic (PS), Congruence Coefficient (CC), Absolute Mean Bias (AMB),
#' Mean Bias (MB) and Root Mean Squared Bias (RMSB). The bias measures are computed after each configuration is
#' aligned to the target (rotation, reflection and scaling), so that they do not depend on the orientation of the
#' configuration.
#'
#'
#' @param bp biplot object from \code{moveEZ}
#'
#' @details
#' For \code{movefixed}, the following are computed for each level of the time variable, in the order of its levels:
#' \itemize{
#'   \item the quality of the biplot of that time slice: the proportion of variance explained by its first two
#'     dimensions,
#'   \item the largest principal angle (in degrees) between the two dimensional subspace of the biplot of that time
#'     slice and that of the biplot of all the data. Zero means that the time slice spans the same plane,
#'   \item the loadings of the variables on the first dimension. The sign of each eigenvector is arbitrary, so the
#'     dimensions of each time slice are reflected to point in the same direction as those of the biplot of all the
#'     data (as \code{auto.align} in \code{movedynamic()}) before the loadings are compared.
#' }
#'
#' @returns
#' \item{structure}{For \code{movefixed}, five tables (quality, principal angle, loadings on the first dimension,
#'   axis predictivity and adequacy) for each level of the time variable. All five are shown when it is printed.}
#' \item{var.plot}{For \code{movefixed}, a line plot of the quality of the two dimensional biplot of each time slice
#'   (the proportion of variance explained by its first two dimensions) over time.}
#' \item{angle.plot}{For \code{movefixed}, a line plot of the principal angle with the biplot of all the data over time.}
#' \item{loadings.plot}{For \code{movefixed}, a line plot of the loadings of the variables on the first dimension over time.}
#' \item{eval.tab}{Returns a `knitr_kable` table of the measures of comparison for each level of the time variable compared to the target.}
#' \item{eval.mat}{Returns a tibble of the measures of comparison for each level of the time variable compared to the target.}
#' \item{fit.plot}{Returns a line plot with the fit measures that are bounded between zero and one: PS and CC. A small PS value and large CC value indicate good fit.}
#' \item{bias.plot}{Returns a line plot with bias measures that are unbounded: AMB, MB and RMSB, computed after each configuration is aligned to the target. Small values indicate low bias.}
#'
#' @export
#'
#' @examples
#' data(Africa_climate)
#' data(Africa_climate_target)
#' bp <- biplotEZ::biplot(Africa_climate, scaled = TRUE) |> biplotEZ::PCA()
#' results <- bp |> movegpa(time.var = "Year", group.var = "Region", hulls = TRUE,
#' move = FALSE, target = NULL) |> evaluation()
#' results$eval.tab
#' results$fit.plot
#' results$bias.plot
#'
#' data(Africa_climate)
#' data(Africa_climate_target)
#' bp <- biplotEZ::biplot(Africa_climate, scaled = TRUE) |> biplotEZ::PCA()
#' results <- bp |> movegpa(time.var = "Year", group.var = "Region", hulls = TRUE,
#' move = FALSE, target = Africa_climate_target) |> evaluation()
#' results$eval.tab
#' results$fit.plot
#' results$bias.plot
#'
#' # Should a biplot be constructed for each time slice?
#' bp <- biplotEZ::biplot(Africa_climate, scaled = TRUE) |> biplotEZ::PCA()
#' results <- bp |> movefixed(time.var = "Year", group.var = "Region", hulls = TRUE,
#' move = FALSE) |> evaluation()
#' results$var.plot
#' results$angle.plot
#' results$loadings.plot
#'
evaluation <- function(bp)
{
  if (inherits(bp, "movegpa")){

    time.var <- bp$time.var

    eval.tab <- vector("list", length(bp$coord_set))

    target <- bp$G.target

    OPA_res <- vector("list", length(bp$coord_set))
    for (i in 1:length(bp$coord_set))
    {

      n.Y <- nrow(target)
      p.Y <- ncol(target)
      target <- as.matrix(target)

      testee <- bp$coord_set[[i]]
      n.X <- nrow(testee)
      p.X <- ncol(testee)
      testee <- as.matrix(testee)

      #Orthogonal Procrustes Analysis (OPA)
      C.mat <- t(target)%*%testee
      svd.C <- svd(C.mat)
      A.mat <- svd.C[[3]]%*%t(svd.C[[2]])
      s.fact <- sum(diag(t(target)%*%testee%*%A.mat))/sum(diag(t(testee)%*%testee))

      #translation should be close to zero, since PCA solutions are centred
      b.fact <- as.vector(1/n.Y * t(target - s.fact * testee %*% A.mat)%*%rep(1,n.Y))

      # the testee aligned to the target: fit and bias are both measured on this configuration
      aligned <- s.fact*testee%*%A.mat

      Res.SS <- sum(diag(t(aligned-target)%*%(aligned-target)))

      #OPA_res[[i]] <- list(A.mat, s.fact, b.fact)

      PS <- Res.SS/sum(diag(t(target)%*%target))
      CC <- sum(stats::dist(testee) * stats::dist(target))/(sqrt(sum(stats::dist(testee)^2)) * sqrt(sum(stats::dist(target)^2)))
      # bias is measured after alignment, so that it does not depend on orientation
      RMSB <- ((sum(sum((target-aligned)^2)))/length(aligned))^(0.5)
      MB <- (sum(sum((target-aligned)^1)))/length(aligned)
      AMB <- (sum(sum(abs(target-aligned))))/length(aligned)

      REStable <- data.frame(c(1-PS, CC, AMB, MB, RMSB))
      colnames(REStable) <- paste("Target vs. ",bp$iter_levels[i], sep="")
      rownames(REStable)<- c("1-PS", "CC", "AMB", "MB", "RMSB")

      eval.tab[[i]] <- REStable

    }

    bias_meas <- c("AMB", "MB", "RMSB")
    fit_meas <- c("1-PS", "CC")

    # time on a numeric axis when the levels are numbers (e.g. years), else in the order of the levels
    iter_levels <- as.character(bp$iter_levels)
    order_t <- seq_along(iter_levels)
    time_num <- suppressWarnings(as.numeric(iter_levels))
    numeric_time <- !anyNA(time_num)
    if(!numeric_time) time_num <- order_t
    time_scale <- ggplot2::scale_x_continuous(breaks = if(numeric_time) ggplot2::waiver() else order_t,
                                              labels = if(numeric_time) ggplot2::waiver() else iter_levels)

    eval_df <- do.call(rbind, lapply(order_t, function(i) {
      data.frame(
        Time = time_num[i],
        Measure = rownames(eval.tab[[i]]),
        Value = as.numeric(eval.tab[[i]][,1]),
        row.names = NULL
      )
    }))

    eval.mat <- eval_df |> tidyr::pivot_wider( names_from = Measure, values_from = Value)
    # the levels themselves, not their order, when they are not numbers
    if(!numeric_time) eval.mat$Time <- iter_levels[eval.mat$Time]
    eval.tab <- eval.tab |> purrr::compact() |>
      purrr::map_dfr(~ as.data.frame(t(.x)), .id = NULL) |>
      dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3))) |>
      knitr::kable(align = "c", caption = "Measures of comparison")

    fit.plot <- ggplot() +
      ggplot2::geom_line(data = eval_df |> dplyr::filter(Measure  %in% fit_meas),
                         aes(x = Time, y = Value, color = Measure, group = Measure), linewidth = 1) +
      time_scale +
      labs(x = time.var, y = "Value", title = "Evaluation Metrics over Time") +
      ggplot2::theme_minimal()

    bias.plot <- ggplot() +
      ggplot2::geom_line(data = eval_df |> dplyr::filter(Measure  %in% bias_meas),
                         aes(x = Time, y = Value, color = Measure, group = Measure), linewidth = 1) +
      time_scale +
      labs(x = time.var, y = "Value", title = "Evaluation Metrics over Time") +
      ggplot2::theme_minimal()

    bp$bias.plot <- bias.plot
    bp$fit.plot <- fit.plot
    bp$eval.tab <- eval.tab
    bp$eval.mat <- eval.mat
    #bp$OPA_res <- OPA_res
    bp

  } else if (inherits(bp, "movefixed")) {

    time.var <- bp$time.var
    tvi <- base::which(colnames(bp$raw.X) == time.var)
    gvi <- base::which(colnames(bp$raw.X) == bp$group.var)
    iter_levels <- levels(bp$raw.X[[tvi]])
    is_cva <- inherits(bp, "CVA")

    if(any(table(bp$raw.X[[tvi]]) < 4))
      stop("Number of observations per time slice not enough to construct a biplot for each time slice.")

    # Reference: the biplot of all the data
    V_ref <- if(is_cva) bp$Mr[, 1:2] else bp$Vr[, 1:2]
    Q_ref <- qr.Q(qr(V_ref))
    dim_lab <- if(is_cva) "CV1" else "PC1"

    structure_list <- vector("list", length(iter_levels))
    for (i in seq_along(iter_levels))
    {
      temp <- bp$raw.X[bp$raw.X[[tvi]] == iter_levels[i], ]
      if(is_cva) {
        bp_i <- biplotEZ::biplot(temp, scaled = bp$scaled) |> biplotEZ::CVA(classes = temp[[gvi]]) |> biplotEZ::fit.measures()
        V_i <- bp_i$Mr[, 1:2]
      } else {
        bp_i <- biplotEZ::biplot(temp, scaled = bp$scaled) |> biplotEZ::PCA() |> biplotEZ::fit.measures()
        V_i <- bp_i$Vr[, 1:2]
      }

      # Sign indeterminacy: reflect the dimensions pointing away from the reference.
      # The subspace angle is unaffected, the loadings are.
      V_i <- V_i %*% diag(ifelse(colSums(V_i * V_ref) < 0, -1, 1))

      # largest principal angle between the planes of the time slice and of all the data
      sv <- svd(t(Q_ref) %*% qr.Q(qr(V_i)))$d

      structure_list[[i]] <- data.frame(time = iter_levels[i],
                                        quality = sum(bp_i$eigenvalues[1:2]) / sum(bp_i$eigenvalues),
                                        angle = acos(min(1, max(sv[2], 0))) * 180 / pi,
                                        t(stats::setNames(V_i[, 1], paste0("load1_", colnames(bp$X)))),
                                        t(stats::setNames(bp_i$adequacy, paste0("adequacy_",colnames(bp$X)))),
                                        t(stats::setNames(bp_i$axis.predictivity, paste0("predictivity_",colnames(bp$X)))),
                                        check.names = FALSE)
    }
    structure_df <- do.call(rbind, structure_list)

    # Is the drift monotone? Spearman correlation with the order of the time levels
    order_t <- seq_along(iter_levels)
    drift <- do.call(rbind, lapply(names(structure_df)[-1], function(v) {
      ct <- suppressWarnings(stats::cor.test(order_t, structure_df[[v]], method = "spearman"))
      data.frame(Quantity = v, rho = unname(ct$estimate), p = ct$p.value)
    }))
    # a quantity that is constant over time has no correlation (NA)
    drift$sig <- ifelse(!is.na(drift$p) & drift$p < 0.05, "*", "-")

    # time on a numeric axis when the levels are numbers (e.g. years), else in the order of the levels
    time_num <- suppressWarnings(as.numeric(iter_levels))
    if(anyNA(time_num)) time_num <- order_t
    time_scale <- ggplot2::scale_x_continuous(breaks = if(identical(time_num, order_t)) order_t else ggplot2::waiver(),
                                              labels = if(identical(time_num, order_t)) iter_levels else ggplot2::waiver())
    plot_df <- structure_df
    plot_df$time_num <- time_num

    var.plot <- ggplot(plot_df, aes(x = .data$time_num, y = .data[[names(structure_df)[2]]])) +
      ggplot2::geom_line() +
      geom_point() +
      time_scale +
      labs(x = time.var, y = "Proportion of variance", title = "Biplot Quality") +
      ggplot2::theme_minimal()

    angle.plot <- ggplot(plot_df, aes(x = .data$time_num, y = .data$angle)) +
      ggplot2::geom_line() +
      geom_point() +
      time_scale +
      labs(x = time.var, y = "Principal angle (degrees)",
           title = "Subspace angle vs biplot of all the data") +
      ggplot2::theme_minimal()

    load1_long <- do.call(rbind, lapply(colnames(bp$X), function(v) {
      data.frame(time_num = time_num, variable = v, loading = structure_df[[paste0("load1_", v)]])
    }))

    loadings.plot <- ggplot(load1_long, aes(x = .data$time_num, y = .data$loading, colour = .data$variable)) +
      ggplot2::geom_line() +
      time_scale +
      labs(x = time.var, y = paste(dim_lab, "loading"), title = paste(dim_lab, "loadings"), colour = NULL) +
      ggplot2::theme_minimal()

    adequacy_long <- do.call(rbind, lapply(colnames(bp$X), function(v) {
      data.frame(time_num = time_num, variable = v, adequacy = structure_df[[paste0("adequacy_", v)]])
    }))

    adequacy.plot <- ggplot(adequacy_long, aes(x = .data$time_num, y = .data$adequacy, colour = .data$variable)) +
      ggplot2::geom_line() +
      time_scale +
      labs(x = time.var, y = "adequacy", title = "Adequacy", colour = NULL) +
      ggplot2::theme_minimal()


    predictivity_long <- do.call(rbind, lapply(colnames(bp$X), function(v) {
      data.frame(time_num = time_num, variable = v, predictivity = structure_df[[paste0("predictivity_", v)]])
    }))

    predictivity.plot <- ggplot(predictivity_long, aes(x = .data$time_num, y = .data$predictivity, colour = .data$variable)) +
      ggplot2::geom_line() +
      time_scale +
      labs(x = time.var, y = "predictivity", title = "Predictivity", colour = NULL) +
      ggplot2::theme_minimal()

    # one table per measure, all shown when bp$structure is printed
    vars <- colnames(bp$X)
    sub_tab <- function(prefix) {
      out <- structure_df[, c("time", paste0(prefix, vars)), drop = FALSE]
      names(out) <- c(time.var, vars)
      out
    }
    one_col <- function(col, lab) {
      out <- structure_df[, c("time", col), drop = FALSE]
      names(out) <- c(time.var, lab)
      out
    }
    tabs <- list(one_col("quality", "Quality"),
                 one_col("angle", "Angle"),
                 sub_tab("load1_"),
                 sub_tab("predictivity_"),
                 sub_tab("adequacy_"))
    names(tabs) <- c("Biplot quality",
                     "Principal angle (degrees) vs biplot of all the data",
                     paste(dim_lab, "loadings"),
                     "Axis predictivity",
                     "Adequacy")
    structure.tab <- lapply(seq_along(tabs), function(k)
      knitr::kable(tabs[[k]], digits = 3, align = "c", caption = names(tabs)[k], row.names = FALSE))

    bp$structure <- structure.tab
    bp$var.plot <- var.plot
    bp$angle.plot <- angle.plot
    bp$loadings.plot <- loadings.plot
    bp$adequacy.plot <- adequacy.plot
    bp$predictivity.plot <- predictivity.plot
    #bp$drift.tab <- drift |>
    #  dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3))) |>
    #  knitr::kable(align = "lccc", caption = "Spearman drift test")
    bp

  } else
    print("Evaluation measures can only be applied for movefixed() and movegpa().")

  bp

}

