# evaluation() only uses the target, the configurations and the time levels
fake_movegpa <- function(target, coord_set)
  structure(list(G.target = target, coord_set = coord_set, iter_levels = as.character(seq_along(coord_set))),
            class = c("biplot", "PCA", "movegpa"))

# measures as plotted, since eval.tab is a formatted table
measures <- function(ev)
{
  df <- rbind(ev$fit.plot$layers[[1]]$data, ev$bias.plot$layers[[1]]$data)
  tab <- tapply(df$Value, list(df$Time, df$Measure), identity)
  tab[, c("1-PS", "CC", "AMB", "MB", "RMSB"), drop = FALSE]
}

set.seed(1)
target <- scale(matrix(rnorm(40), ncol = 2), TRUE, FALSE)
theta <- pi / 3
rotation <- matrix(c(cos(theta), sin(theta), -sin(theta), cos(theta)), 2)

test_that("a configuration identical to the target fits perfectly", {
  ev <- evaluation(fake_movegpa(target, list(target)))
  expect_equal(unname(measures(ev)[1, ]), c(1, 1, 0, 0, 0))
})

test_that("PS and CC are invariant to rotation and scaling of the testee", {
  ev <- evaluation(fake_movegpa(target, list(target %*% rotation, 3 * target %*% rotation)))
  m <- measures(ev)
  expect_equal(unname(m[, "1-PS"]), c(1, 1))
  expect_equal(unname(m[, "CC"]), c(1, 1))
  # after alignment the bias measures are also invariant
  expect_equal(unname(m[, "RMSB"]), c(0, 0))
  expect_equal(unname(m[, "AMB"]), c(0, 0))
})

test_that("an unrelated configuration fits worse than a noisy copy of the target", {
  noisy <- target + matrix(rnorm(40, sd = 0.05), ncol = 2)
  unrelated <- matrix(rnorm(40), ncol = 2)
  m <- measures(evaluation(fake_movegpa(target, list(noisy, unrelated))))
  expect_gt(m[1, "1-PS"], m[2, "1-PS"])
  expect_gt(m[1, "CC"], m[2, "CC"])
  expect_true(all(m[, "1-PS"] >= 0 & m[, "1-PS"] <= 1))
  expect_true(all(m[, "CC"] >= 0 & m[, "CC"] <= 1))
})

test_that("the bias measures pick up a translation of the testee", {
  m <- measures(evaluation(fake_movegpa(target, list(target + 1))))
  # the alignment does not translate, so the shift remains, but the scaling changes its size
  expect_lt(m[1, "MB"], 0)
  expect_gt(m[1, "RMSB"], 0)
})

test_that("a reflected configuration has no bias after alignment", {
  reflected <- target %*% diag(c(-1, 1))
  m <- measures(evaluation(fake_movegpa(target, list(reflected))))
  expect_equal(unname(m[1, c("AMB", "MB", "RMSB")]), c(0, 0, 0))
})

test_that("time levels that are not numbers are kept in the order of the levels", {
  months <- c("January", "February", "March")
  fake <- fake_movegpa(target, list(target, target %*% rotation, target + 1))
  fake$iter_levels <- months
  ev <- evaluation(fake)
  expect_equal(ev$eval.mat$Time, months)
  expect_false(anyNA(ev$eval.mat))
  for(pl in c("fit.plot", "bias.plot"))
  {
    expect_equal(sort(unique(ev[[pl]]$layers[[1]]$data$Time)), 1:3)
    built <- ggplot2::ggplot_build(ev[[pl]])
    expect_equal(built$layout$panel_params[[1]]$x$get_labels(), months)
  }
  # the same measures as with numeric levels
  expect_equal(unname(measures(ev)), unname(measures(evaluation(fake_movegpa(target, fake$coord_set)))))
})

test_that("evaluation adds a table and two plots to a moveplot3 object", {
  climate <- climate_sub()
  bp <- biplot(climate, scaled = TRUE) |> PCA()
  out <- no_plot(moveplot3(bp, time.var = "Year", group.var = "Region", move = FALSE))
  ev <- evaluation(out)
  expect_s3_class(ev, "movegpa")
  expect_s3_class(ev$eval.tab, "knitr_kable")
  expect_s3_class(ev$fit.plot, "ggplot")
  expect_s3_class(ev$bias.plot, "ggplot")
  for(y in levels(climate$Year)) expect_true(any(grepl(paste("Target vs.", y), ev$eval.tab, fixed = TRUE)))
  expect_setequal(ev$fit.plot$layers[[1]]$data$Measure, c("1-PS", "CC"))
  expect_setequal(ev$bias.plot$layers[[1]]$data$Measure, c("AMB", "MB", "RMSB"))
  expect_equal(rownames(measures(ev)), levels(climate$Year))
})

test_that("objects not created by moveplot3 are returned unchanged", {
  bp <- biplot(climate_sub(), scaled = TRUE) |> PCA()
  expect_output(res <- evaluation(bp), "can only be applied for movefixed() and movegpa()", fixed = TRUE)
  expect_identical(res, bp)
})

# time slices of the same latent structure, with the first variable loading less on it at every
# next time level when drift = TRUE
drift_data <- function(drift, n_t = 8, n = 60)
{
  set.seed(2)
  do.call(rbind, lapply(seq_len(n_t), function(t) {
    w1 <- if(drift) cos((t - 1) / (n_t - 1) * pi / 2) else 1
    f <- stats::rnorm(n)
    data.frame(x1 = w1 * f + stats::rnorm(n, sd = 0.4), x2 = f + stats::rnorm(n, sd = 0.4),
               x3 = f + stats::rnorm(n, sd = 0.4), x4 = stats::rnorm(n),
               Time = factor(t, levels = seq_len(n_t)), Group = factor(rep(c("a", "b"), length.out = n)))
  }))
}

# the per time slice measures as plotted, since structure is a list of formatted tables
structure_df <- function(ev) ev$var.plot$data

test_that("moveplot keeps the time and group variables for evaluation", {
  bp <- biplot(climate_sub(), scaled = TRUE) |> PCA()
  out <- no_plot(moveplot(bp, time.var = "Year", group.var = "Region", move = FALSE))
  expect_s3_class(out, "movefixed")
  expect_equal(out$time.var, "Year")
  expect_equal(out$group.var, "Region")
})

test_that("evaluation adds the per time slice tables and five plots to a moveplot object", {
  climate <- climate_sub()
  for(cls in c("PCA", "CVA"))
  {
    bp <- biplot(climate, scaled = TRUE)
    bp <- if(cls == "PCA") PCA(bp) else CVA(bp, classes = climate$Region)
    ev <- evaluation(no_plot(moveplot(bp, time.var = "Year", group.var = "Region", move = FALSE)))
    expect_length(ev$structure, 5)
    for(tab in ev$structure) expect_s3_class(tab, "knitr_kable")
    for(pl in c("var.plot", "angle.plot", "loadings.plot", "adequacy.plot", "predictivity.plot"))
      expect_s3_class(ev[[pl]], "ggplot")
    st <- structure_df(ev)
    expect_equal(st$time, levels(climate$Year))
    expect_named(st, c("time", "quality", "angle",
                       paste0(rep(c("load1_", "adequacy_", "predictivity_"), each = ncol(bp$X)), colnames(bp$X)),
                       "time_num"))
    expect_true(all(st$angle >= 0 & st$angle <= 90))
  }
})

test_that("the structure of a time slice is that of a PCA biplot of that slice, aligned to all the data", {
  climate <- climate_sub()
  bp <- biplot(climate, scaled = TRUE) |> PCA()
  st <- structure_df(evaluation(no_plot(moveplot(bp, time.var = "Year", group.var = "Region", move = FALSE))))
  slice <- climate[climate$Year == levels(climate$Year)[2], ]
  bp_slice <- biplot(slice, scaled = TRUE) |> PCA() |> fit.measures()
  expect_equal(st$quality[2], sum(bp_slice$eigenvalues[1:2]) / sum(bp_slice$eigenvalues))
  load1 <- unlist(st[2, paste0("load1_", colnames(bp$X))])
  expect_equal(abs(load1), abs(bp_slice$Vr[, 1]), ignore_attr = TRUE)
  expect_gte(sum(load1 * bp$Vr[, 1]), 0)
  expect_equal(unlist(st[2, paste0("adequacy_", colnames(bp$X))]), bp_slice$adequacy, ignore_attr = TRUE)
  expect_equal(unlist(st[2, paste0("predictivity_", colnames(bp$X))]), bp_slice$axis.predictivity,
               ignore_attr = TRUE)
})

test_that("a time slice spanning the plane of all the data has a zero angle and the same loadings", {
  # every time slice is the same data
  dat <- drift_data(drift = FALSE, n_t = 1)
  dat <- do.call(rbind, lapply(1:5, function(t) transform(dat, Time = factor(t, levels = 1:5))))
  bp <- biplot(dat, scaled = TRUE) |> PCA()
  st <- structure_df(evaluation(no_plot(moveplot(bp, time.var = "Time", group.var = "Group", move = FALSE))))
  expect_equal(st$angle, rep(0, 5), tolerance = 1e-5)
  expect_equal(st$load1_x1, rep(st$load1_x1[1], 5))
})

test_that("a change in the loadings over time shows in the structure, a stable structure does not", {
  load1_x1 <- function(drift)
  {
    bp <- biplot(drift_data(drift = drift), scaled = TRUE) |> PCA()
    ev <- evaluation(no_plot(moveplot(bp, time.var = "Time", group.var = "Group", move = FALSE)))
    abs(structure_df(ev)$load1_x1)
  }
  drifting <- load1_x1(drift = TRUE)
  stable <- load1_x1(drift = FALSE)
  expect_gt(drifting[1] - drifting[length(drifting)], 0.2)
  expect_lt(diff(range(stable)), 0.1)
})
