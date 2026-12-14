climate <- climate_sub()
years <- levels(climate$Year)
bp <- biplot(climate, scaled = TRUE) |> PCA()
n_slice <- nrow(climate) / length(years)
out <- no_plot(moveplot3(bp, time.var = "Year", group.var = "Region", move = FALSE))

test_that("moveplot3 returns the configurations before and after GPA", {
  expect_s3_class(out, c("biplot", "PCA", "movegpa"), exact = TRUE)
  expect_equal(out$iter_levels, years)

  expect_length(out$coord_set, length(years))
  expect_length(out$GPA_list, length(years))
  # samples followed by variables
  for(i in seq_along(years))
  {
    expect_equal(dim(out$coord_set[[i]]), c(n_slice + ncol(bp$X), 2))
    expect_equal(dim(out$GPA_list[[i]]), c(n_slice + ncol(bp$X), 2))
  }
  expect_equal(dim(out$G.target), c(n_slice + ncol(bp$X), 2))
})

test_that("coord_set holds the PCA biplot of every time slice, sign-aligned to the biplot of all the data", {
  flipped <- 0
  for(i in seq_along(years))
  {
    slice <- climate[climate$Year == years[i], ]
    bp_slice <- biplot(slice, scaled = TRUE) |> PCA()
    P <- as.matrix(out$coord_set[[i]])
    Z <- P[1:n_slice, ]
    V <- P[-(1:n_slice), ]

    # the same biplot up to the sign of each dimension
    expect_equal(abs(P), abs(rbind(bp_slice$Z, bp_slice$Vr)), ignore_attr = TRUE)
    # samples and variables are reflected together: ZV' is unchanged, it changes if only one of them flips
    expect_equal(Z %*% t(V), bp_slice$Z %*% t(bp_slice$Vr), ignore_attr = TRUE)
    # no dimension points away from the biplot of all the data
    expect_true(all(colSums(V * bp$Vr[, 1:2]) >= 0))

    flipped <- flipped + any(colSums(bp_slice$Vr[, 1:2] * bp$Vr[, 1:2]) < 0)
  }
  # the data must contain a slice that needs a reflection, else the alignment is not tested
  expect_gt(flipped, 0)
})

test_that("GPA moves the configurations closer to the target", {
  ss <- function(X) sum((as.matrix(X) - out$G.target)^2)
  before <- sum(sapply(out$coord_set, ss))
  after <- sum(sapply(out$GPA_list, ss))
  expect_lt(after, before)

  # the plotted variable vectors are the GPA transformed ones
  Vr <- layer_df(out$plot, "GeomSegment")
  expect_equal(as.matrix(Vr[Vr$Year == years[1], c("V1", "V2")]),
               out$GPA_list[[1]][-(1:n_slice), ], ignore_attr = TRUE)
})

test_that("a supplied target is used as the target configuration", {
  data(Africa_climate_target)
  out_t <- no_plot(moveplot3(bp, time.var = "Year", group.var = "Region", move = FALSE,
                             target = Africa_climate_target))
  bp_target <- biplot(Africa_climate_target, scaled = TRUE) |> PCA()
  expect_equal(out_t$G.target, rbind(bp_target$Z, bp_target$Vr), ignore_attr = TRUE)
  # a supplied target fixes the orientation: the time slices are not sign-aligned
  slice <- climate[climate$Year == years[1], ]
  bp_slice <- biplot(slice, scaled = TRUE) |> PCA()
  expect_equal(as.matrix(out_t$coord_set[[1]]), rbind(bp_slice$Z, bp_slice$Vr), ignore_attr = TRUE)
  expect_equal(lapply(out_t$coord_set, abs), lapply(out$coord_set, abs))
  expect_false(isTRUE(all.equal(out_t$GPA_list, out$GPA_list)))
})

test_that("unequal numbers of observations per time slice stop with an informative error", {
  bp_uneq <- biplot(climate[-1, ], scaled = TRUE) |> PCA()
  expect_error(moveplot3(bp_uneq, time.var = "Year", group.var = "Region", move = FALSE),
               "number of observations per time.var level should be equal")
})

test_that("a CVA biplot is matched with CVA biplots of the time slices", {
  cva <- biplot(climate, scaled = TRUE) |> CVA(classes = climate$Region)
  out_cva <- no_plot(moveplot3(cva, time.var = "Year", group.var = "Region", move = FALSE))
  expect_s3_class(out_cva, c("biplot", "CVA", "movegpa"), exact = TRUE)

  for(i in seq_along(years))
  {
    slice <- climate[climate$Year == years[i], ]
    cva_slice <- biplot(slice, scaled = TRUE) |> CVA(classes = slice$Region)
    P <- as.matrix(out_cva$coord_set[[i]])
    Z <- P[1:n_slice, ]
    M <- P[-(1:n_slice), ]

    # samples and canonical vectors of the slice, reflected together towards the biplot of all the data
    expect_equal(abs(P), abs(rbind(cva_slice$Z, cva_slice$Mr)), ignore_attr = TRUE)
    expect_equal(Z %*% t(M), cva_slice$Z %*% t(cva_slice$Mr), ignore_attr = TRUE)
    expect_true(all(colSums(M * cva$Mr[, 1:2]) >= 0))
  }

  ss <- function(X) sum((as.matrix(X) - out_cva$G.target)^2)
  expect_lt(sum(sapply(out_cva$GPA_list, ss)), sum(sapply(out_cva$coord_set, ss)))

  # a supplied target is a CVA biplot as well
  data(Africa_climate_target)
  out_t <- suppressWarnings(no_plot(moveplot3(cva, time.var = "Year", group.var = "Region", move = FALSE,
                                              target = Africa_climate_target)))
  cva_target <- biplot(Africa_climate_target, scaled = TRUE) |> CVA(classes = Africa_climate_target$Region)
  expect_equal(out_t$G.target, rbind(cva_target$Z, cva_target$Mr), ignore_attr = TRUE)
  expect_s3_class(out_t$target.plot, "CVA")
})
