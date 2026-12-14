## moveEZ (1.3.1)

`movegpa()` (`moveplot3()`) now aligns the sign of the dimensions of every time slice to those of the biplot of all the data before GPA when `target = NULL`, as `auto.align` does in `movedynamic()`. Samples and variables are reflected together. Because the sign of a principal component is arbitrary, GPA towards the group average could otherwise start from time slices that are reflections of one another and stop at a poor alignment. `coord_set` holds the sign-aligned configurations. A supplied `target` is unaffected.

`movegpa()` (`moveplot3()`) now fits CVA biplots, with `group.var` as the classes, to the time slices and to `target` when `bp` is a CVA biplot. Previously PCA biplots were fitted whatever the type of `bp`, so the output for a CVA `bp` changes.

`evaluation()` now computes the bias measures (AMB, MB, RMSB) after each configuration is aligned to the target. Previously the unaligned coordinates were used, so a reflected time level had a large bias. Bias values will differ from earlier versions; PS and CC are unchanged.

`moveplot2()` gains `auto.align` (default `TRUE`), which aligns the sign of the dimensions of every time slice to those of the biplot of all the data, so that slices are no longer reflections of one another because of the sign indeterminacy of the eigenvectors. This changes the default output of `moveplot2()`; use `auto.align = FALSE` for the previous behaviour. `align.time` and `reflect` are kept as a manual override and are applied after the automatic alignment.

`moveplot()`, `moveplot2()` and `moveplot3()` now validate `time.var` and `group.var` before plotting. Both must name factor columns of the data supplied to `biplot()`; a numeric (e.g. integer year), character or misspelt column now stops with an informative error explaining how to fix it, instead of failing downstream. Levels of `time.var` without observations are dropped, which previously caused `moveplot2()` and `moveplot3()` to stop.

The handling of missing values is now documented: `biplot()` removes rows containing `NA` with a warning. `moveplot3()` reports when this is the reason for unequal numbers of observations per time level, and stops if `target` contains missing values.

`moveplot2()` and `moveplot3()` now apply the same convex hull guard as `moveplot()`: groups with fewer than three non-collinear observations at a time level are displayed as points instead of a hull, rather than being passed to `chull()` unconditionally. The guard is documented in the `hulls` argument of all three functions.

`moveplot2()` now reflects every level supplied in `align.time`. Previously only one level was reflected when `align.time` was a vector. `align.time` values that are not levels of `time.var`, and a `reflect` that does not match `align.time`, now stop with an informative error. The documentation of `reflect` has been clarified: as in `biplotEZ::reflect()`, `"x"` reverses the direction of the x-axis (horizontal flip) and `"y"` that of the y-axis (vertical flip).


## moveEZ 1.3.0

New CRAN submission which includes additional arguments for moveplot(), and CVA biplots.

## moveEZ 1.2.0

New CRAN submission which includes aesthetic features. 

## moveEZ 1.1.0

CRAN submission which includes an evaluation function.

## moveEZ 1.0.0

Initial CRAN submission

