# Plot Results of a Data Stream Clustering

Method to plot the result of data stream data clustering. To plot
[DSD](https://michael.hahsler.net/stream/reference/DSD.md) see
[`plot.DSD()`](https://michael.hahsler.net/stream/reference/plot.DSD.md).

## Usage

``` r
# S3 method for class 'DSC'
plot(
  x,
  dsd = NULL,
  n = 500,
  col_points = NULL,
  col_clusters = c("red", "blue", "green"),
  weights = TRUE,
  scale = c(1, 5),
  cex = 1,
  pch = NULL,
  method = c("pairs", "scatter", "pca"),
  dim = NULL,
  type = c("auto", "micro", "macro", "both", "none"),
  assignment = FALSE,
  transform = NULL,
  asp = 1,
  ...
)
```

## Arguments

- x:

  the [DSC](https://michael.hahsler.net/stream/reference/DSC.md) object
  to be plotted.

- dsd:

  a [DSD](https://michael.hahsler.net/stream/reference/DSD.md) object to
  plot the data in the background.

- n:

  number of plots taken from `dsd` to plot.

- col_points, col_clusters:

  colors used for plotting.

- weights:

  if `TRUE` then the cluster weight is used for symbol size.
  Alternatively, a vector with the size of the symbols for micro- and
  macro-clusters can be supplied.

- scale:

  range for the symbol sizes used.

- cex:

  size factor for symbols.

- pch:

  symbol type for points.

- method:

  method used for plotting: `"pairs"` (pairs plot), `"scatter"` (scatter
  plot), `"pca"` (plot first 2 principal components).

- dim:

  an integer vector with the dimensions to plot. If `NULL` then for
  methods `pairs` and `"pca"` all dimensions are used and for
  `"scatter"` the first two dimensions are plotted.

- type:

  Plot micro clusters (`type = "micro"`), macro clusters
  (`type = "macro"`), both micro and macro clusters (`type = "both"`).

- assignment:

  logical; show assignment area of micro-clusters.

- transform:

  a function that maps data stream points onto a 2-D plane for plotting.

- asp:

  aspect ratio of the plot. The default of 1 is used for 2-D scatter
  plots and for `method = "pca"` so distances and micro-cluster radii
  are not distorted. Use `NA` for an unconstrained aspect ratio.

- ...:

  further arguments are passed on to
  [`graphics::plot.default()`](https://rdrr.io/r/graphics/plot.default.html)
  or [`graphics::pairs()`](https://rdrr.io/r/graphics/pairs.html).
  graphics.

## See also

Other DSC:
[`DSC()`](https://michael.hahsler.net/stream/reference/DSC.md),
[`DSC_Macro()`](https://michael.hahsler.net/stream/reference/DSC_Macro.md),
[`DSC_Micro()`](https://michael.hahsler.net/stream/reference/DSC_Micro.md),
[`DSC_R()`](https://michael.hahsler.net/stream/reference/DSC_R.md),
[`DSC_SlidingWindow()`](https://michael.hahsler.net/stream/reference/DSC_SlidingWindow.md),
[`DSC_Static()`](https://michael.hahsler.net/stream/reference/DSC_Static.md),
[`DSC_TwoStage()`](https://michael.hahsler.net/stream/reference/DSC_TwoStage.md),
[`animate_cluster()`](https://michael.hahsler.net/stream/reference/animate_cluster.md),
[`evaluate.DSC`](https://michael.hahsler.net/stream/reference/evaluate.DSC.md),
[`get_assignment()`](https://michael.hahsler.net/stream/reference/get_assignment.md),
[`predict`](https://michael.hahsler.net/stream/reference/predict.md),
[`prune_clusters()`](https://michael.hahsler.net/stream/reference/prune_clusters.md),
[`read_saveDSC`](https://michael.hahsler.net/stream/reference/read_saveDSC.md),
[`recluster()`](https://michael.hahsler.net/stream/reference/recluster.md)

Other plot:
[`animate_cluster()`](https://michael.hahsler.net/stream/reference/animate_cluster.md),
[`animate_data()`](https://michael.hahsler.net/stream/reference/animate_data.md),
[`plot.DSD()`](https://michael.hahsler.net/stream/reference/plot.DSD.md)

## Author

Michael Hahsler

## Examples

``` r
stream <- DSD_Gaussians(k = 3, d = 3, noise = 0.05)

## Example 1: Plot data
plot(stream)


## Example 2: Plot a clustering
dstream <- DSC_DStream(gridsize = 0.1)
update(dstream, stream, 500)
dstream
#> D-Stream 
#> Class: DSC_DStream, DSC_Micro, DSC_R, DSC 
#> Number of micro-clusters: 32 
#> Number of macro-clusters: 3 
plot(dstream, stream)


## plot micro or macro-clusters only
plot(dstream, stream, type = "micro")

plot(dstream, stream, type = "macro")


## plot projected on the first two principal components
## and on dimensions 2 and 3
plot(dstream, stream, method = "pca")

plot(dstream, stream, dim = c(2, 3))


## D-Stream has a special implementation to show assignment areas
plot(dstream, stream, assignment = TRUE)


## Example 4: Use a custom transformation for plotting.
##     We fit PCA using 100 points and create a transformation
##     function to project the stream to the first two PCs.
pr <- princomp(get_points(stream, n = 100, info = FALSE))
trans <- function(x) predict(pr, x)[, 1:2 , drop = FALSE]

trans(get_points(stream, n = 3))
#>           Comp.1     Comp.2
#> [1,]  0.02591908  0.3655249
#> [2,] -0.08271036  0.4720425
#> [3,] -0.07703028 -0.4579451

plot(dstream, stream, transform = trans)
```
