# Changelog

## stream 2.0.8 (2026-12-28)

- src: Register symbols
- Scatter and PCA plots of 2-D data
  ([`plot.DSD()`](https://michael.hahsler.net/stream/reference/plot.DSD.md),
  [`plot.DSC()`](https://michael.hahsler.net/stream/reference/plot.DSC.md),
  `DSC_DStream` grid plots) now use an aspect ratio of 1 by default. Use
  `asp = NA` for the previous behavior.

## stream 2.0.7 (11/07/26)

CRAN release: 2026-11-10

### Bugfix

- Fixed BICO’s optional k-means projection search to use precomputed
  center projections and reset the projection for each point.
- [`evaluate_stream()`](https://michael.hahsler.net/stream/reference/evaluate.md)
  for DSC objects now names its result columns with the measure names
  used by
  [`evaluate_static()`](https://michael.hahsler.net/stream/reference/evaluate.md)
  (e.g., `cRand` instead of the spelling given by the user such as
  `crand`), and expands partial measure names. Code that selects result
  columns by a differently capitalized name needs to be updated.

### Changes

- Added vignettes fir DBSTREAM, clustering moving data, and the DSD
  Moving Generator.
- Printing the result of
  [`evaluate_static()`](https://michael.hahsler.net/stream/reference/evaluate.md)
  no longer shows the `type` and `assign` attributes.
- Improved consistency and formatting in data stream filter
  documentation.
- Added tests for downsampling, feature selection, convolution,
  exponential moving averages, and scaling.
- Removed including R.h before Rcpp.h.
- Updated the vignettes to use
  [`DSF_Scale()`](https://michael.hahsler.net/stream/reference/DSF_Scale.md)
  instead of the deprecated
  [`DSD_ScaleStream()`](https://michael.hahsler.net/stream/reference/DSD_ScaleStream.md)
  and corrected statements about
  [`evaluate_stream()`](https://michael.hahsler.net/stream/reference/evaluate.md)
  output and
  [`write_stream()`](https://michael.hahsler.net/stream/reference/write_stream.md)
  file names.

## stream 2.0.6 (07/27/26)

CRAN release: 2026-07-27

### Changes

- removed PimaIndians data set since it was removed from mlbench for
  copyright reasons.

## stream 2.0.5 (02/28/26)

### Bugfix

- src: replaced Rf_error with Rcpp::stop for proper unwinding, calling
  destructors in the process to avoid memory leaks (reported by Inaki
  Ucar)

## stream 2.0.4 (08/08/25)

### Changes

- Fixed some partial argument matching issues.

## stream 2.0-3 (03/11/25)

CRAN release: 2025-03-12

### Bugfix

- We check now the parameters for DSC_BICO (m-muecke).
- deparse1 requires R 4.0.0 (reported by m-muecke).

### Changes

- Refactoring by m-muecke

## stream 2.0-2 (04/19/24)

CRAN release: 2024-04-21

### New Features

- Added DSF_FeatureSelection.

### Bugfix

- Fixed exports for get_macroclusters.DSC_DStream,
  get_macroweights.DSC_DStream and recluster.DSC
- predict for DSC now honors the formula in the DSC.

### Changes

- Improved manual pages
- proxy is now imported and not attached globally.

## stream 2.0-1 (02/28/23)

CRAN release: 2023-02-28

### New Features

- Added DST_SlidingWindow to call functions on a sliding window.
- Added DSClassifier_SlidingWindow, DSRegressor_SlidingWindow, and
  DSC_SlidingWindow.
- Added get_model() for DST.
- DSF can now be used with DST interface (update(), etc.).
- DSD now also provides update().

### Changes

- transitioned from C++11 to C++17.
- update() gained parameter return and lost assignment for DSC.
- DST_WriteStream and write_stream now flush after the write.
- DST_WriteStream gained close_stream().
- Added tests for DSD. get_points with n = 0 and n = -1 produce now
  consistent results.
- write_stream has now no default for n and accepts n = -1.

## stream 2.0-0 (09/01/22)

CRAN release: 2022-09-02

### New Features

- We now support %\>% and defining pipelines with the new class
  DST_Runner.
- New base class DSF for data stream filters with implementations for
  DSF_Downsample, DSF_Convolve, DSF_Func, DSF_dplyr
- New DST_Multi to run multiple tasks on a stream.
- New DSD_NULL
- New DSOutlier: DSOutlier_DBSTREAM, DSOutlier_DStream
- DSD_ReadCSV gained parameter col.names
- Added DSD_ReadStream as an alias for DSD_ReadCSV.
- Added DST_WriteStream to write streams using update().
- Added DSD_Mixture to combine streams.
- update() now returns information like cluster assignments as a
  data.frame.
- DSC implementations now have a formula argument to decide what
  variables should be used for clustering.
- DSD_ReadDB has now close_stream().
- DSD_Memory, DSD_ReadDB and DSD_ReadStream have now a parameter called
  outofpoints to handle the situation that get_points requests more
  points than available.

### Changes

- stream now implements a standard predict function (get_assignment() is
  now deprecated).
- class information and extra information are now stored as columns
  starting with ‘.’ instead of as attributes. See get_points().
- DSD_ScaleStream is now DSF_Scale and DSD_ScaleStream is deprecated.
- DSO is now called DSAggregate.
- The NAMESPACE is now managed using roxygen.
- evaluate is now a generic.
- noise and outliers are now the same concept. DS_Gaussian can make sure
  that noise points are separated from clusters.
- evaluate() is now called evaluate_static() and evaluate_cluster is
  evaluate_stream(), both are now generics.
- plot for DSC now automatically finds micro and macro-clusters to plot.

## stream 1.5-1 (05/09/22)

CRAN release: 2022-05-09

### Changes

- Removed registry in favor of using R Studio auto-complete.
- Outlier detectors are now in class DSOutlier class.
- We use now roxygen2 for man pages.
- Abstract classes now have constructors.

### Bug Fixes

- Fixed typo in BIRCH interface: treshold -\> threshold (by dinarior)

## stream 1.5-0 (09/07/21)

CRAN release: 2021-09-07

### New Features

- DSC implementations are now registered using DSC_registry.

### Bug Fixes

- Fixed get_assignment.DSC_TwoStage when new data is available (reported
  by ozlempoyraz).

## stream 1.4-0 (12/01/20)

CRAN release: 2020-12-02

### New Features

- Added additional features to the DSD_Gaussians, now capable of using
  Mahalanobis distance and generating outliers.
- Updated evaluation procedure, now capable of performing external
  indices calculation using callbacks
- Added support for single-pass clusterers and outlier detectors
- Added outlier correctness assessment indices

## stream 1.3-2 (05/04/20)

CRAN release: 2020-05-04

### Bug Fixes

- DBSTREAM: Fixed array index bug (reported by MatthiasCarnein)
- BIRCH: Fixed C++ this pointer problem.

## stream 1.3-1 (06/07/19)

CRAN release: 2019-06-08

### New Features

- Added DSC_evoStream and DSC_EA. Code by Matthias Carnein.

### Changes

- Package animation is now only suggested since it requires package
  magick which may need the imagemagick++ libraries installed.

## stream 1.3-0 (05/31/18)

CRAN release: 2018-06-02

### New Features

- Added DSC_BIRCH. Code and Interface by Dennis Assenmacher and Matthias
  Carnein.
- Added DSC_BICO. Code by Hendrik Fichtenberger, Marc Gille, Melanie
  Schmidt, Chris Schwiegelshohn, Christian Sohler and Interface provided
  by Matthias Carnein and Dennis Assenmacher.
- animate_cluster: noise now accepts “class” or “exclude” (“ignore” is
  deprecated).

### Bug Fixes

- DSD_ReadCSV: Fixed bug with streams that have no class/cluster label
  (reported by Matthias Carnein).

## stream 1.2-4 (02/25/17)

CRAN release: 2017-02-26

### Bug Fixes

- Use dbFetch in DSD_ReadDB (new version of RSQLite).
- Register native C routines.

## stream 1.2-3 (08/07/16)

CRAN release: 2016-08-08

### Bug Fixes

- fixed saveDSC for DBStream.
- fixed handling of data with d=1 (reported by Ilana Lichtenstein).
- plot now automatically determines if the data supports a class
  attribute.

## stream 1.2-2 (10/28/15)

CRAN release: 2015-10-28

- evaluate now reports noise information.

## stream 1.2-1 (09/08/15)

CRAN release: 2015-09-09

- fixed problem with failing test under Windows.

## stream 1.2-0 (09/06/15)

CRAN release: 2015-09-07

- generic and methods for description() added to exact descriptions from
  DSD, DSC and DSO objects.
- write_stream() gained parameter append and now throws an error if it
  would overwrite a file.
- DSC objects can now be saved and loaded using saveDSC and readDSC.
- we use now DBSCAN from package dbscan.
- DSC_DBSTREAM gained parameter metric and now also supports Manhattan
  and Maximum norm.
- DSC_DBSTREAM gained parameter assignments and function
  get_cluster_assignments() to retrieve the MC assignment of the
  clustered data points.
- cleaned up interface for animate_cluster() and animate_data().
- DSD_ReadCSV was completely rewritten to be more reliable. Lost
  argument d which is now figured out automatically.
- write_stream has now an argument called header (former name was
  col.names) to be consistent with DSD_ReadCSV.

## stream 1.1-5 (07/02/15)

CRAN release: 2015-07-02

- NAMESPACE now imports non-standard packages correctly.
- DSC_DBSTREAM uses now Cm instead of noise.
- fixed iterator bug for DSC_DBSTREAM.
- evaluate gains argument noise to control if noise is ignored

## stream 1.1-4 (05/24/15)

CRAN release: 2015-05-24

- evaluate checks if DSD has cluster labels for external evaluation
  measures.
- DSD_mlbenchmarkGenerator now shuffles data points.
- DSC_ReadCSV gains arguments skip and header.
- DSC_DStream: was reimplemented in C++ (Rcpp), number of grids N can
  now be fixed by the user.
- DSC_tNN was renamed DSC_DBSTREAM. Uses now SOM-style micro-cluster
  update and was reimplemented in C++ (Rcpp).

## stream 1.1-1 (01/15/15)

CRAN release: 2015-01-16

- DSC_DStream: fixed bug with removing too many sporadic grids
- DSD_ReadCSV now uses readLine so it can read properly from URLs
- updated vignette

## stream 1.1-0 (12/18/14)

CRAN release: 2014-12-19

- update now directly dispatches
- DSC_Memory replaces DSD_Wrapper
- DSD_ReadCSV replaces DSD_ReadStream. Improved handling of blocking and
  end of stream.
- added DSD_ReadDB (DBI interface)
- get_points can now produce cluster and class information

## stream 1.0-3 (07/14/14)

CRAN release: 2014-07-14

- Fixed precision and recall calculation
- Added DSC_TwoStage

## stream 1.0-2 (06/16/14)

CRAN release: 2014-06-17

- Warning for reclusterers removed.
- plot can now show micro-cluster assignment areas using assignment=TRUE

## stream 1.0-1 (06/12/14)

CRAN release: 2014-06-13

- Improved documentation
- Improved DSD_MG
- plot gained a dim argument to plot only selected dimensions
- get_assignment gained a threshold argument
- DSC_Window added
- DSC_Sample gained a biased argument for biased sampling
- DSC_Wrapper can now wrap matrix-like objects (e.g., from package ff
  and bigmemory)

## stream 1.0-0 (5/24/14)

CRAN release: 2014-05-24

- added D-Stream (with attraction)
- improved support for creating animations
- tnn: new decay models, tNN without shared density now reclusters using
  density reachability
- plot gained the type “both” that plots micro and macro-clusters
- DSC_Hierarchical and DSC_Kmeans gained min_weight to filter low weight
  micro-clusters before reclustering
- removed default radius, etc. for most clustering algorithms
- Added DSD_MG for simulating streams with concept drift
- moved MOA related code to streamMOA
- suspended DSC_BIRCH because of memory issues
- reset_stream gained a pos argument

## stream 0.2-0 (2/21/14)

CRAN release: 2014-02-22

- major restructuring

## stream 0.1-1 (8/16/13)

CRAN release: 2013-08-19

- initial version
