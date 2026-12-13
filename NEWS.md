# spotoroo 0.2.0

* `hotspot_cluster()` is much faster. The two per-window steps that dominated
  the running time are now carried out in C (via `.Call()`, registered in
  `src/init.c`), while the R interface and the returned object are unchanged.

    - `local_clustering()` (`src/local_clustering.c`) indexes the hot spots of
      a window on a grid of cells the size of `adjDist`, so each hot spot only
      searches its neighbouring cells instead of the whole window. This removes
      the quadratic dependence on the number of hot spots in a window.
    - `update_membership()` (`src/update_membership.c`) buckets the
      already-labelled hot spots of a window by local cluster once, instead of
      rebuilding that list for every newly labelled hot spot.
    - `define_interval()` no longer scans the whole `timeID` vector for every
      time index. The hot spots of an interval are now read from an index
      prepared once (`prepare_time_index()`), which turns each lookup into a
      slice of a sorted order plus a sort.

  On a data set of 75,936 hot spots the clustering now takes about 1 second
  instead of 159 seconds (about 150x faster), and the clusters, ignition points
  and all other returned values are identical to those of the previous version.
  The distance used to compare hot spots is the same "cheap" measure of
  `geodist` that `dist_point_to_vector()` uses, computed directly in C.

* Added `tests/testthat/test-local_clustering.R`, which checks the grid-based
  search against a brute-force reference computed with
  `dist_point_to_vector()` on synthetic and real windows.

* Removed the internal functions `nearby_hotspot()` and
  `local_clustering_density()`, which were no longer used.

# spotoroo 0.1.6

* Fixed a bug in `hotspot_cluster()` that reported an incorrect package version.

# spotoroo 0.1.5

* Fixed a bug in `plot_fire_mov()` that caused the start symbol and end symbol interchanged.

# spotoroo 0.1.4

* Fixed a bug in package documentation due to the use of a deprecated roxygen2 feature `@doctype package`.
* Add support for new `ggbeeswarm 0.7.2` feature `orientation`. `plot_timeline()` no longer uses `geom_point()` to draw noise as a fallback method. 

# spotoroo 0.1.3

* Fixed a bug in `plot_timeline()` that draws incorrect noise.
* Fixed a bug in `hotspot_cluster()` that printed incorrect plural form of a noun via `cli`.
* Fixed a bug in `summary_spotoroo()` that printed incorrect plural form of a noun via `cli`.

# spotoroo 0.1.2

* Fixed a bug in `hotspot_to_ignition()` that caused problems with time calculation of noise points.
* Fixed a bug in `plot_timeline()` that caused problems with counting number of fires.
* Fixed the aspect ratio of `plot_fire_mov()`. It now equals to `cos(mean(range(lat))*pi/180)`. 

# spotoroo 0.1.1

* Fixed a bug in `plot_vic_map()` that caused problems with older version of spatial packages.

# spotoroo 0.1.0

**First release**

* Added 13 exported functions

    - `hotspot_cluster()`
    - `global_clustering()`
    - `local_clustering()`
    - `handle_noise()`
    - `ignition_point()`
    - `get_fire_mov()`
    - `plot.spotoroo()`
    - `plot_spotoroo()`
    - `plot_def()`
    - `plot_fire_mov()`
    - `plot_timeline()`
    - `plot_vic_map()`
    - `summary.spotoroo()`
    - `summary_spotoroo()`
    - `print.spotoroo()`
    - `transform_time_id()`
    - `dist_point_to_vector()`

* Added 2 data objects

    - `hotspots`
    - `vic_map`


# spotoroo 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.

