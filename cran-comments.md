## Test environments
* local mac OS X: release
* win-builder: devel, release, oldrel
* R-hub (Ubuntu Linux): devel, release
* R-hub (Debian Linux): devel, release
* R-hub (Fedora Linux): devel

## R CMD check results

There were no ERRORs, WARNINGs or NOTEs. 

## Note
This is a performance release. In this version I have:

* moved the two per-window steps that dominated the running time of
  `hotspot_cluster()` (`local_clustering()` and `update_membership()`) and the
  interval lookup into C, called with `.Call()` and registered in
  `src/init.c`. The distance measure is unchanged (the same "cheap" measure of
  `geodist` that `dist_point_to_vector()` uses, computed directly in C), so the
  clusters, ignition points and all other returned values are identical to
  those of the previous version.
* on a data set of 75,936 hot spots the clustering now takes about 1 second
  instead of 159 seconds (about 150x faster). There are no new dependencies;
  `NeedsCompilation` is now `yes`.
