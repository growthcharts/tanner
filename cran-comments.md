## R CMD check results

0 errors | 0 warnings | 0 notes

* This is a resubmission. Per Konstanze Lauseker's review:
  - `plotter()`, `plotterpro()` and `upload_tryCatch_pro()` now return
    their response string instead of only writing it via `cat()`
    (the `cat()` calls remain, since under rApache standard output is
    the actual HTTP response body -- see NEWS.md).
  - `plotter()` now restores the `error` option via an immediate
    `on.exit()` instead of leaving `options(error = dump.frames)` set
    for the rest of the session.
  - No functions write outside `tempdir()` by default: `plotdumpdir`
    (used by the three rApache handlers above) already defaults to a
    subdirectory of `tempdir()`, created lazily on first write, not at
    package load.

## Test environments

* local macOS install, R 4.5.2
* win-builder (R-devel)
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel,
  release, oldrel-1)
