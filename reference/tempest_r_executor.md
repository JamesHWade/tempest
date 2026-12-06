# Create a Deputy-backed R execution callback

The callback runs each analysis in a fresh Deputy `RSession`, captures
text, warnings, plots, and files written under the task directory, and
closes the worker before returning. By default, Deputy does not pass
host environment variables (such as API keys) to the R subprocess and
skips `.Renviron`. Code still runs with the current user's local R
filesystem and network access; use this callback only for code execution
that has been explicitly enabled.

## Usage

``` r
tempest_r_executor(timeout = 60, env = NULL, libpath = NULL)
```

## Arguments

- timeout:

  Maximum time in seconds for each R evaluation.

- env:

  Optional character vector of host environment variable names to pass
  into the `RSession` subprocess (for example proxy variables), or
  `"inherit"` to pass the full host environment. Defaults to `NULL`
  (only system path, locale, and temporary-directory variables).

- libpath:

  Optional character vector of library directories for the `RSession`
  subprocess, searched in order. Defaults to `NULL` (uses the current
  [`.libPaths()`](https://rdrr.io/r/base/libPaths.html) when the worker
  starts).

## Value

A callback with the `function(task, directory)` interface used by
[`tempest_enrich_report()`](https://jameshwade.github.io/tempest/reference/tempest_enrich_report.md).
It returns `output`, `files`, and `metadata`.
