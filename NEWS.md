# slurmjobs 1.5.2

SIGNIFICANT USER-VISIBLE CHANGES

* `slurmjobs` now uses `cli` and `rlang` for its error, warning, and other
messages, following the tidyverse style, as done in `biocthis` for
<https://github.com/lcolladotor/biocthis/issues/47>. Errors from
`renumber()` that trigger an automatic rollback keep their
`slurmjobs_rename_error` class and `recovery_dir` and `recovered` fields, and
now show the original error with "Caused by". The `sbatch` commands printed by
`job_single()` and `job_loop()` are unchanged.

# slurmjobs 1.5.1

MINOR IMPROVEMENTS

* Updated the GitHub Actions workflow with `biocthis::use_bioc_github_action()`
from `biocthis` version 1.25.24, keeping the lines specific to `slurmjobs`.
* Added the R-universe GitHub Actions workflow with
`biocthis::use_bioc_runiverse_action()`. It runs the same build, check, and
`BiocCheck` steps that R-universe runs for Bioconductor packages. The `README`
now has a badge for the results of this workflow.
* The `URL` field of `DESCRIPTION` and `_pkgdown.yml` now include the URL of
the documentation website, as `pkgdown::check_pkgdown()` requires. `BugReports`
now points to the GitHub issues, since `slurmjobs` is not on Bioconductor.

# slurmjobs 1.5.0

NEW FEATURES

* `renumber()` now attempts automatic rollback after errors or R interrupts. Added `renumber_recover()` to resume recovery of unfinished operations (not a general undo function for successful calls).

SIGNIFICANT USER-VISIBLE CHANGES

* Non-log changes made by `renumber()` are confined to `base_dir`. The new `protect_log_location = TRUE` parameter restricts associated logs to the project identified by `here::here()`; set it to `FALSE` to allow logs outside that project.
* Unsafe linked targets are now refused, including selected symbolic links, hard-linked files, and linked directories encountered during recursive editing. Calls previously accepted may now fail these safety checks.

BUG FIXES

* Strengthened `renumber()` destination collision checks, including hidden files and dangling symbolic links, to avoid overwriting existing paths.
* Fixed literal prefix and filename-stem matching, including special characters and embedded dots. Associated logs now match full script stems rather than just numeric prefixes, avoiding unrelated logs and directories.
* Recursive replacements now occur simultaneously, avoiding cascading substitutions during swaps.
* Fixed task-ID inference for repeated `array_submit()` calls, including task lists, ranges, and optional concurrency limits.

DOCUMENTATION

* Expanded the vignette's guidance on safety, recovery, version control, and undoing renumbering.

# slurmjobs 1.4.0

NEW FEATURES

* Safety upgrades to `renumber()`: it now behaves "atomically", simulating a full rename plan, verifying changes can be executed without issues, and renaming in one call if so.
* Added `recursive_edits` parameter to `renumber()`, allowing smarter updates of file references within all scripts under `base_dir`.
* Added `expect_matches` parameter to `renumber()`, which can be useful for renaming `processed-data` or `plots` directories where some prefixes may be missing.

# slurmjobs 1.3.0

NEW FEATURES

* New function `renumber()` renames a set of scripts along with their associated logs and content

BUG FIXES

* `job_loop()` now respects absolute paths to the scripts to create

# slurmjobs 1.2.5

BUG FIXES

* Fix currently running jobs crashing `job_report()`

# slurmjobs 1.2.4

BUG FIXES

* Recognize/ handle `OUT_OF_MEMORY` job status, fixing a fatal error in `job_report()`

# slurmjobs 1.2.3

BUG FIXES

* Fix submission of jobs, modification of the appropriate shell script, and finding of log files when using `array_submit()` with an absolute path to the `name` parameter

# slurmjobs 1.2.2

* Use the `HOSTNAME` instead of `SLURMD_NODENAME` environment variable to determine host running a SLURM job

# slurmjobs 1.2.1

BUG FIXES

* Recognize cancelled jobs as completed, allowing `job_report()` to continue without errors when attempting to retrieve memory info for finished jobs

# slurmjobs 1.2.0

* `job_single()` and `job_loop()` accept a new parameter, `time_limit`, which default to 1 day

# slurmjobs 1.1.0

NEW FEATURES

* `job_single()`, `job_loop()`, and `array_submit()` now may accept a name, relative path, or absolute path as the `name` argument. This means the working directory is no longer relevant in successfully calling these functions
* `job_info()` and `job_report()` now also return a `wallclock_time` column, giving the elapsed wallclock time of jobs as `difftime`s

# slurmjobs 1.0.0

NEW FEATURES

* Two additional monitoring functions: `job_report()` and `partition_info()`
* Two new job-submission functions: `array_submit()` and `job_loop()`
* New data included as part of the package: `job_info_df` and `partition_df`. Example outputs of `job_info()` and `partition_info()`

SIGNIFICANT USER-VISIBLE CHANGES

* Memory for `job_single()` and `job_loop()` is now specified in total (i.e. through `--mem`) instead of per core (i.e. through `--mem-per-cpu`)
* Complete vignette and documentation

# slurmjobs 0.99.0

NEW FEATURES

* Added a `NEWS.md` file to track changes to the package.
* Added core files (such as `DESCRIPTION`, `NAMESPACE`, etc) to make `slurmjobs` a Bioconductor-style package

SIGNIFICANT USER-VISIBLE CHANGES

* Experimental `job_info()` function
* Experimental `job_single()` function
