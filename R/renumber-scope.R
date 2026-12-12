# Resolve existing ancestors first, so a symlink followed by '..' is interpreted
# by the filesystem rather than simplified lexically before checking scope.
# Missing suffixes are supported for future destinations and nonexistent logs.
.renumber_resolve_path <- function(path) {
    if (!fs::is_absolute_path(path)) path <- file.path(getwd(), path)
    suffix <- character()
    ancestor <- path
    while (!.renumber_path_exists(ancestor)) {
        parent <- dirname(ancestor)
        if (identical(parent, ancestor)) {
            cli::cli_abort("Cannot resolve path {.path {path}}.")
        }
        suffix <- c(basename(ancestor), suffix)
        ancestor <- parent
    }
    if (fs::link_exists(ancestor) && !file.exists(ancestor)) {
        cli::cli_abort(c(
            "The proposed renaming plan includes a dangling linked path.",
            "x" = "Dangling linked path: {.path {path}}."
        ), call = NULL)
    }
    resolved <- normalizePath(ancestor, winslash = "/", mustWork = TRUE)
    if (length(suffix)) {
        resolved <- fs::path_norm(do.call(file.path, c(list(resolved), as.list(suffix))))
    }
    as.character(fs::path_norm(resolved))
}

.renumber_assert_within <- function(paths, base_dir, reject_aliases = FALSE,
        scope_name = "'base_dir'") {
    if (!is.character(paths) || anyNA(paths) || any(!nzchar(paths))) {
        cli::cli_abort(
            "The proposed renaming plan includes an invalid path.",
            call = NULL
        )
    }
    # base_dir is the fixed physical root established at entry, not a path to
    # re-resolve to a new location if an ancestor is replaced during execution.
    prefix <- if (!is.null(base_dir)) {
        paste0(sub("/$", "", as.character(fs::path_norm(base_dir))), "/")
    } else NULL
    if (!length(paths)) return(invisible(NULL))
    # Batch metadata and physical-path resolution within this check only. Never
    # reuse these results across journal saves or filesystem mutations.
    info <- fs::file_info(paths, fail = FALSE, follow = FALSE)
    exists <- !is.na(info$type)
    links <- exists & info$type == "symlink"
    resolvable <- exists & !(links & !file.exists(paths))
    resolved_paths <- character(length(paths))
    resolved_paths[resolvable] <- as.character(fs::path_norm(normalizePath(
        paths[resolvable], winslash = "/", mustWork = TRUE)))
    for (i in seq_along(paths)) {
        path <- paths[[i]]
        # Retain ancestor resolution for missing paths, and the original
        # diagnostics and input order for dangling links and other failures.
        resolved <- if (resolvable[i]) resolved_paths[i] else .renumber_resolve_path(path)
        if (!is.null(prefix) && !startsWith(resolved, prefix)) {
            cli::cli_abort(c(
                "The proposed renaming plan includes a path outside
                {scope_name} ({.path {base_dir}}).",
                "x" = "Path outside: {.path {path}}."
            ), call = NULL)
        }
        if (reject_aliases && exists[i]) {
            if (links[i] || (info$type[i] == "file" && info$hard_links[i] > 1)) {
                cli::cli_abort(c(
                    "The proposed renaming plan includes a linked or
                    non-regular target.",
                    "x" = "Linked or non-regular target: {.path {path}}."
                ), call = NULL)
            }
        }
    }
    invisible(NULL)
}

.renumber_check_journal_paths <- function(journal, directory) {
    base_dir <- journal$base_dir
    if (is.null(base_dir)) base_dir <- dirname(directory) # earlier local journals
    journal$base_dir <- base_dir
    # Native Windows separators may occur in older journals or caller paths.
    directory <- as.character(fs::path_norm(directory))
    expected <- as.character(fs::path_norm(file.path(base_dir, ".slurmjobs-renumber")))
    if (!identical(directory, expected) || fs::link_exists(directory)) {
        cli::cli_abort(
            "Recovery directory moved or linked; refusing changes outside its
            original {.arg base_dir}."
        )
    }
    .renumber_assert_within(directory, base_dir, reject_aliases = TRUE)
    .renumber_assert_within(c(journal$prepared, journal$backups), directory,
        reject_aliases = TRUE)
    for (operation in journal$operations) {
        if (identical(operation$kind, "edit")) {
            .renumber_assert_within(operation$path, base_dir, reject_aliases = TRUE)
            .renumber_assert_within(c(operation$prepared, operation$backup), directory,
                reject_aliases = TRUE)
        } else {
            .renumber_assert_move_paths(c(operation$from, operation$to),
                isTRUE(operation$is_log), journal)
        }
    }
    # Journals are rewritten during rotation; aliases here could otherwise
    # redirect saveRDS into an unrelated file outside the recovery directory.
    .renumber_assert_within(file.path(directory,
        c("journal.rds", "journal-next.rds", "journal-previous.rds")), directory,
        reject_aliases = TRUE)
    invisible(NULL)
}


.renumber_project_root <- function() {
    normalizePath(here::here(), winslash = "/", mustWork = TRUE)
}

.renumber_assert_log_paths <- function(paths, log_root, reject_aliases = FALSE) {
    .renumber_assert_within(paths, log_root, reject_aliases,
        scope_name = "the project directory returned by here::here()")
    # Source checks also run before moves and recovery. Log exceptions authorize
    # regular files only, never directories whose names happen to end in .txt.
    if (reject_aliases) {
        existing <- paths[.renumber_path_exists(paths)]
        if (length(existing)) {
            info <- fs::file_info(existing, fail = TRUE)
            if (any(info$type != "file")) {
                not_files <- existing[info$type != "file"]
                cli::cli_abort(c(
                    "Log targets must be regular files.",
                    "x" = "Not regular file{?s}: {.path {not_files}}."
                ), call = NULL)
            }
        }
    }
}

.renumber_assert_plan <- function(plan, base_dir, log_root) {
    .renumber_assert_within(plan$before[!plan$is_log], base_dir, reject_aliases = TRUE)
    .renumber_assert_within(plan$after[!plan$is_log], base_dir)
    .renumber_assert_log_paths(plan$before[plan$is_log], log_root, reject_aliases = TRUE)
    .renumber_assert_log_paths(plan$after[plan$is_log], log_root)
    invisible(NULL)
}

.renumber_assert_move_paths <- function(paths, is_log, journal) {
    if (is_log) {
        policy <- journal$log_policy
        if (is.null(policy) || !is.logical(policy$protect) || length(policy$protect) != 1L ||
            is.na(policy$protect) || (policy$protect &&
                (!is.character(policy$root) || length(policy$root) != 1L || is.na(policy$root)))) {
            cli::cli_abort("Missing or invalid saved log protection policy.")
        }
        .renumber_assert_log_paths(paths, if (policy$protect) policy$root else NULL,
            reject_aliases = TRUE)
    } else {
        .renumber_assert_within(paths, journal$base_dir, reject_aliases = TRUE)
    }
    invisible(NULL)
}
