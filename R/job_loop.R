#' Build a bash script that loops over variables and submits SLURM jobs
#'
#' This function builds a bash script functioning as an array job that loops
#' over a set of variables with pre-specified values.
#'
#' @param loops A named `list` where each of the elements are character vectors.
#' The names of `loops` specify the variables used for the loops and the
#' contents specify the options to loop through for each variable.
#' @param create_script A `logical(1)` indicating whether to create the R
#' script.
#' @inheritParams job_single
#'
#' @return A length-2 list of character vectors containing the contents of the
#' R and shell scripts
#' @export
#' @author Nicholas J. Eagles
#' @author Leonardo Collado-Torres
#' @import purrr utils
#'
#' @family shell-script creation and submission functions
#'
#' @examples
#'
#' job_loop(
#'     loops = list(region = c("DLPFC", "HIPPO"), feature = c("gene", "exon", "tx", "jxn")),
#'     name = "bsp2_test_array", create_logdir = FALSE,
#'     cores = 2
#' )
#'
job_loop <- function(loops, name, create_shell = FALSE, partition = "shared", memory = "10G",
    cores = 1L, tc = 20, email = "ALL", logdir = "logs", create_logdir = TRUE, create_script = create_shell) {
    ## Check that the loops are correctly defined
    if (!is.list(loops)) {
        cli::cli_abort(c(
            "{.arg loops} should be a named list.",
            "x" = "You supplied {.obj_type_friendly {loops}}."
        ))
    }
    if (length(names(loops)) != length(loops)) {
        cli::cli_abort(c(
            "{.arg loops} should be a named list.",
            "x" = "The elements of {.arg loops} are not named."
        ))
    }
    if (!all(purrr::map_lgl(loops, is.character))) {
        cli::cli_abort(
            "All elements of {.arg loops} should be character vectors."
        )
    }

    #   Grab the path to the shell script, and the shell script's name,
    #   respectively
    sh_file <- parse_file_or_name(name, should_exist = FALSE, r_ok = TRUE)
    name <- strsplit(basename(sh_file), "\\.sh$")[[1]]

    ## Build the command, which invokes an R script with at least one parameter
    main_command <- sprintf("Rscript %s.R", name)
    all_args <- paste(
        sapply(
            names(loops), function(x) sprintf("--%s ${%s}", x, x)
        ),
        collapse = " "
    )
    command <- paste(main_command, all_args)

    ## The text for the corresponding R script
    r_text <- c(
        "library(getopt)",
        "library(sessioninfo)",
        "",
        "# Import command-line parameters",
        "spec <- matrix(",
        "    c(",
        sprintf("        %s,", vector_as_code(names(loops))),
        sprintf("        %s,", vector_as_code(get_short_flags(names(loops)))),
        sprintf('        rep("1", %s),', length(loops)),
        sprintf('        rep("character", %s),', length(loops)),
        sprintf('        rep("Add variable description here", %s)', length(loops)),
        "    ),",
        "    ncol = 5",
        ")",
        "opt <- getopt(spec)",
        "",
        'message("Using the following parameters:")',
        "print(opt)",
        "",
        'message("Memory usage:")',
        "gc()",
        "",
        "session_info()",
        "",
        paste(
            "## This script was made using slurmjobs version",
            packageVersion("slurmjobs")
        ),
        "## available from http://research.libd.org/slurmjobs/"
    )

    #   Given integer(1) 'i', an index of 'loops', return a character vector
    #   whose elements represent lines of bash code. This code creates an
    #   array (the contents of loops[[i]]) and subsets it appropriately
    #   given the array's task ID
    make_bash_statements <- function(i) {
        #   Define a bash array containing all elements of this loop
        all_variable <- sprintf(
            "all_%s=(%s)",
            names(loops)[i],
            paste(loops[[i]], collapse = " ")
        )

        #   Calculate the divisor and modulus, which determine the appropriate
        #   way to index the variable associated with this loop:
        #       index = ([SLURM_ARRAY_TASK_ID] // [divisor]) % [modulus]
        temp <- get_list_indexing(loops, i)

        #   The bash code for indexing this loop's variable given the task ID
        this_variable <- sprintf(
            "%s=${all_%s[$(( $SLURM_ARRAY_TASK_ID / %s %% %s ))]}",
            names(loops)[i],
            names(loops)[i],
            temp[["divisor"]],
            temp[["modulus"]]
        )

        return(c(all_variable, this_variable, ""))
    }

    #   Most of the script's content is created via 'job_single'
    script_core <- job_single(
        name = name,
        partition = partition,
        memory = memory,
        cores = cores,
        email = email,
        logdir = logdir,
        command = command,
        #   The number of tasks is the product of lengths of each loop
        task_num = prod(sapply(loops, length)),
        create_logdir = create_logdir
    ) |>
        #   Convert to a character vector with elements as lines of the file
        str_split("\\n")

    #   Write to /dev/null, since we'll directly pipe outputs to a file
    script_core <- script_core[[1]] |>
        str_replace("^(#SBATCH -[oe]) .*", "\\1 /dev/null")

    #   Get the numbers of key lines. We'll have to insert different
    #   pieces into this original script at these points
    set_e_line <- grep("^set -e$", script_core)
    version_line <- grep(
        "^## This script was made using slurmjobs version", script_core
    )

    script_final <- c(
        script_core[1:(set_e_line - 1)],
        #   Define the variables through which to loop, and subset based on the
        #   array task ID
        "## Define loops and appropriately subset each variable for the array task ID",
        unlist(lapply(1:length(loops), make_bash_statements)),
        #   Define the log path: will contain each subsetted variable as well as
        #   the array task ID
        "## Explicitly pipe script output to a log",
        sprintf(
            "log_path=%s/%s_${%s}_${SLURM_ARRAY_TASK_ID}.txt",
            logdir,
            name,
            paste(names(loops), collapse = "}_${")
        ),
        "",
        "{",
        script_core[set_e_line:(version_line - 1)],
        "} > $log_path 2>&1",
        "",
        script_core[version_line:length(script_core)]
    )

    ## Write each component to file?
    if (create_shell && create_script) {
        cli::cli_inform(c(
            "i" = "{format(Sys.time())} Creating the shell file
            {.file {name}.sh} and corresponding R script {.file {name}.R}."
        ))
        message(sprintf("To submit the script pair, use: sbatch %s", sh_file))
        writeLines(r_text, con = sub("\\.sh$", ".R", sh_file))
        writeLines(script_final, con = sh_file)
    } else {
        if (create_shell) {
            cli::cli_inform(c(
                "i" = "{format(Sys.time())} Creating the shell file
                {.file {name}.sh}."
            ))
            message(sprintf("To submit the script pair, use: sbatch %s", sh_file))
            writeLines(script_final, con = sh_file)
        }
        if (create_script) {
            cli::cli_inform(c(
                "i" = "{format(Sys.time())} Creating the R script
                {.file {name}.R}."
            ))
            writeLines(r_text, con = sub("\\.sh$", ".R", sh_file))
        }
    }

    ## Done!
    return(invisible(list(R = r_text, shell = script_final)))
}
