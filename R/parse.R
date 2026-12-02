#' Parse the datasets, tasks and resampling scheme of a benchmark config
#'
#' Sources a benchmark configuration file, reads every dataset it declares,
#' turns each one into an \pkg{mlr3} task and builds the resampling
#' (cross-validation) scheme to use for the benchmark.
#'
#' The configuration file is evaluated with \code{source()} and must define:
#' \describe{
#'   \item{\code{datasets}}{A named list, one element per dataset. Each element
#'     is a list with
#'     \code{path} (file read with \code{data.table::fread}),
#'     \code{target} (name of the target column; for survival tasks a
#'     length-2 vector \code{c(time, event)}) and, optionally,
#'     \code{strata} (column names used to stratify resampling).}
#'   \item{\code{task_type}}{One of \code{"regression"},
#'     \code{"classification"} or \code{"survival"} (the latter requires
#'     \pkg{mlr3proba}). \code{"density"} and \code{"clustering"} are
#'     recognised but not yet implemented.}
#' }
#' and may define:
#' \describe{
#'   \item{\code{cv}}{An \pkg{mlr3} \code{Resampling} object. Defaults to
#'     10 times repeated 5-fold CV (\code{rsmp("repeated_cv", repeats=10,
#'     folds=5)}). If \code{cv$id == "custom"}, \code{paired_cv} must be
#'     \code{TRUE} and \code{folds} must be provided.}
#'   \item{\code{paired_cv}}{Logical, default \code{FALSE}. Passed on to
#'     \code{mlr3::benchmark_grid()} (see \code{\link{populate}}): if
#'     \code{TRUE}, \code{cv} is a list with one instantiated resampling per
#'     task, in the same order as \code{datasets}.}
#'   \item{\code{folds}}{Only for custom resampling: a named list (names equal
#'     to those of \code{datasets}) whose elements hold the \code{train} and
#'     \code{test} row indices of each fold.}
#'   \item{\code{store_models}}{Logical, default \code{FALSE}. Defined for
#'     the config file's convenience; \code{parse_data} does not use it.}
#' }
#'
#' @param config_file Path to the R configuration file described above.
#' @param ncpus Number of cores used (via \code{parallel::mclapply}) to build
#'   the tasks. Default 1.
#'
#' @return A list with two elements:
#' \describe{
#'   \item{\code{tasks}}{Named list of \pkg{mlr3} tasks, one per dataset.}
#'   \item{\code{cv}}{A list \code{list(cv=, paired=)} with the resampling
#'     object(s) and the paired flag, ready to be given as the \code{cv}
#'     argument of \code{\link{populate}}.}
#' }
#'
#' @seealso \code{\link{parse_learners}}, \code{\link{parse_measures}},
#'   \code{\link{parse_resources}}, \code{\link{populate}}
#' @export
parse_data = function(config_file, ncpus=1) {
    # The config file defines datasets, task_type, cv, ... in this function's
    # environment
    source(config_file)

    # Parsing for datasets: check required fields and read the data
    for (d in names(datasets)) {
        if (!all(c("target", "path") %in% names(datasets[[d]]))) {
            stop(paste0("dataset ", d, " lacks either target or path"))
        }
        datasets[[d]]$x = data.table::fread(datasets[[d]]$path)
        if (!all(datasets[[d]]$target %in% colnames(datasets[[d]]$x))) {
            stop(paste0("targets ",
                    paste(datasets[[d]]$target, collapse=" "), 
                    " are not in dataset ", d))
        }
    }

    # Task constructor for each supported task type
    task_functions = list(
        regression=mlr3::as_task_regr,
        classification=mlr3::as_task_classif
    )
    # Parsing for datasets
    if (require(mlr3proba))
        task_functions[["survival"]] = mlr3proba::as_task_surv

    if (task_type %in% names(task_functions)) {
        create_task = task_functions[[task_type]]
    } else if (task_type %in% c("density", "clustering")) {
        stop(paste0("task type ", task_type, " not yet implemented"))
    } else if (task_type == "survival") {
        stop("mlr3poba needs to be installed")
    } else {
        stop(paste0("task type ", task_type, " not recognized"))
    }

    # Defining the tasks (one per dataset, built in parallel)
    tasks <- parallel::mclapply(names(datasets),
        function(d) {
            parms = if (task_type == "survival") {
                list(
                    x=datasets[[d]]$x,
                    time=datasets[[d]]$target[1],
                    event=datasets[[d]]$target[2],
                    type="right",
                    id=d
                )
            } else if (task_type=="regression" | task_type=="classification") {
                list(
                    x=datasets[[d]]$x,
                    target=datasets[[d]]$target,
                    id=d
                )
            } else {
                stop("something went really wrong")
            }
            tsk = mlr3misc::invoke(create_task, .args=parms)
            for (s in datasets[[d]]$strata) {
                tsk$add_strata(s)
            }
            tsk
        },
        mc.cores=ncpus)
    names(tasks) <- names(datasets)

    # Parsing for CV definition
    # Optional settings default to FALSE when absent from the config
    paired_cv = ifelse(!exists("paired_cv"), FALSE, paired_cv)
    store_models = ifelse(!exists("store_models"), FALSE, store_models)
    # check if cv has been defined in config
    # mainly for backward compatibility
    if(!exists("cv")) {
        # default: 10x repeated 5-fold CV
        cv = mlr3::rsmp("repeated_cv", repeats=10, folds=5)
    } else if (cv$id=="custom") {
        # custom folds: one instantiated resampling per task
        if(!paired_cv) stop("cv is custom but not paired")
        if(!exists("folds")) stop("cv is custom but no folds are provided")
        if(!length(folds)==length(datasets)) stop("wrong number of resamplings")
        cv = vector("list", length=length(tasks)) 
        for(i in seq_along(tasks)) {
            #d = datasets[i]
            d = names(tasks)[i]
            cv[[i]] = mlr3::rsmp("custom")$instantiate(tasks[[d]],
                train=folds[[d]]$train, test=folds[[d]]$test)
        }
    } else {
        cv = cv
    }
    return(list(tasks=tasks, cv=list(cv=cv, paired=paired_cv)))
}

#' Parse the learners of a benchmark config
#'
#' Sources a benchmark configuration file and returns the \code{learners}
#' object it defines.
#'
#' @param config_file Path to the R configuration file. It must define
#'   \code{learners}, typically a list of \pkg{mlr3} \code{Learner} objects
#'   (or \code{AutoTuner}s) to compare.
#'
#' @return The \code{learners} object defined in the configuration file,
#'   unchanged.
#'
#' @seealso \code{\link{parse_data}}, \code{\link{populate}}
#' @export
parse_learners = function(config_file) {
    source(config_file)
    return(learners)
}

#' Parse the performance measures of a benchmark config
#'
#' Sources a benchmark configuration file and returns the \code{measures}
#' object it defines.
#'
#' @param config_file Path to the R configuration file. It must define
#'   \code{measures}, typically a list of \pkg{mlr3} \code{Measure} objects.
#'   Their ids become the score columns returned by
#'   \code{\link{collect_results}}.
#'
#' @return The \code{measures} object defined in the configuration file,
#'   unchanged.
#'
#' @seealso \code{\link{collect_results}}
#' @export
parse_measures = function(config_file) {
    source(config_file)
    return(measures)
}

#' Parse the computing resources of a benchmark config
#'
#' Sources a benchmark configuration file and returns the \code{resources}
#' object it defines.
#'
#' @param config_file Path to the R configuration file. It must define
#'   \code{resources}, a named list of resource requests (e.g. \code{ncpus},
#'   \code{walltime}, \code{n.chunks}, \code{chunk.size}, \code{template}).
#'   The recognised names depend on the cluster back end, see
#'   \code{\link{run}}.
#'
#' @return The \code{resources} object defined in the configuration file,
#'   unchanged.
#'
#' @seealso \code{\link{run}}
#' @export
parse_resources = function(config_file) {
    source(config_file)
    return(resources)
}
