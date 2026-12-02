#' Create a batchtools registry and fill it with the benchmark jobs
#'
#' Creates a new \pkg{batchtools} experiment registry and registers one job
#' per combination of task, learner and resampling iteration, using
#' \pkg{mlr3batchmark}. Nothing is run: use \code{\link{run}} to submit the
#' jobs.
#'
#' The registry is created in the current working directory, which is also
#' stored as the registry's work directory, and the \pkg{data.table} package
#' is added to the packages loaded by the jobs. Cluster functions are not set
#' here (see \code{\link{run}}). The registry is saved to disk before
#' returning.
#'
#' @param registry Name of the registry directory, relative to the current
#'   working directory. It must not exist yet, otherwise an error is raised.
#' @param tasks List of \pkg{mlr3} tasks, as returned in \code{$tasks} by
#'   \code{\link{parse_data}}.
#' @param learners List of \pkg{mlr3} learners, as returned by
#'   \code{\link{parse_learners}}.
#' @param cv Resampling definition, as returned in \code{$cv} by
#'   \code{\link{parse_data}}: a list with elements \code{cv} (the resampling
#'   object, or one instantiated resampling per task if paired) and
#'   \code{paired} (logical).
#' @param store_models Logical. Whether the fitted models are kept in the
#'   results of each job. Default \code{FALSE}, which keeps results small.
#'
#' @return The \pkg{batchtools} \code{ExperimentRegistry} holding the
#'   registered (not yet submitted) jobs.
#'
#' @seealso \code{\link{parse_data}}, \code{\link{run}},
#'   \code{\link{benchmark_status}}
#' @export
populate = function(registry, tasks, learners, cv, store_models=FALSE) {
    registry_dir = file.path(getwd(), registry)
    
    # Loading batchtools registry
    if (dir.exists(registry_dir)) { # registry must not exist
        stop("registry must not already exists")
    } else { # ignoring cluster functions for now
        reg <- batchtools::makeExperimentRegistry(registry_dir)
    }
    reg$work.dir <- getwd()
    reg$packages <- c("data.table")
    options(batchtools.progress=FALSE)

    # All task x learner x resampling combinations
    design <- mlr3::benchmark_grid(tasks, learners, cv$cv, paired=cv$paired)
    mlr3batchmark::batchmark(design, store_models=store_models, reg=reg)
    batchtools::saveRegistry() 

    return(reg)
}
