#' Collect the results of a benchmark into a single table
#'
#' Reads the results of all finished jobs of a registry, computes the given
#' performance measures for every resampling iteration and returns them as one
#' \code{data.table}. Jobs that failed are appended with their error message
#' and \code{NA} for the measures, so that failures remain visible in the
#' final table.
#'
#' Results are loaded in chunks of \code{chunk.size} jobs to limit memory use.
#'
#' @param registry A \pkg{batchtools} registry, as returned by
#'   \code{\link{populate}}.
#' @param measures List of \pkg{mlr3} \code{Measure} objects, as returned by
#'   \code{\link{parse_measures}}. One column per measure id is returned.
#' @param chunk.size Number of finished jobs loaded and scored at a time.
#'   Default 100.
#' @param rds Optional path to an existing directory. If not \code{NULL}, the
#'   \code{BenchmarkResult} of each chunk is also saved there as
#'   \code{<registry>_results_<chunk>.rds}. Experimental: not finished.
#' @param verbose Logical. Print the chunk progress. Default \code{FALSE}.
#'
#' @return A \code{data.table} with one row per job (resampling iteration)
#'   and columns \code{uhash}, \code{nr}, \code{task_id}, \code{learner_id},
#'   \code{resampling_id}, \code{iteration} and one column per measure. Rows
#'   of failed jobs additionally have an \code{error} column (\code{NA} for
#'   the other rows); for them \code{uhash} holds the job name and the
#'   measures are \code{NA}.
#'
#' @seealso \code{\link{parse_measures}}, \code{\link{benchmark_status}}
#' @export
collect_results = function(registry, measures, chunk.size=100, rds=NULL,
    verbose=FALSE) {

    options(batchtools.progress=FALSE)
    done = batchtools::findDone(reg=registry)$job.id
    done = split(done, ceiling(seq_along(done)/chunk.size))
    bmrdt = vector("list", length(done))
    for (i in seq_along(done)) {
        if (verbose)
            message(sprintf("%d/%d chunks", i, length(done)))

        bmr <- mlr3batchmark::reduceResultsBatchmark(done[[i]],
            store_backends=TRUE)

        if (!is.null(rds)) {
            # not finished, add path to rds as param
            saveRDS(bmr, sprintf("%/s/%s_results_%06d.rds", rds,
                basename(registry$file.dir), i))
        }

        cols = c("uhash", "nr", "task_id", "learner_id", "resampling_id",
                 "iteration", sapply(measures, `[[`, "id"))
        bmrdt[[i]] = bmr$score(measures)[,..cols] 
    }
    bmrdt = data.table::rbindlist(bmrdt)

    # Adding failed jobs to table
    if(nrow(batchtools::findErrors(reg=registry)) > 0) {
        err = batchtools::unwrap(batchtools::getJobTable(
            batchtools::findErrors(reg=registry)))[,
                .(job.name, repl, task_id, learner_id, resampling_id, error)
            ]
        colnames(err)[colnames(err) == "job.name"] = "uhash"
        colnames(err)[colnames(err) == "repl"] = "iteration"
        # fill to put NA for missing measures
        bmrdt = rbindlist(list(bmrdt, err), fill=TRUE)
    }

    return(bmrdt)

}
