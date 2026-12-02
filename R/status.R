#' Print a summary of the state of a benchmark
#'
#' Prints, with \code{message()} and \code{print()}, how many jobs of the
#' registry are in each state: all jobs, done, not submitted, submitted but
#' not finished (neither done nor in error) and in error. Counts are broken
#' down by learner, and also by task when a category contains fewer than 100
#' jobs (except for the overall summary and the errors, which are always by
#' learner). Empty categories are not printed.
#'
#' Note that \pkg{batchtools} functions called without an explicit
#' \code{reg} act on the current default registry, which is the most recently
#' created or loaded one.
#'
#' @param registry A \pkg{batchtools} registry, as returned by
#'   \code{\link{populate}}.
#' @param error_messages Logical. If \code{TRUE} (default), also print the
#'   unique error messages of the failed jobs.
#'
#' @return \code{NULL}, invisibly. Called for its printed output.
#'
#' @seealso \code{\link{run}}, \code{\link{collect_results}}
#' @export
benchmark_status = function(registry, error_messages=TRUE) {
    # Jobs by state; "not done" excludes errors and jobs never submitted
    done = batchtools::findDone(reg=registry)
    not_sub = batchtools::findNotSubmitted(reg=registry)
    err = batchtools::findErrors(reg=registry)
    not_done = batchtools::findNotDone(reg=registry)[
        !(job.id %in% err$job.id | job.id %in% not_sub$job.id)
    ]

    # Overall summary
    summ = batchtools::summarizeExperiments(by=c("learner_id"))
    tot = sum(summ$.count)
    message("Jobs summary:")
    print(summ)
    message(paste0("total: ", tot))
    message("")
    if (nrow(done)>0) {
        by = if(nrow(done) < 100) c("learner_id", "task_id") else "learner_id"
        summ = summarizeExperiments(done, by=by)
        tot = sum(summ$.count)
        message("Jobs done:")
        print(summ)
        message(paste0("total: ", tot))
        message("")
    }
    if (nrow(not_sub)>0) {
        by = if(nrow(not_sub) < 100) c("learner_id", "task_id") else "learner_id"
        summ = summarizeExperiments(not_sub, by=by)
        tot = sum(summ$.count)
        message("Jobs not submitted:")
        print(summ)
        message(paste0("total: ", tot))
        message("")
    }
    if (nrow(not_done)>0) {
        by = if(nrow(not_done) < 100) c("learner_id", "task_id") else "learner_id"
        summ = summarizeExperiments(not_done, by=by)
        tot = sum(summ$.count)
        message("Jobs not finished:")
        print(summ)
        message(paste0("total: ", tot))
        message("")
    }
    if (nrow(err)>0) {
        summ = summarizeExperiments(err, by=c("learner_id"))
        tot = sum(summ$.count)
        message("Errors")
        print(summ)
        message(paste0("total: ", tot))
        if (error_messages) {
            message("Error messages:")
            print(unique(getErrorMessages()$message))
        }
        message("")
    }
}
