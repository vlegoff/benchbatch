#' @export
benchmark_status = function(registry, error_messages=TRUE) {
    done = batchtools::findDone(reg=registry)
    not_sub = batchtools::findNotSubmitted(reg=registry)
    err = batchtools::findErrors(reg=registry)
    not_done = batchtools::findNotDone(reg=registry)[
        !(job.id %in% err$job.id | job.id %in% not_sub$job.id)
    ]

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
