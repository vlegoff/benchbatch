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
