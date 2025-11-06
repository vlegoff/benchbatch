#' @export
populate = function(registry, tasks, learners, cv, store_models=FALSE) {
 cv   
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

    design <- mlr3::benchmark_grid(tasks, learners, cv$cv, paired=cv$paired)
    mlr3batchmark::batchmark(design, store_models=store_models, reg=reg)
    batchtools::saveRegistry() 

    return(reg)
}
