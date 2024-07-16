populate = function(registry, tasks, learners, cv, store_models=FALSE) {
    
    registry_dir = file.path(getwd(), reg_name)
    
    # Loading batchtools registry
    if (dir.exists(registry_dir)) { # registry must not exist
        stop("registry must not already exists")
    } else { # ignoring cluster functions for now
        reg <- makeExperimentRegistry(registry_dir)
    }
    reg$work.dir <- getwd()
    options(batchtools.progress=FALSE)

    design <- benchmark_grid(tasks, learners, cv$cv, paired=cv$paired)
    batchmark(design, store_models=store_models, reg=reg)
    saveRegistry() 

    return(reg)
}
