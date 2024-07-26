#' @export
parse_data = function(config_file, ncpus=1) {
    source(config_file)

    # Parsing for datasets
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

    task_functions = list(
        regression=mlr3::as_task_regr,
        classification=mlr3::as_task_classif
    )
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

    # Defining the tasks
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
    paired_cv = ifelse(!exists("paired_cv"), F, paired_cv)
    store_models = ifelse(!exists("store_models"), F, store_models)
    # check if cv has been defined in config
    # mainly for backward compatibility
    if(!exists("cv")) {
        cv = rsmp("repeated_cv", repeats=10, folds=5)
    } else if (cv$id=="custom") {
        if(!paired_cv) stop("cv is custom but not paired")
        if(!exists("folds")) stop("cv is custom but no folds are provided")
        if(!length(folds)==length(datasets)) stop("wrong number of resamplings")
        cv = vector("list", length=length(tasks)) 
        for(i in seq_along(tasks)) {
            #d = datasets[i]
            d = names(tasks)[i]
            cv[[i]] = rsmp("custom")$instantiate(tasks[[d]],
                train=folds[[d]]$train, test=folds[[d]]$test)
        }
    } else {
        cv = cv
    }
    return(list(tasks=tasks, cv=list(cv=cv, paired=paired_cv)))
}

#' @export
parse_learners = function(config_file) {
    source(config_file)
    return(learners)
}

#' @export
parse_measures = function(config_file) {
    source(config_file)
    return(measures)
}

#' @export
parse_resources = function(config_file) {
    source(config_file)
    return(resources)
}
