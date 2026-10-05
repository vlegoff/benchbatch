get_jobs_to_launch = function(reg, resubmit_not_finished, resubmit_errors) {
    ids = batchtools::findNotSubmitted(reg=reg)
    err =  batchtools::findErrors(reg=reg)
    not_finished = batchtools::findNotDone(reg=reg)[
        !(job.id %in% ids$job.id | job.id %in% err$job.id)
    ]
    if (resubmit_not_finished) ids = rbind(ids, not_finished)
    if (resubmit_errors) ids = rbind(ids, err)
    if(nrow(ids)==0) stop("nothing to run")
    return(ids)
}

#' @export
run = function(registry, cluster="interactive", resources=NULL,
               resubmit_not_finished=FALSE, resubmit_errors=FALSE,
               wait_for_jobs=FALSE) {

    options(batchtools.progress=FALSE)
    jobs = get_jobs_to_launch(registry, resubmit_not_finished,
        resubmit_errors)

    funcs = list(
        interactive=run_interactive,
        multicore=run_multicore,
        slurm=run_slurm,
        pegasus=run_pegasus
    )

    if (cluster %in% names(funcs)) {
        funcs[[cluster]](reg, jobs, resources)
    } else if (class(cluster)=="ClusterFunctions") {
        run_clfunc(reg, jobs, resources, clfunc, wait=wait_for_jobs)
    } else {
        stop("Unrecognized cluster")
    }

    invisible(registry)
}

run_interactive = function(reg, jobs, resources=NULL) {
    reg$cluster.functions = batchtools::makeClusterFunctionsInteractive() 
    batchtools::submitJobs(ids=jobs, reg=reg)
    invisible(reg)
}

run_multicore = function(reg, jobs, resources) {
    reg$cluster.functions = batchtools::makeClusterFunctionsMulticore(
        resources$ncpus)
    batchtools::submitJobs(ids=jobs, reg=reg)
    batchtools::waitForJobs()
    invisible(reg)
}

run_slurm = function(reg, jobs, resources) {
    defaults = list(
        template=system.file("slurm-simple.tmpl", package="benchbatch"),
        array.jobs=FALSE,
        nodename="localhost",
        scheduler.latency=1,
        fs.latency=65)
    for (n in names(defaults)) if (!n %in% names(resources)) 
        resources[[n]] = defaults[[n]]

    reg$cluster.functions = batchtools::makeClusterFunctionsSlurm(
        template=resources$template,
        array.job=resources$array.jobs,
        nodename=resources$nodename,
        scheduler.latency=resources$scheduler.latency,
        fs.latency=resources$fs.latency)

    if ("n.chunks" %in% names(resources)) {
        jobs = jobs[,list(
            job.id=job.id,
            chunk=batchtools::chunk(job.id, n.chunks=resources$n.chunks,
                shuffle=TRUE)
        )]
    } else if ("chunk.size" %in% names(resources)) {
        jobs = jobs[,list(
            job.id=job.id,
            chunk=batchtools::chunk(job.id, chunk.size=resources$chunk.size,
                shuffle=TRUE)
        )]
    }
    batchtools::submitJobs(ids=jobs, resources=resources, reg=reg)

    invisible(reg)
}

run_pegasus = function(reg, jobs, resources) {

    defaults = list(
        template=system.file("pegasus-simple.tmpl", package="benchbatch"),
        walltime=7200,
        CpW=1,
        ntasks=1)
    for (n in names(defaults)) if (!n %in% names(resources)) 
        resources[[n]] = defaults[[n]]

    pegasus_dir = paste0(reg$file.dir, "/pegasus")
    if (dir.exists(pegasus_dir)) {
        unlink(pegasus_dir, recursive=TRUE)
    }
    dir.create(pegasus_dir)

    # need more info than only ids (e.g hashes)
    jobs = batchtools::getJobTable(ids=jobs, reg=reg)

    #manually creating batchtools rds and pegasus DAG to run them
    dag = vector("character", nrow(jobs))
    for (i in 1:nrow(jobs)) {
        collection = batchtools::makeJobCollection(jobs[i, job.id])
        collection_file = paste0(reg$file.dir, "/pegasus/",
            collection$job.hash[1], ".rds")
        if(is.na(jobs[i, job.hash]))
            jobs[i, job.hash := collection$job.hash[1]]
        saveRDS(collection, collection_file)
        dag[i] = paste0("TASK ", collection$job.hash[1], " -c ", resources$CpW,
            " bash -Eeo pipefail -c ",
            "\"Rscript -e \\\'batchtools::doJobCollection(\\\"", 
            collection_file, "\\\")\\\'\"")
        reg$status[i, submitted := as.numeric(Sys.time())]
    }
    fileConn = file(paste0(reg$file.dir, "/pegasus/tasks.dag"))
    writeLines(dag, fileConn)
    close(fileConn)

    #creating shell script to run pegasus with asked resources
    brew_env = new.env()
    brew_env$resources = resources
    brew_env$job = list(
        registry=basename(reg$file.dir),
        dag=base::normalizePath(paste0(reg$file.dir, "/pegasus/tasks.dag"))
    )
    brew::brew(file=resources$template,
        output=paste0(pegasus_dir, "/launcher.sh"),
        envir=brew_env)

    #Running pegasus, specific to INTI, maybe works at TGCC
    system("module load pegasus")
    system(paste0("ccc_msub ", pegasus_dir, "/launcher.sh"))

    batchtools::saveRegistry(reg=reg)
    invisible(reg)

}

run_clfunc = function(regs, jobs, resources, clfunc, wait=FALSE) {
    reg$cluster.functions = clfunc
    batchtools::submitJobs(ids=jobs, resources=resources, reg=reg)
    if (wait) batchtools::waitForJobs()
    invisible(reg)
}
