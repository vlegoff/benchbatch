#' Select the jobs of a registry to submit (internal)
#'
#' Builds the table of job ids to launch. Jobs never submitted are always
#' included; jobs that were submitted but did not finish, and jobs that
#' ended in error, are included only on request.
#'
#' @param reg A \pkg{batchtools} registry.
#' @param resubmit_not_finished Logical. Also select jobs that were
#'   submitted but are neither done nor in error (e.g. killed by the
#'   scheduler).
#' @param resubmit_errors Logical. Also select jobs that ended in error.
#'
#' @return A \code{data.table} with a \code{job.id} column. Stops with
#'   "nothing to run" if no job is selected.
#'
#' @keywords internal
get_jobs_to_launch = function(reg, resubmit_not_finished, resubmit_errors) {
    ids = batchtools::findNotSubmitted(reg=reg)
    err =  batchtools::findErrors(reg=reg)
    # submitted, not done, and not in error
    not_finished = batchtools::findNotDone(reg=reg)[
        !(job.id %in% ids$job.id | job.id %in% err$job.id)
    ]
    if (resubmit_not_finished) ids = rbind(ids, not_finished)
    if (resubmit_errors) ids = rbind(ids, err)
    if(nrow(ids)==0) stop("nothing to run")
    return(ids)
}

#' Submit the jobs of a benchmark
#'
#' Submits the jobs of a registry created by \code{\link{populate}} using the
#' chosen back end. By default only the jobs that were never submitted are
#' launched; failed or unfinished jobs can be relaunched with the
#' \code{resubmit_*} arguments.
#'
#' Available back ends (\code{cluster}):
#' \describe{
#'   \item{\code{"interactive"}}{Jobs run one after the other in the current
#'     R session (\code{resources} unused).}
#'   \item{\code{"multicore"}}{Jobs run in parallel on the local machine and
#'     the call waits for them to finish. Uses \code{resources$ncpus}.}
#'   \item{\code{"slurm"}}{Jobs are submitted to a Slurm scheduler. Optional
#'     \code{resources}: \code{template} (default: the
#'     \code{slurm-simple.tmpl} shipped with the package), \code{array.jobs}
#'     (default \code{FALSE}), \code{nodename} (default
#'     \code{"localhost"}), \code{scheduler.latency} (default 1),
#'     \code{fs.latency} (default 65), \code{n.chunks} or \code{chunk.size}
#'     (group jobs, randomly shuffled, into chunks run as a single Slurm job;
#'     \code{n.chunks} takes precedence). All \code{resources} are also
#'     passed to the job template.}
#'   \item{\code{"pegasus"}}{Jobs are packed in a Pegasus task DAG and
#'     launched through \code{ccc_msub} (specific to the INTI cluster, and
#'     possibly TGCC). Optional \code{resources}: \code{template} (default:
#'     \code{pegasus-simple.tmpl} shipped with the package), \code{walltime}
#'     (seconds, default 7200), \code{CpW} (cores per worker, default 1),
#'     \code{ntasks} (default 1).}
#'   \item{a \pkg{batchtools} \code{ClusterFunctions} object}{Any custom
#'     cluster function; jobs are submitted with \code{resources}, and the
#'     call waits for completion if \code{wait_for_jobs} is \code{TRUE}.}
#' }
#'
#' @param registry A \pkg{batchtools} registry, as returned by
#'   \code{\link{populate}}.
#' @param cluster Back end: one of \code{"interactive"} (default),
#'   \code{"multicore"}, \code{"slurm"}, \code{"pegasus"}, or a
#'   \code{ClusterFunctions} object.
#' @param resources Named list of resources for the back end, see Details
#'   and \code{\link{parse_resources}}. Default \code{NULL}.
#' @param resubmit_not_finished Logical. Also relaunch jobs that were
#'   submitted but never finished. Default \code{FALSE}.
#' @param resubmit_errors Logical. Also relaunch jobs that ended in error.
#'   Default \code{FALSE}.
#' @param wait_for_jobs Logical. Only used with a \code{ClusterFunctions}
#'   object: wait for the jobs to finish before returning. Default
#'   \code{FALSE}.
#'
#' @return The registry, invisibly.
#'
#' @seealso \code{\link{populate}}, \code{\link{benchmark_status}},
#'   \code{\link{collect_results}}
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

#' Run jobs sequentially in the current R session (internal)
#'
#' @param reg A \pkg{batchtools} registry.
#' @param jobs Table of job ids to submit (see \code{get_jobs_to_launch}).
#' @param resources Unused; present for a common back end interface.
#'
#' @return The registry, invisibly.
#' @keywords internal
run_interactive = function(reg, jobs, resources=NULL) {
    reg$cluster.functions = batchtools::makeClusterFunctionsInteractive() 
    batchtools::submitJobs(ids=jobs, reg=reg)
    invisible(reg)
}

#' Run jobs in parallel on the local machine (internal)
#'
#' Submits the jobs with multicore cluster functions and waits for them to
#' finish.
#'
#' @param reg A \pkg{batchtools} registry.
#' @param jobs Table of job ids to submit.
#' @param resources Named list; \code{ncpus} gives the number of parallel
#'   workers.
#'
#' @return The registry, invisibly.
#' @keywords internal
run_multicore = function(reg, jobs, resources) {
    reg$cluster.functions = batchtools::makeClusterFunctionsMulticore(
        resources$ncpus)
    batchtools::submitJobs(ids=jobs, reg=reg)
    batchtools::waitForJobs(reg=reg)
    invisible(reg)
}

#' Submit jobs to a Slurm scheduler (internal)
#'
#' Fills in default resources, configures Slurm cluster functions from a
#' template, optionally groups the jobs into chunks (several jobs per Slurm
#' submission) and submits them. Does not wait for completion.
#'
#' @param reg A \pkg{batchtools} registry.
#' @param jobs Table of job ids to submit.
#' @param resources Named list. Missing entries among \code{template},
#'   \code{array.jobs}, \code{nodename}, \code{scheduler.latency} and
#'   \code{fs.latency} are given defaults (see \code{\link{run}}).
#'   \code{n.chunks} or \code{chunk.size} enable chunking. The whole list is
#'   passed to \code{batchtools::submitJobs} and so is available to the
#'   template.
#'
#' @return The registry, invisibly.
#' @keywords internal
run_slurm = function(reg, jobs, resources) {
    defaults = list(
        template=system.file("slurm-simple.tmpl", package="benchbatch"),
        array.jobs=FALSE,
        nodename="localhost",
        scheduler.latency=1,
        fs.latency=65)
    # Complete user resources with defaults
    for (n in names(defaults)) if (!n %in% names(resources)) 
        resources[[n]] = defaults[[n]]

    reg$cluster.functions = batchtools::makeClusterFunctionsSlurm(
        template=resources$template,
        array.job=resources$array.jobs,
        nodename=resources$nodename,
        scheduler.latency=resources$scheduler.latency,
        fs.latency=resources$fs.latency)

    # Group jobs in random chunks; each chunk is run as one Slurm job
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

#' Submit jobs through Pegasus (internal)
#'
#' Bypasses the standard batchtools scheduler interface: for each job, a job
#' collection is written as an \code{.rds} file in \code{<registry>/pegasus},
#' and a Pegasus task list (\code{tasks.dag}) running them with
#' \code{batchtools::doJobCollection} is generated. A launcher script is
#' then created from a brew template and submitted with \code{ccc_msub}.
#' Any previous \code{pegasus} directory in the registry is deleted. Job
#' submission times are recorded in the registry status so that the jobs
#' appear as submitted.
#'
#' Specific to the INTI cluster (possibly TGCC as well).
#'
#' @param reg A \pkg{batchtools} registry.
#' @param jobs Table of job ids to submit.
#' @param resources Named list. Missing entries among \code{template},
#'   \code{walltime} (seconds), \code{CpW} (cores per task) and \code{ntasks}
#'   are given defaults (see \code{\link{run}}). The list is available to
#'   the brew template as \code{resources}.
#'
#' @return The registry, invisibly.
#' @keywords internal
run_pegasus = function(reg, jobs, resources) {

    defaults = list(
        template=system.file("pegasus-simple.tmpl", package="benchbatch"),
        walltime=7200,
        CpW=1,
        ntasks=1)
    for (n in names(defaults)) if (!n %in% names(resources)) 
        resources[[n]] = defaults[[n]]

    # Start from a clean pegasus directory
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

#' Submit jobs with a user-supplied batchtools ClusterFunctions (internal)
#'
#' @param regs A \pkg{batchtools} registry.
#' @param jobs Table of job ids to submit.
#' @param resources Named list of resources passed to
#'   \code{batchtools::submitJobs}.
#' @param clfunc A \pkg{batchtools} \code{ClusterFunctions} object.
#' @param wait Logical. Wait for the jobs to finish before returning.
#'
#' @return The registry, invisibly.
#' @keywords internal
run_clfunc = function(reg, jobs, resources, clfunc, wait=FALSE) {
    reg$cluster.functions = clfunc
    batchtools::submitJobs(ids=jobs, resources=resources, reg=reg)
    if (wait) batchtools::waitForJobs()
    invisible(reg)
}
