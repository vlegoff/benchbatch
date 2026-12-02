# benchbatch
 
An R package to run large [mlr3](https://mlr3.mlr-org.com) benchmarks as
[batchtools](https://mllg.github.io/batchtools/) jobs, locally or on an HPC
cluster, driven by configuration files.
 
It is the tool used to run the benchmark described in
<https://arxiv.org/abs/2611.32382>, whose code and configurations live in
[MultiOBenchmark](https://github.com/vlegoff/MultiOBenchmark).
 
## What it does
 
A benchmark is the cross product of **tasks** (datasets) x **learners** x
**resampling iterations**. benchbatch turns this into one batchtools job per
combination and gives you a small set of functions to manage the whole life
cycle:
 
| Step | Function | Purpose |
|------|----------|---------|
| 1. Parse | `parse_data()`, `parse_learners()`, `parse_measures()`, `parse_resources()` | Read the configuration file |
| 2. Populate | `populate()` | Create a batchtools registry and register all jobs |
| 3. Run | `run()` | Submit jobs (interactive, multicore, Slurm, Pegasus or custom back end) |
| 4. Monitor | `benchmark_status()` | Summarise jobs done / not submitted / unfinished / failed |
| 5. Collect | `collect_results()` | Gather scores of finished jobs (and errors of failed ones) into one `data.table` |
 
Supported task types: `regression`, `classification` and `survival`
(survival requires [mlr3proba](https://mlr3proba.mlr-org.com)).
`density` and `clustering` are not implemented yet.
 
## Installation
 
```r
# install.packages("remotes")
remotes::install_github("vlegoff/benchbatch")
```
 
Dependencies include `batchtools`, `mlr3`, `mlr3batchmark`, `mlr3misc`,
`data.table` and `brew`, plus `mlr3proba` for survival tasks.
 
## Quick start
 
### 1. Write a configuration file
 
The configuration file is a plain R script that is `source()`d. For example,
`config.R`:
 
```r
library(mlr3)
library(mlr3learners)
 
task_type = "regression"
 
datasets = list(
    dataset_a = list(path="data/a.csv", target="y"),
    dataset_b = list(path="data/b.csv", target="y", strata="group")
)
 
learners = list(
    lrn("regr.ranger", id="rf"),
    lrn("regr.glmnet", id="lasso")
)
 
measures = list(msr("regr.rmse"), msr("regr.rsq"))
 
# Optional: defaults to 10x repeated 5-fold CV
cv = rsmp("repeated_cv", repeats=10, folds=5)
 
# Optional: only used by the "multicore" / "slurm" / "pegasus" back ends
resources = list(ncpus=4)
```
 
| Object | Required | Description |
|--------|----------|-------------|
| `task_type` | yes | `"regression"`, `"classification"` or `"survival"` |
| `datasets` | yes | Named list; each element has `path` and `target` (for survival: `c(time, event)`), and optionally `strata` |
| `learners` | yes | List of mlr3 learners |
| `measures` | yes | List of mlr3 measures; their ids become result columns |
| `cv` | no | mlr3 resampling; default 10x repeated 5-fold CV |
| `paired_cv` | no | `TRUE` to use one instantiated resampling per task (default `FALSE`) |
| `folds` | no | Custom `train`/`test` indices per dataset, required when `cv$id == "custom"` (which also requires `paired_cv = TRUE`) |
| `store_models` | no | Keep fitted models in job results (default `FALSE`) |
| `resources` | no | Resources for the chosen back end (see below) |

Note that this configuration may be split into multiple configuration files for an easier management of the benchmark, e.g. separated files for
datasets, learners, measures and resources, as shown in [MultiOBenchmark](https://github.com/vlegoff/MultiOBenchmark).
 
### 2. Create the registry
 
```r
library(benchbatch)
 
data = parse_data("config.R", ncpus=4)
reg  = populate(
    registry  = "my_benchmark",           # must not already exist
    tasks     = data$tasks,
    learners  = parse_learners("config.R"),
    cv        = data$cv
)
```
 
### 3. Run the jobs
 
```r
resources = parse_resources("config.R")
 
run(reg, cluster="multicore", resources=resources)
```
 
By default only never-submitted jobs are launched. To relaunch others:
 
```r
run(reg, cluster="multicore", resources=resources,
    resubmit_not_finished=TRUE, resubmit_errors=TRUE)
```
 
### 4. Follow progress
 
```r
benchmark_status(reg)
```
 
### 5. Collect the results
 
```r
res = collect_results(reg, measures=parse_measures("config.R"),
                      chunk.size=100, verbose=TRUE)
```
 
`res` has one row per resampling iteration, with columns `uhash`, `nr`,
`task_id`, `learner_id`, `resampling_id`, `iteration` and one column per
measure. Failed jobs are appended with an `error` message and `NA` scores.
 
## Back ends
 
Selected with the `cluster` argument of `run()`:
 
| `cluster` | Description | Relevant `resources` |
|-----------|-------------|----------------------|
| `"interactive"` | Sequential, in the current R session | none |
| `"multicore"` | Parallel on the local machine; waits for completion | `ncpus` |
| `"slurm"` | Submit to Slurm using a template | `template`, `array.jobs`, `nodename`, `scheduler.latency`, `fs.latency`, `n.chunks` or `chunk.size`, plus anything your template uses |
| `"pegasus"` | Pack jobs in a Pegasus task DAG and launch with `ccc_msub` (INTI cluster; possibly TGCC) | `template`, `walltime`, `CpW`, `ntasks` |
| a `ClusterFunctions` object | Any batchtools cluster function | passed to `submitJobs()`; use `wait_for_jobs=TRUE` to block |
 
Default templates (`slurm-simple.tmpl`, `pegasus-simple.tmpl`) ship with the
package.
 
## Reproducing the paper
 
The configuration files and analysis code for the benchmark in
<https://arxiv.org/abs/2611.32382> are in
[MultiOBenchmark](https://github.com/vlegoff/MultiOBenchmark). See that
repository for instructions on running the exact experiments.
 
## Citation
 
If you use this package, please cite the paper above.
