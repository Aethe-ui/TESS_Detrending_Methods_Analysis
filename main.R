args <- commandArgs(trailingOnly=TRUE)
if(length(args)!=2L || args[1]!="--stage")
  stop("Usage: Rscript --vanilla main.R --stage baseline|transit|preprocess|signals|pilot|tune|test|stats|figures")
stage <- args[2]
run_scripts <- function(paths) {
  for (path in paths) {
    stopifnot(file.exists(path))
    if (path == "R/p11a.R") {
      dir.create("logs/agent_1", recursive=TRUE, showWarnings=FALSE)
      status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", path),
                        stdout="logs/agent_1/P11a.log")
    } else status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", path))
    if (status != 0L) stop("Failed script ", path)
  }
}
source("config.R")
set.seed(config$seed)
if(stage=="baseline") {
  source("tests/P00.R")
} else if(stage=="transit") {
  x <- read.csv("results/transit_generator_validation.csv")
  stopifnot(nrow(x)==12L,all(x$passed),
            setequal(paste(x$depth,x$duration),
                     with(expand.grid(config$depths,config$durations_hours),paste(Var1,Var2))))
  print(x)
} else if(stage=="preprocess") {
  source("R/01_preprocessing.R",print.eval=TRUE)
} else if(stage=="signals") {
  run_scripts(c("R/02_signal_generation.R","R/p01_regions.R","R/02_known_drifts.R",
                "tests/P03.R","R/experiment_B_inputs.R","R/p02_bank.R","tests/registry.R"))
} else if(stage=="pilot") {
  stopifnot(grepl("PASS",readLines("checkpoints/C8.md",n=1)))
  source("R/run_experiments.R")
} else if(stage=="tune") {
  stopifnot(grepl("PASS",readLines("checkpoints/C9.md",n=1)))
  run_scripts(c("R/p10a_split.R","R/tune.R"))
} else if(stage=="test") {
  stopifnot(grepl("PASS",readLines("checkpoints/C10.md",n=1)))
  h <- function(f) digest::digest(file=f,algo="sha256")
  stopifnot(h("results/locked_parameters.csv")=="001a378346f35413bfe3c5d46d6a700234a109444680db8af3b2feb4ed8e1c9f")
  run_scripts(c("R/p11a.R","R/p11a_plots.R","R/p11b_scores.R"))
} else if(stage %in% c("stats","figures")) {
  stopifnot(grepl("PASS",readLines("checkpoints/C11.md",n=1)))
  run_scripts(c("R/p12a.R","R/p12b.R"))
} else stop("Unknown stage ",stage)
