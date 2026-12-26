# Run from the repository root after installing the modified animint2:
# Rscript .ci/benchmarks/common-chunk.R BASELINE_REV [REPETITIONS]
# Example baseline: a938bfda0df4a8e8a337b1321fa294708895c47b
# Uses identical inputs, one data.table thread, and checks full output equality.
args <- commandArgs(TRUE)
stopifnot(length(args) >= 1L)
repetitions <- if(length(args) > 1L) as.integer(args[2]) else 3L
stopifnot(repetitions > 0L)
library(data.table)
setDTthreads(1)
old <- new.env(parent=asNamespace("animint2"))
source.text <- system2("git", c("show", shQuote(paste0(args[1], ":R/z_animintHelpers.R"))),
                       stdout=TRUE)
stopifnot(is.null(attr(source.text, "status")))
eval(parse(text=source.text), old)
old$getCommonChunk <- compiler::cmpfun(old$getCommonChunk)
current <- getFromNamespace("getCommonChunk", "animint2")
make_input <- function(n, common=TRUE){
  x <- data.table(group=rep(seq_len(n), each=20),
                  selected=rep(rep(1:5, each=4), n),
                  x=rep(c(0, 1, 1, 0), n*5),
                  y=rep(c(0, 0, 1, 1), n*5),
                  fill=rep(rep(1:5, each=4), n))
  if(!common) x[, `:=`(x=x+selected, y=y+selected)]
  x
}
results <- list()
for(scenario in c("numeric-common", "numeric-varied", "mixed-common"))
for(n in c(50L, 200L, 1000L)){
  common <- scenario != "numeric-varied"
  input <- make_input(n, common)
  if(scenario == "mixed-common") input[, fill := as.character(fill)]
  run <- function(fun) fun(copy(input), "selected", list(group="group"))
  before <- run(old$getCommonChunk)
  after <- run(current)
  stopifnot(isTRUE(all.equal(before, after)))
  if(common) stopifnot(!is.null(after), nrow(after$common) == 4*n)
  times <- replicate(repetitions, {
    gc()
    c(R=system.time(run(old$getCommonChunk))[["elapsed"]],
      CPP=system.time(run(current))[["elapsed"]])
  })
  med <- apply(times, 1, median)
  results[[length(results)+1L]] <- data.frame(
    scenario, groups=n, rows=nrow(input), R_seconds=med[1],
    CPP_seconds=med[2], speedup=unname(med[1]/med[2]))
}
print(do.call(rbind, results), row.names=FALSE)
print(sessionInfo())
