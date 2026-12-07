# Parallel lapply with forked workers pinned to their own CPU (used by analysis/02_run_simulations.R)
#
# Why: parallel::mclapply() leaves the placement of its forked workers to the Linux scheduler. On a shared node
# whose CPUs of the job are spread over several NUMA nodes, the kernel can put all new workers on the few CPUs of
# the job in one NUMA node and not move them away (seen on cnode16, 2026-12-07: 16 workers on 2 of 16 CPUs,
# each at 12.5% CPU, bands 3-8 times slower; the kernel picks the NUMA node with the most idle CPUs of the whole
# node, also those of other jobs). Pinning each worker to one CPU of the job avoids this.

#' lapply(X, FUN) in parallel: one forked R process per element (as mclapply(mc.preschedule = FALSE)), at most
#' `ncores` at a time, each pinned to its own CPU of the process' CPU set (e.g. the CPUs of the SLURM job)
#'
#' @param X list or vector
#' @param FUN function of one element of X
#' @param ncores number of parallel workers (at most the number of CPUs the process may use)
#' @return list in the order of X: the value of FUN; a "try-error" where FUN failed; NULL where the worker died
#'   without a result (e.g. killed when out of memory). With ncores = 1 or a single element, as mclapply():
#'   lapply() in the calling process (no fork; an error in FUN stops at once, e.g. interactively in RStudio)
lapply_pinned <- function(X, FUN, ncores) {
  if (ncores < 2 || length(X) < 2) return(lapply(X, FUN))
  cpus <- parallel::mcaffinity()                       # CPUs the process may use (1-based, as mcaffinity() takes them)
  if (is.null(cpus)) {                                 # affinity not supported (only Linux): not pinned
    return(parallel::mclapply(X, FUN, mc.cores = ncores, mc.preschedule = FALSE))
  }
  cpus <- cpus[seq_len(min(ncores, length(cpus), length(X)))]   # one worker slot per CPU
  res  <- vector("list", length(X))
  job  <- vector("list", length(cpus))                 # running job per slot
  elem <- rep(NA_integer_, length(cpus))               # element of X per slot (NA: slot free)
  next_elem <- 1L
  n_not_pinned <- 0L
  start <- function(k) {                               # next element on slot k, pinned to CPU cpus[k]
    i <- next_elem
    # the worker also returns its CPU mask, to check the pinning
    job[[k]] <<- parallel::mcparallel(list(FUN(X[[i]]), parallel::mcaffinity()), mc.affinity = cpus[k])
    elem[k]  <<- i
    next_elem <<- next_elem + 1L
  }
  on.exit({                                            # on error or interrupt: stop and reap the workers still running
    busy <- which(!is.na(elem))
    if (length(busy) > 0) {
      tools::pskill(vapply(job[busy], \(j) j$pid, integer(1)), tools::SIGKILL)
      suppressWarnings(parallel::mccollect(job[busy], wait = TRUE))
    }
  }, add = TRUE)

  for (k in seq_along(cpus)) if (next_elem <= length(X)) start(k)
  while (any(!is.na(elem))) {
    busy <- which(!is.na(elem))
    pids <- vapply(job[busy], \(j) j$pid, integer(1))
    # results of the jobs that finished (named by process ID); NULL for a job that ended without a result.
    # The warning of mccollect() for those is not needed: they are returned as NULL
    done <- suppressWarnings(parallel::mccollect(job[busy], wait = FALSE, timeout = 60))
    if (is.null(done)) {                               # none finished within the timeout: check they still exist
      if (!any(tools::pskill(pids, 0L))) stop("lapply_pinned(): the workers ", paste(pids, collapse = " "), " are gone")
      next
    }
    for (p in names(done)) {
      k <- busy[match(as.integer(p), pids)]
      r <- done[[p]]
      if (is.list(r) && !identical(as.integer(r[[2]]), as.integer(cpus[k]))) n_not_pinned <- n_not_pinned + 1L
      res[elem[k]] <- list(if (is.list(r)) r[[1]] else r)   # list(value, CPU mask), "try-error", or NULL
      elem[k] <- NA_integer_
      if (next_elem <= length(X)) start(k)
    }
  }
  if (n_not_pinned > 0) warning(sprintf("lapply_pinned(): %i of %i workers did not run pinned to their CPU",
                                        n_not_pinned, length(X)))
  res
}
