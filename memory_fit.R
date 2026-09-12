# Memory-aware resource planning for pamsoft_grid_qt_operator.
#
# The operator quantifies one image group per pamsoft_grid (MATLAB runtime)
# process and runs up to one process per CPU it was given. Each process is a
# fixed memory cost on top of the R parent, and the R parent grows with the
# crosstab. Before this file the operator asked for a constant
# 500 MB + 500 MB/CPU and started one process per CPU regardless of how much
# memory the container actually had. On a 4.6 M-row input that put ~3.3 GB of
# anonymous memory into a 2.5 GB cgroup and the kernel killed the run
# (exit code 137).
#
# Model, fitted on 40 bionavigator runs (Aug-Sep 2026) using the anonymous
# memory peaks Tercen records on every task (stats_d_actual_ram_peak_anon),
# plus two controlled runs of the same 4.58 M-row input at 1 and 4 CPUs:
#
#   anon peak (bytes) ~= 0.16e9 + 320 * n_crosstab_rows + 0.42e9 * n_workers
#
# It reproduces the recorded peaks within ~5 %:
#   100 k rows, 4 workers  -> 1.87 GB predicted, 1.84 GB recorded
#   1.15 M rows, 4 workers -> 2.21 GB predicted, 2.17 GB recorded
#   4.58 M rows, 1 worker  -> 2.05 GB predicted, 2.02 GB recorded
#   4.58 M rows, 4 workers -> 3.31 GB predicted, 3.29 GB recorded
#
# Two things are done with it:
#   1. pg_resource_request(): ask the platform for a booking that fits the
#      input (ctx$requestResources). Servers that honour the request move the
#      task to a big enough worker.
#   2. pg_plan_workers(): whatever cgroup limit the container ends up with,
#      start only as many pamsoft_grid processes as fit. The run degrades to
#      fewer parallel workers instead of being OOM-killed.

PG_PARENT_BASE_BYTES    <- 0.16e9  # R session, libraries, small tables
PG_PARENT_PER_ROW_BYTES <- 320     # crosstab row held by the R parent
PG_WORKER_BYTES         <- 0.42e9  # anonymous memory of one pamsoft_grid process
PG_HEADROOM_BYTES       <- 0.35e9  # parent growth during quantification + output join
PG_BOOKING_SAFETY       <- 1.5     # booking / anonymous peak: room for page cache and spikes
PG_MAX_WORKERS          <- 4L      # cap on parallel pamsoft_grid processes requested

# Expected anonymous memory of the R parent for a crosstab of n_rows rows.
pg_estimate_parent_bytes <- function(n_rows) {
  PG_PARENT_BASE_BYTES + PG_PARENT_PER_ROW_BYTES * as.numeric(n_rows)
}

# Expected anonymous peak of the whole container.
pg_estimate_peak_bytes <- function(n_rows, n_workers) {
  pg_estimate_parent_bytes(n_rows) + PG_WORKER_BYTES * max(1L, as.integer(n_workers))
}

# What to ask the platform for. Tercen books base + per_cpu * cpus, so the
# per-CPU term is the worker cost and the base is the parent plus headroom,
# both scaled by the booking safety factor.
pg_resource_request <- function(n_rows, n_groups) {
  n_cpus <- max(1L, min(as.integer(n_groups), PG_MAX_WORKERS))
  list(
    nCpus = n_cpus,
    ram = ceiling(PG_BOOKING_SAFETY * (pg_estimate_parent_bytes(n_rows) + PG_HEADROOM_BYTES)),
    ram_per_cpu = ceiling(PG_BOOKING_SAFETY * PG_WORKER_BYTES)
  )
}

# ---- cgroup introspection ---------------------------------------------------

pg_read_first_line <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  out <- tryCatch(readLines(path, n = 1, warn = FALSE), error = function(e) character(0))
  if (length(out) == 0) NA_character_ else out[[1]]
}

# Path of this process' cgroup (v2 unified line "0::/path"). "/" when the
# container has its own cgroup namespace, the host path otherwise.
pg_cgroup_path <- function(proc_cgroup = "/proc/self/cgroup") {
  if (!file.exists(proc_cgroup)) return(NULL)
  lines <- tryCatch(readLines(proc_cgroup, warn = FALSE), error = function(e) character(0))
  unified <- grep("^0::", lines, value = TRUE)
  if (length(unified) == 0) return(NULL)
  sub("^0::", "", unified[[1]])
}

# Hard memory limit of the container in bytes, NA when unlimited or unknown.
# Tries cgroup v2 at the process' own path (works with host and private cgroup
# namespaces), then cgroup v1.
pg_cgroup_memory_limit <- function(cgroup_root = "/sys/fs/cgroup",
                                   proc_cgroup = "/proc/self/cgroup") {
  candidates <- character(0)
  path <- pg_cgroup_path(proc_cgroup)
  if (!is.null(path)) candidates <- c(candidates, file.path(cgroup_root, path, "memory.max"))
  candidates <- c(candidates,
                  file.path(cgroup_root, "memory.max"),
                  file.path(cgroup_root, "memory", "memory.limit_in_bytes"))
  candidates <- gsub("//+", "/", candidates)
  for (f in candidates) {
    v <- pg_read_first_line(f)
    if (is.na(v)) next
    if (v == "max") return(NA_real_)
    n <- suppressWarnings(as.numeric(v))
    if (is.na(n)) next
    # cgroup v1 reports "no limit" as a huge number
    if (n >= 2^60) return(NA_real_)
    return(n)
  }
  NA_real_
}

# Anonymous memory currently charged to the container, in bytes. Anonymous
# memory is what the OOM killer cannot reclaim; page cache is left out on
# purpose. Falls back to this process' resident size when the cgroup files are
# not readable.
pg_cgroup_anon_bytes <- function(cgroup_root = "/sys/fs/cgroup",
                                 proc_cgroup = "/proc/self/cgroup",
                                 proc_status = "/proc/self/status") {
  candidates <- character(0)
  path <- pg_cgroup_path(proc_cgroup)
  if (!is.null(path)) candidates <- c(candidates, file.path(cgroup_root, path, "memory.stat"))
  candidates <- c(candidates, file.path(cgroup_root, "memory.stat"))
  candidates <- gsub("//+", "/", candidates)
  for (f in candidates) {
    if (!file.exists(f)) next
    lines <- tryCatch(readLines(f, warn = FALSE), error = function(e) character(0))
    anon <- grep("^anon ", lines, value = TRUE)
    if (length(anon) == 1) {
      n <- suppressWarnings(as.numeric(sub("^anon ", "", anon)))
      if (!is.na(n)) return(n)
    }
  }
  rss <- pg_read_status_kb(proc_status, "VmRSS")
  if (is.na(rss)) NA_real_ else rss * 1024
}

pg_read_status_kb <- function(proc_status, key) {
  if (!file.exists(proc_status)) return(NA_real_)
  lines <- tryCatch(readLines(proc_status, warn = FALSE), error = function(e) character(0))
  hit <- grep(paste0("^", key, ":"), lines, value = TRUE)
  if (length(hit) == 0) return(NA_real_)
  suppressWarnings(as.numeric(gsub("[^0-9]", "", hit[[1]])))
}

# ---- planning ---------------------------------------------------------------

# Number of pamsoft_grid processes that fit next to what is already in use.
# Never below 1, never above n_cores. Unknown limit -> n_cores unchanged.
pg_fit_workers <- function(n_cores, limit_bytes, used_bytes,
                           worker_bytes = PG_WORKER_BYTES,
                           headroom_bytes = PG_HEADROOM_BYTES) {
  n_cores <- max(1L, as.integer(n_cores))
  if (is.na(limit_bytes) || limit_bytes <= 0) return(n_cores)
  if (is.na(used_bytes) || used_bytes < 0) used_bytes <- 0
  free <- limit_bytes - used_bytes - headroom_bytes
  fits <- as.integer(floor(free / worker_bytes))
  max(1L, min(n_cores, fits))
}

# Decide how many pamsoft_grid processes to run in parallel and say why.
# `log` receives one human-readable line; ctx$log is the natural choice.
pg_plan_workers <- function(n_cores, n_groups, log = message,
                            limit_bytes = pg_cgroup_memory_limit(),
                            used_bytes = pg_cgroup_anon_bytes()) {
  wanted <- max(1L, min(as.integer(n_cores), as.integer(n_groups)))
  n <- pg_fit_workers(wanted, limit_bytes, used_bytes)
  gb <- function(x) if (is.na(x)) "unknown" else sprintf("%.2f GB", x / 1e9)
  log(sprintf(
    "pamsoft_grid workers: %d of %d cores (%d image groups); memory limit %s, in use %s, %s per worker",
    n, as.integer(n_cores), as.integer(n_groups), gb(limit_bytes), gb(used_bytes), gb(PG_WORKER_BYTES)))
  if (n < wanted) {
    log(sprintf(
      "Reduced parallelism to fit the %s memory limit; give the step at least %s of RAM to run %d workers",
      gb(limit_bytes), gb(PG_BOOKING_SAFETY * (used_bytes + PG_HEADROOM_BYTES + PG_WORKER_BYTES * wanted)), wanted))
  }
  n
}
