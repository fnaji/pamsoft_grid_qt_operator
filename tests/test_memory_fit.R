# Unit tests for memory_fit.R. Run from the repository root:
#   Rscript tests/test_memory_fit.R
# Inside the operator image, with a cgroup limit, the last section also checks
# the live cgroup readers:
#   docker run --rm --memory 2500m -v "$PWD":/op -w /op \
#     --entrypoint Rscript pamgene/pamsoft_grid_qt_operator:1.4.2 tests/test_memory_fit.R

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(), value = TRUE))), "..", "memory_fit.R"))

approx <- function(a, b, tol = 0.05) abs(a - b) <= tol * abs(b)
GB <- 1e9

# ---- model against recorded bionavigator peaks (stats_d_actual_ram_peak_anon)
stopifnot(approx(pg_estimate_peak_bytes(98496, 4),   1.84 * GB))
stopifnot(approx(pg_estimate_peak_bytes(1145664, 4), 2.17 * GB))
stopifnot(approx(pg_estimate_peak_bytes(4582656, 1), 2.02 * GB))
stopifnot(approx(pg_estimate_peak_bytes(4582656, 4), 3.29 * GB))

# ---- resource request
r <- pg_resource_request(n_rows = 4582656, n_groups = 40)
stopifnot(r$nCpus == 4L)                                   # capped at PG_MAX_WORKERS
stopifnot(r$ram + r$ram_per_cpu * r$nCpus > 3.29 * GB * 1.4) # booking clears the recorded peak with margin
stopifnot(pg_resource_request(n_rows = 1000, n_groups = 2)$nCpus == 2L)
stopifnot(pg_resource_request(n_rows = 1000, n_groups = 0)$nCpus == 1L)
small <- pg_resource_request(n_rows = 98496, n_groups = 12)
stopifnot(small$ram + small$ram_per_cpu * small$nCpus < 3.5 * GB) # small inputs stay on the small pool

# ---- fitting workers into a limit
# The 2026-09-12 kill: 2.5 GB cap, 4 cores, R parent already at 1.43 GB -> 1 worker
stopifnot(pg_fit_workers(4, 2.5 * GB, 1.43 * GB) == 1L)
# Typical run: 2.5 GB cap, small parent -> all 4 workers
stopifnot(pg_fit_workers(4, 2.5 * GB, 0.25 * GB) == 4L)
# 8 GB cap with the big input -> all 4 workers
stopifnot(pg_fit_workers(4, 8 * GB, 1.43 * GB) == 4L)
# Never above the cores, never below one
stopifnot(pg_fit_workers(2, 100 * GB, 0) == 2L)
stopifnot(pg_fit_workers(4, 1 * GB, 0.9 * GB) == 1L)
stopifnot(pg_fit_workers(0, 8 * GB, 0) == 1L)
# Unknown limit or usage -> cores unchanged / usage treated as zero
stopifnot(pg_fit_workers(4, NA_real_, 1.43 * GB) == 4L)
stopifnot(pg_fit_workers(4, 2.5 * GB, NA_real_) == 4L)

# ---- cgroup readers against a fake sysfs
fake <- function(files) {
  root <- tempfile("cg")
  for (p in names(files)) {
    dir.create(dirname(file.path(root, p)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[p]], file.path(root, p))
  }
  root
}
proc_host <- tempfile(); writeLines("0::/libpod_parent/libpod-abc", proc_host)
proc_priv <- tempfile(); writeLines("0::/", proc_priv)
proc_v1   <- tempfile(); writeLines(c("12:memory:/docker/abc", "1:name=systemd:/x"), proc_v1)

# v2, host cgroup namespace (what podman gives on the Tercen workers)
root <- fake(list("libpod_parent/libpod-abc/memory.max" = "2621440000",
                  "libpod_parent/libpod-abc/memory.stat" = c("anon 1500000000", "file 900000000"),
                  "memory.stat" = "anon 999999999999"))
stopifnot(pg_cgroup_memory_limit(root, proc_host) == 2621440000)
stopifnot(pg_cgroup_anon_bytes(root, proc_host) == 1500000000)

# v2, private cgroup namespace (docker default)
root <- fake(list("memory.max" = "314572800", "memory.stat" = c("anon 237568", "file 0")))
stopifnot(pg_cgroup_memory_limit(root, proc_priv) == 314572800)
stopifnot(pg_cgroup_anon_bytes(root, proc_priv) == 237568)

# v2, no limit
root <- fake(list("memory.max" = "max"))
stopifnot(is.na(pg_cgroup_memory_limit(root, proc_priv)))

# v1
root <- fake(list("memory/memory.limit_in_bytes" = "2621440000"))
stopifnot(pg_cgroup_memory_limit(root, proc_v1) == 2621440000)
root <- fake(list("memory/memory.limit_in_bytes" = "9223372036854771712"))
stopifnot(is.na(pg_cgroup_memory_limit(root, proc_v1)))

# nothing readable -> NA limit, RSS fallback for usage
root <- fake(list())
stopifnot(is.na(pg_cgroup_memory_limit(root, tempfile())))
status <- tempfile(); writeLines(c("Name:\tR", "VmRSS:\t  1024 kB"), status)
stopifnot(pg_cgroup_anon_bytes(root, tempfile(), status) == 1024 * 1024)

# ---- plan + log lines
msgs <- character(0)
n <- pg_plan_workers(4, 40, log = function(m) msgs <<- c(msgs, m),
                     limit_bytes = 2.5 * GB, used_bytes = 1.43 * GB)
stopifnot(n == 1L, length(msgs) == 2, grepl("1 of 4 cores", msgs[1]), grepl("Reduced parallelism", msgs[2]))
msgs <- character(0)
n <- pg_plan_workers(4, 2, log = function(m) msgs <<- c(msgs, m),
                     limit_bytes = 8 * GB, used_bytes = 0.3 * GB)
stopifnot(n == 2L, length(msgs) == 1)   # fewer groups than cores, no warning

cat("memory_fit unit tests: OK\n")

# ---- live readers (informational; values depend on where this runs)
cat(sprintf("live: cgroup path=%s limit=%s anon=%s\n",
            paste(pg_cgroup_path(), collapse = ""),
            format(pg_cgroup_memory_limit(), big.mark = ","),
            format(pg_cgroup_anon_bytes(), big.mark = ",")))
