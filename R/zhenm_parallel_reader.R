.validate_reader_threads <- function(threads) {
  if (!is.numeric(threads) || is.object(threads) || length(threads) != 1L ||
      !is.finite(threads) || threads < 1 || threads != floor(threads)) {
    stop("threads must be one positive integer.", call. = FALSE)
  }
  threads
}

.reader_cpu_budget <- function() {
  limits <- c(parallel::detectCores(logical = TRUE),
              suppressWarnings(as.numeric(Sys.getenv(c("SLURM_CPUS_PER_TASK", "SLURM_CPUS_ON_NODE")))))
  if (Sys.info()[["sysname"]] == "Linux") {
    limits <- c(limits, length(parallel::mcaffinity()))
    groups <- strsplit(readLines("/proc/self/cgroup", warn = FALSE), ":", fixed = TRUE)
    for (g in groups) {
      cgroup <- g[[3L]]
      if (g[[1L]] == "0") {
        root <- "/sys/fs/cgroup"
      } else {
        controllers <- strsplit(g[[2L]], ",", fixed = TRUE)[[1L]]
        if (!"cpu" %in% controllers) next
        mounts <- file.path("/sys/fs/cgroup", c(g[[2L]], "cpu", "cpu,cpuacct", "cpuacct,cpu"))
        root <- mounts[dir.exists(mounts)][1L]
        if (is.na(root)) next
      }
      repeat {
        here <- paste0(root, cgroup)
        if (g[[1L]] == "0") {
          file <- file.path(here, "cpu.max")
          if (file.exists(file)) {
            quota <- strsplit(readLines(file, n = 1L, warn = FALSE), " +")[[1L]]
            if (quota[[1L]] != "max") limits <- c(limits, as.numeric(quota[[1L]]) / as.numeric(quota[[2L]]))
          }
        } else {
          quota <- file.path(here, "cpu.cfs_quota_us")
          period <- file.path(here, "cpu.cfs_period_us")
          if (file.exists(quota) && file.exists(period)) {
            limits <- c(limits, scan(quota, quiet = TRUE) / scan(period, quiet = TRUE))
          }
        }
        if (cgroup == "/") break
        cgroup <- dirname(cgroup)
      }
    }
  } else if (.Platform$OS.type == "windows" && nzchar(Sys.which("powershell"))) {
    # Windows reports the process affinity mask separately from the host CPU count.
    query <- sprintf("[Convert]::ToString([System.Diagnostics.Process]::GetProcessById(%d).ProcessorAffinity.ToInt64(),2)", Sys.getpid())
    mask <- suppressWarnings(system2("powershell",
      c("-NoProfile", "-NonInteractive", "-Command", shQuote(query, type = "cmd")),
      stdout = TRUE, stderr = FALSE))
    if (length(mask) == 1L && grepl("^[01]+$", mask)) {
      limits <- c(limits, nchar(gsub("0", "", mask, fixed = TRUE)))
    }
  }
  limits <- limits[is.finite(limits) & limits > 0]
  if (!length(limits)) return(1L)
  max(1L, floor(min(limits)))
}

.native_thread_counts <- function() {
  c(data_table = data.table::getDTthreads(),
    blas = RhpcBLASctl::blas_get_num_procs(),
    openmp = RhpcBLASctl::omp_get_max_threads())
}

.set_native_thread_counts <- function(counts) {
  current <- .native_thread_counts()
  if (!is.na(counts[["openmp"]]) && !identical(current[["openmp"]], counts[["openmp"]])) {
    RhpcBLASctl::omp_set_num_threads(counts[["openmp"]])
  }
  if (!is.na(counts[["blas"]]) &&
      !identical(RhpcBLASctl::blas_get_num_procs(), counts[["blas"]])) {
    RhpcBLASctl::blas_set_num_threads(counts[["blas"]])
  }
  if (!identical(data.table::getDTthreads(), counts[["data_table"]])) {
    data.table::setDTthreads(counts[["data_table"]])
  }
  invisible(NULL)
}

.single_thread_scope <- function() {
  before <- .native_thread_counts()
  restore <- function() .set_native_thread_counts(before)
  ready <- FALSE
  on.exit(if (!ready) restore())
  limits <- before
  limits[!is.na(limits)] <- 1L
  .set_native_thread_counts(limits)
  if (any(.native_thread_counts() > 1L, na.rm = TRUE)) {
    stop("Cannot set the active native libraries to one thread.", call. = FALSE)
  }
  ready <- TRUE
  restore
}

.close_readers <- function(sessions) {
  for (session in sessions) {
    if (!is.null(session)) try(session$close(grace = 250L), silent = TRUE)
  }
}

.start_readers <- function(count) {
  thread_env <- c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1",
                  MKL_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1",
                  BLIS_NUM_THREADS = "1", R_DATATABLE_NUM_THREADS = "1")
  options <- callr::r_session_options(libpath = .libPaths(), env = thread_env,
                                      system_profile = FALSE, user_profile = FALSE)
  sessions <- vector("list", count)
  ready <- FALSE
  on.exit(if (!ready) .close_readers(sessions))
  for (i in seq_len(count)) {
    sessions[[i]] <- callr::r_session$new(options, wait = FALSE)
  }
  initialize <- function() {
    .single_thread_scope()
    NULL
  }
  deadline <- Sys.time() + 60
  for (session in sessions) {
    timeout <- as.integer(max(0, ceiling(1000 * as.numeric(deadline - Sys.time(), units = "secs"))))
    if (session$poll_process(timeout) != "ready") {
      stop("Timed out starting a reader process.", call. = FALSE)
    }
    response <- session$read()
    if (is.null(response) || response$code != session$status[["STARTED"]]) {
      stop("Could not start a reader process.", call. = FALSE)
    }
    session$call(initialize, package = "ZhenMeasure")
  }
  for (session in sessions) .reader_result(session, "worker initialization")
  ready <- TRUE
  sessions
}

.reader_result <- function(session, file) {
  repeat {
    session$poll_process(-1L)
    response <- session$read()
    if (is.null(response)) {
      if (!session$is_alive()) {
        stop("Reader process stopped while reading ", file, call. = FALSE)
      }
      next
    }
    if (response$code == session$status[["DONE"]]) {
      if (!is.null(response$error)) {
        stop("Reader failed for ", file, ": ", conditionMessage(response$error), call. = FALSE)
      }
      return(response$result)
    }
    if (response$code >= 500L) stop("Reader process stopped while reading ", file, call. = FALSE)
  }
}

.run_reader_task <- function(file, reader, args) {
  signals <- list()
  remember <- function(cnd) {
    signals[[length(signals) + 1L]] <<- cnd
  }
  started <- as.numeric(Sys.time())
  value <- tryCatch(
    withCallingHandlers(
      do.call(reader, c(list(file), args)),
      warning = function(cnd) {
        remember(cnd)
        invokeRestart("muffleWarning")
      },
      message = function(cnd) {
        remember(cnd)
        invokeRestart("muffleMessage")
      }
    ),
    error = identity
  )
  finished <- as.numeric(Sys.time())
  counts <- .native_thread_counts()
  list(value = value, signals = signals, pid = Sys.getpid(), counts = counts,
       started = started, finished = finished)
}

.read_ordered_files <- function(files, threads, reader, collect, args = list,
                                finish = NULL, first_alone = FALSE, prepare = NULL) {
  threads <- .validate_reader_threads(threads)
  restore_threads <- .single_thread_scope()
  on.exit(restore_threads(), add = TRUE)
  capacity <- if (threads == 1L || length(files) <= 1L) 1L else {
    min(threads, .reader_cpu_budget())
  }
  worker_count <- as.integer(min(capacity, length(files))) - 1L
  if (worker_count > 0L) {
    sessions <- .start_readers(worker_count)
    on.exit(.close_readers(sessions), add = TRUE)
  }
  batch_size <- worker_count + 1L
  actual <- integer(length(files))
  observed <- matrix(NA_integer_, nrow = length(files), ncol = 3L)
  started <- finished <- numeric(length(files))
  # Pin the first header before a large batch. Two-file imports can run both
  # reads immediately, with only one remote raw table held before projection.
  pin_first <- first_alone && length(files) > 2L && worker_count > 0L
  starts <- if (pin_first) {
    c(1L, seq.int(2L, length(files), by = batch_size))
  } else {
    seq.int(1L, length(files), by = batch_size)
  }
  largest_batch <- 0L
  largest_buffer <- 0L
  for (first in starts) {
    initial <- first == 1L && pin_first
    last <- if (initial) first else min(first + batch_size - 1L, length(files))
    batch <- seq.int(first, last)
    largest_batch <- max(largest_batch, length(batch))
    read_args <- args()
    task_args <- if (is.null(prepare)) function(index) read_args else {
      function(index) c(read_args, prepare(index))
    }
    remote <- seq_along(batch)[-1L]
    result <- vector("list", length(batch))
    for (j in remote) {
      sessions[[j - 1L]]$call(.run_reader_task,
        args = list(files[[batch[[j]]]], reader, task_args(batch[[j]])), package = "ZhenMeasure")
    }
    result[[1L]] <- .run_reader_task(files[[first]], reader, task_args(first))
    for (j in remote) result[[j]] <- .reader_result(sessions[[j - 1L]], files[[batch[[j]]]])
    for (j in seq_along(batch)) {
      item <- result[[j]]
      for (cnd in item$signals) {
        if (inherits(cnd, "warning")) warning(cnd) else message(cnd)
      }
      if (inherits(item$value, "error")) stop(item$value)
      i <- batch[[j]]
      collect(item$value, files[[i]], i)
      actual[[i]] <- item$pid
      observed[i, ] <- item$counts
      started[[i]] <- item$started
      finished[[i]] <- item$finished
    }
    if (!is.null(finish)) largest_buffer <- max(largest_buffer, finish(batch))
    rm(result, item)
  }
  invisible(list(requested = threads, effective = length(unique(actual)),
                 thread_budget = worker_count + 1L, worker_processes = worker_count,
                 coordinator = Sys.getpid(), reader_pids = actual,
                 data_table_threads = observed[, 1L], blas_threads = observed[, 2L],
                 openmp_threads = observed[, 3L], read_started = started, read_finished = finished,
                 batches = length(starts),
                 max_files_per_batch = largest_batch,
                 max_buffered_file_tables = max(largest_batch, largest_buffer)))
}

# All supplemental names used directly by the mapper, in addition to positional
# fields. A name can occur late in a later workbook even when its original
# position occurs in the first workbook. Select by the pinned union names.
.yangxiang_fallback_headers <- c("\u8fdb\u5206\u680f\u5668\u4f53\u91cd", "weight_g", "\u91c7\u98df\u91cf", "feed_g",
  "\u91c7\u98df\u65f6\u957f", "duration_sec", "\u91c7\u98df\u5f00\u59cb\u65f6\u95f4", "start_time", "\u91c7\u98df\u7ed3\u675f\u65f6\u95f4", "end_time",
  "\u65e5\u9f84", "age_day", "\u6d4b\u5b9a\u7ad9", "location", ".yx_weight_time", ".yx_feed_date")

.yx_keep_columns <- function(table, projection) {
  drop <- setdiff(names(table), projection)
  if (length(drop)) data.table::set(table, j = drop, value = NULL)
  invisible(table)
}

.read_yangxiang_projected <- function(file, format_info, projection) {
  result <- tryCatch(.read_yangxiang_file(file, format_info, projection),
    error = function(e) stop(sprintf("\u8bfb\u53d6 YANGXIANG \u6587\u4ef6\u5931\u8d25: %s | %s",
      basename(file), conditionMessage(e)), call. = FALSE))
  if (is.null(projection)) return(list(table = result, headers = names(result)))
  result
}
