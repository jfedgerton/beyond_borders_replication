# ============================================================
# Master File: Run All Network Movement Scripts (Resumable + Full Logging)
# Author: Jared Edgerton
# Purpose: Replication-ready run that logs system info and resumes after restart
# ============================================================

# ----------------------------
# 1a. Reproducibility & paths
# ----------------------------
set.seed(123)  # per preference
my_dir  <- getwd()  # start R in the project root (the folder containing master_file.r)
prog_dir <- "programs"

setwd(my_dir)
logs_dir <- "logs"
dir.create(logs_dir, showWarnings = FALSE, recursive = TRUE)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a) || a == "") b else a

# ----------------------------
# 1b. System info helpers
# ----------------------------
get_cpu_model <- function() {
  os <- Sys.info()[["sysname"]]
  if (identical(os, "Linux") && file.exists("/proc/cpuinfo")) {
    ln <- readLines("/proc/cpuinfo", warn = FALSE)
    mdl <- sub("model name\\s*:\\s*", "", ln[grepl("^model name\\s*:", ln)][1])
    return(mdl %||% NA_character_)
  } else if (identical(os, "Darwin")) {
    out <- try(system("sysctl -n machdep.cpu.brand_string", intern = TRUE), silent = TRUE)
    if (!inherits(out, "try-error") && length(out)) return(out[1])
  } else if (identical(os, "Windows")) {
    pid <- Sys.getenv("PROCESSOR_IDENTIFIER")
    if (nzchar(pid)) return(pid)
  }
  NA_character_
}

get_total_ram_gb <- function() {
  os <- Sys.info()[["sysname"]]
  if (identical(os, "Linux") && file.exists("/proc/meminfo")) {
    ln <- readLines("/proc/meminfo", warn = FALSE)
    mt <- sub("MemTotal:\\s*", "", ln[grepl("^MemTotal:", ln)][1])
    kb <- suppressWarnings(as.numeric(sub(" kB$", "", mt)))
    return(round(kb / 1024^2, 2))  # GB
  } else if (identical(os, "Darwin")) {
    out <- try(system("sysctl -n hw.memsize", intern = TRUE), silent = TRUE)
    if (!inherits(out, "try-error") && length(out)) {
      bytes <- suppressWarnings(as.numeric(out[1]))
      return(round(bytes / 1024^3, 2))
    }
  } else if (identical(os, "Windows")) {
    out <- try(system("wmic computersystem get TotalPhysicalMemory /value", intern = TRUE), silent = TRUE)
    if (!inherits(out, "try-error") && any(grepl("TotalPhysicalMemory=", out))) {
      val <- sub("TotalPhysicalMemory=", "", out[grepl("TotalPhysicalMemory=", out)][1])
      bytes <- suppressWarnings(as.numeric(val))
      return(round(bytes / 1024^3, 2))
    }
  }
  NA_real_
}

collect_system_info <- function() {
  list(
    timestamp          = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    user               = Sys.info()[["user"]] %||% NA_character_,
    nodename           = Sys.info()[["nodename"]] %||% NA_character_,
    sysname            = Sys.info()[["sysname"]] %||% NA_character_,
    release            = Sys.info()[["release"]] %||% NA_character_,
    version            = Sys.info()[["version"]] %||% NA_character_,
    machine            = Sys.info()[["machine"]] %||% NA_character_,
    r_version          = paste(R.version$major, R.version$minor, sep = "."),
    platform           = R.version$platform,
    ui_lang            = Sys.getenv("LANG"),
    cpu_model          = get_cpu_model(),
    cpu_cores_logical  = tryCatch(parallel::detectCores(logical = TRUE),  error = function(e) NA_integer_),
    cpu_cores_physical = tryCatch(parallel::detectCores(logical = FALSE), error = function(e) NA_integer_),
    total_ram_gb       = get_total_ram_gb(),
    working_directory  = normalizePath(getwd(), winslash = "/"),
    programs_directory = normalizePath(prog_dir, winslash = "/", mustWork = FALSE),
    git_commit         = {
      out <- try(system("git rev-parse HEAD", intern = TRUE), silent = TRUE)
      if (!inherits(out, "try-error") && length(out)) out[1] else NA_character_
    },
    git_status_clean   = {
      out <- try(system("git status --porcelain", intern = TRUE), silent = TRUE)
      if (!inherits(out, "try-error")) ifelse(length(out) == 0, TRUE, FALSE) else NA
    }
  )
}

# ----------------------------
# 1c. Packages: install if missing, then load
# ----------------------------
required_pkgs <- c(
  "countrycode","cowplot","dplyr","ggalluvial","ggplot2","ggrepel","haven",
  "igraph","lme4","lubridate","MASS","MatchIt","merTools","plyr","reshape2",
  "texreg","tidyr","vip","patchwork","rnaturalearth","rnaturalearthdata"
)

# CRAN mirror
if (is.null(getOption("repos")) || identical(getOption("repos"), c(CRAN="@CRAN@")) ||
    is.na(getOption("repos")["CRAN"])) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

install_if_missing <- function(pkgs) {
  ip <- rownames(installed.packages())
  missing <- setdiff(pkgs, ip)
  if (length(missing)) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    tryCatch(
      install.packages(missing, dependencies = TRUE, Ncpus = max(1, parallel::detectCores() - 1)),
      error = function(e) stop("Package installation failed: ", conditionMessage(e))
    )
  }
  invisible(TRUE)
}

load_safely <- function(pkgs) {
  for (p in pkgs) {
    suppressPackageStartupMessages(
      tryCatch(library(p, character.only = TRUE),
               error = function(e) stop("Failed to load package '", p, "': ", conditionMessage(e)))
    )
  }
  invisible(TRUE)
}

# vip was archived on CRAN; install the version used in the paper (0.4.1) from the CRAN archive if missing
if (!requireNamespace("vip", quietly = TRUE)) {
  install_if_missing(c("foreach", "ggplot2", "tibble", "yardstick"))
  install.packages("https://cloud.r-project.org/src/contrib/Archive/vip/vip_0.4.1.tar.gz", repos = NULL, type = "source")
}
install_if_missing(c(setdiff(required_pkgs, "vip"), "conflicted", "rnaturalearth"))
load_safely(required_pkgs)

# explicitly resolve conflicts
conflicted::conflict_prefer("mutate", "dplyr")
conflicted::conflict_prefer("summarize", "dplyr")
conflicted::conflict_prefer("arrange", "dplyr")
conflicted::conflict_prefer("select", "dplyr")
conflicted::conflict_prefer("rename", "dplyr")
conflicted::conflict_prefer("filter", "dplyr")
conflicted::conflict_prefer("summarise", "dplyr")

cat("\n==== LOADED PACKAGE VERSIONS ====\n")
for (p in required_pkgs) {
  v <- tryCatch(as.character(utils::packageVersion(p)), error = function(e) "unknown")
  cat(sprintf("%-12s %s\n", p, v))
}
cat("=================================\n\n")

# ============================================================
# Resumable Execution Control
# ============================================================

# 1) Find or create a log set for today
today_tag <- format(Sys.Date(), "%Y%m%d")
existing_logs <- list.files(logs_dir, pattern = paste0("^replication_log_", today_tag), full.names = TRUE)

if (length(existing_logs)) {
  log_file <- existing_logs[length(existing_logs)]  # last log today
  ts <- sub("^replication_log_(.*)\\.txt$", "\\1", basename(log_file))
  message("Appending to existing log: ", log_file)
} else {
  ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
  log_file <- file.path(logs_dir, paste0("replication_log_", ts, ".txt"))
  message("Starting new log: ", log_file)
}

sys_file         <- file.path(logs_dir, paste0("system_info_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))
# Reuse the most recent summary file if it exists
existing_summaries <- list.files(logs_dir, pattern = "^run_summary_.*\\.csv$", full.names = TRUE)
if (length(existing_summaries)) {
  run_summary_file <- existing_summaries[length(existing_summaries)]  # most recent summary file
  message("Reusing previous run summary file: ", run_summary_file)
} else {
  run_summary_file <- file.path(logs_dir, paste0("run_summary_", ts, ".csv"))
  message("Creating new run summary file: ", run_summary_file)
}


# Close any lingering sinks before opening a new one (helps on reruns)
while (sink.number() > 0) sink(NULL)

sink(log_file, split = TRUE, append = TRUE)
on.exit({ sink(NULL); message("\nLogs written to: ", log_file)
  message("System info written to: ", sys_file)
  message("Run summary written to: ", run_summary_file) }, add = TRUE)

cat("============================================================\n")
cat("Replication Run (Resumable): ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
cat("Working Directory: ", getwd(), "\n")
cat("Programs Dir: ", normalizePath(prog_dir, winslash = "/"), "\n")
cat("============================================================\n\n")

# 2) Persist system info now (plain text key: value)
sysinfo <- collect_system_info()
con <- file(sys_file, open = "wt", encoding = "UTF-8")
on.exit(close(con), add = TRUE)
writeLines("=== SYSTEM INFO ===", con)
for (k in names(sysinfo)) {
  val <- sysinfo[[k]]
  if (length(val) > 1) val <- paste(val, collapse = ", ")
  writeLines(sprintf("%s: %s", k, as.character(val)), con)
}
flush(con)
cat("System info saved to: ", sys_file, "\n\n")

# 3) Load or create prior run summary
if (file.exists(run_summary_file)) {
  summary_df <- read.csv(run_summary_file, stringsAsFactors = FALSE)
  cat("Loaded existing run summary with", nrow(summary_df), "rows.\n")
} else {
  summary_df <- data.frame(
    script = character(), start_time = character(), end_time = character(),
    elapsed_sec = numeric(), status = character(), error_message = character(),
    stringsAsFactors = FALSE
  )
}

# 4) Collect & order scripts
if (!dir.exists(prog_dir)) stop("Directory not found: ", prog_dir)
all_scripts <- list.files(prog_dir, pattern = "\\.[Rr]$", full.names = TRUE)
if (!length(all_scripts)) stop("No .R files found in: ", prog_dir)

extract_num <- function(x) as.numeric(sub("^([0-9]+).*", "\\1", basename(x)))
nums <- extract_num(all_scripts)
order_idx <- order(ifelse(is.na(nums), Inf, nums), basename(all_scripts))
scripts_to_run <- all_scripts[order_idx]
cat("Scripts detected:\n"); print(basename(scripts_to_run))

# 5) Determine restart point
completed <- summary_df$script[summary_df$status == "success"]
pending <- setdiff(basename(scripts_to_run), completed)
if (!length(pending)) {
  cat("\n✅ All scripts completed successfully.\n")
  quit(save = "no")
}
cat("\nResuming from script: ", pending[1], "\n\n")

# 6) Execute pending scripts
for (file in scripts_to_run) {
  bname <- basename(file)
  if (!(bname %in% pending)) next
  
  s_start <- Sys.time()
  cat("\n------------------------------\n")
  cat("Running script: ", bname, "\n")
  cat("Started at:     ", format(s_start, "%Y-%m-%d %H:%M:%S %Z"), "\n")
  cat("------------------------------\n\n")
  
  err_msg <- NA_character_
  status  <- "success"
  elapsed <- NA_real_
  
  ran_ok <- tryCatch({
    tm <- system.time(source(file, echo = TRUE, max.deparse.length = Inf, keep.source = TRUE))
    elapsed <- unname(tm[["elapsed"]])
    TRUE
  }, error = function(e) {
    status  <<- "error"
    err_msg <<- conditionMessage(e)
    FALSE
  })
  
  s_end <- Sys.time()
  if (!isTRUE(ran_ok)) {
    cat("\n❌ Error in script ", bname, ": ", err_msg, "\n", sep = "")
  } else {
    cat("\n✅ Finished: ", bname, " at ", format(s_end, "%Y-%m-%d %H:%M:%S %Z"), "\n", sep = "")
    cat(sprintf("Elapsed: %.3f sec\n", elapsed))
  }
  
  # Append or update record
  row <- data.frame(
    script = bname,
    start_time = format(s_start, "%Y-%m-%d %H:%M:%S %Z"),
    end_time   = format(s_end,   "%Y-%m-%d %H:%M:%S %Z"),
    elapsed_sec = elapsed,
    status = status,
    error_message = err_msg,
    stringsAsFactors = FALSE
  )
  
  if (bname %in% summary_df$script) {
    summary_df[summary_df$script == bname, ] <- row
  } else {
    summary_df <- rbind(summary_df, row)
  }
  
  utils::write.csv(summary_df, run_summary_file, row.names = FALSE)
  
  if (status == "error") {
    cat("Stopping after failure. Resume later.\n")
    break
  }
}

cat("\nRun complete (or paused). Summary saved to: ", run_summary_file, "\n")
