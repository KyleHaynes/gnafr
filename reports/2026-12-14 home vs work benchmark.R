# 2026-12-14: Why is matching slower at work? A home vs work benchmark
# ----------------------------------------------------------------------
# Claude msg (which is somewhat repeated after this section.)
# Likely causes
# A 6x gap on hardware that is otherwise about the same usually means the computer is waiting on something, not computing slower. Most likely first:

# Security software. Each app batch starts a fresh R process, loads DuckDB's large library, reads the 7 GB database and writes Parquet files to your temp folder. Corporate security tools slow exactly those steps.
# Fixed cost per call. At home every gnaf_match() call costs about 5 s whatever the batch size, mostly whole-table work (#15). If that work is what slows at work, small app batches suffer most, which fits what you saw.
# CPU held back by a power plan, battery or heat, or fewer threads actually used.
# Network folders. Work computers often redirect Documents (which is ~ in R), R's library or the temp folder to a network drive. DuckDB 2.0 keeps files in ~/.duckdb.
# App settings.
# Testing mode with the quick lookups switched off.
# Batches running inside the app's own R session instead of in the background. Security software that blocks starting R in the background would cause this.
# Different versions of R, duckdb or data.table from a company package mirror.
# A low DuckDB memory cap. gnafr's default is half the free memory, so on a busy work computer DuckDB may spill to disk.
# What the script does
# Nothing is cached: cache = FALSE, and every match runs in a new R process with the database opened fresh. Each test runs 3 times and the median is reported. Results save after every test, so an interrupted run keeps what it finished.

# A. The computer: CPU, power plan, battery, recognised security software, whether those folders are on a network drive, and package versions. It also logs CPU use and CPU speed every 2 s.
# B. The basics without gnafr: plain R, small and large file speed in the database and temp folders, starting R, and DuckDB on its own with 1 thread and with all of them.
# C. gnaf_match() at 100, 1k, 10k and 100k addresses with default settings. It works out the fixed cost per call and the cost per address.
# D. Settings at 10k addresses: threads, memory cap, spill folder, read-only, DuckDB's progress bar, quick lookups off, the app's own background batch, and matching inside your IDE session.
# E. Step-by-step logs at 10k and 100k, to compare where the time goes.
# How to run it
# At home: close the app and any R session using the database, then run the script with machine <- "home" (about 25 minutes).
# It creates 100,000 perturbed addresses from your database and saves everything to C:/temp/gnafr_bench.
# At work: copy that whole folder across, so both computers match exactly the same addresses. Get the script from GitHub's development branch and set machine <- "work".
# If work really is 6x slower, 3 repeats could take about 2 hours. Set reps <- 1 for a first pass (about 40 minutes).
# Compare: at the end, the script prints both computers side by side, with "times slower" for each test and a check that both gave the same answers. Send me the folder and I'll read the results.
# Two app settings are worth checking at work in the meantime:

# Options → "Run large batches in the background" should be ticked.
# If you chose testing mode, see whether the quick lookups were unticked at work but not at home.
# The smoke test numbers are only a check that the script runs: the spare database it used has out-of-date fast-match keys

# ----------------------------------------------------------------------
# Runs the same tests on any computer and saves the results in one folder.
# Run it at home, copy the folder to work, run it there with
# machine <- "work", and the last section prints the two side by side.
#
# Nothing is cached. Every match uses cache = FALSE and runs in a new R
# process that opens the database fresh, as the app does for a batch. The
# only thing still warm is Windows' own file cache, which can't be emptied
# without admin rights. Each test runs `reps` times and the median is
# reported; the first repeat is the coldest and is kept in the results.
#
# What it measures
#   A. This computer: CPU, power plan, battery, security software, and
#      whether R's library, the temp folder or your home folder are on a
#      network drive. CPU use is logged while the tests run.
#   B. The basics, without gnafr: plain R speed, writing and reading files in
#      the database folder and the temp folder, starting a new R process,
#      and DuckDB on its own with one thread and with all of them.
#   C. gnaf_match() at 100, 1,000, 10,000 and 100,000 addresses with the
#      default settings. The difference between sizes separates the fixed
#      cost of a call from the cost of each address.
#   D. Settings at 10,000 addresses: threads, memory cap, spill folder,
#      read-only, DuckDB's progress bar, the quick lookups off (the app's
#      testing mode), the app's own background batch, and matching in this
#      R session instead of a new one (does RStudio or another IDE slow
#      DuckDB down?).
#   E. One run each at 10,000 and 100,000 with verbose = TRUE, saved as a
#      text log, to compare step by step where the time goes.
#
# Before running: close the app and any R session that has the database open
# (DuckDB lets only one program write to it at a time). Use the same database
# build on both computers. Run with Rscript, or source() it in your usual R
# session: part D's "this R session" tests measure whichever one you use.
# At home this takes about 25 minutes. Results are saved after every test,
# so an interrupted run keeps what it finished.
#
# The inputs are 100,000 real Queensland G-NAF addresses, each with one or
# two writing slips from address_perturb_sample(). They're saved as
# inputs_100k.csv in out_dir; copy the whole folder to work so both
# computers match exactly the same addresses (the script checks this).

devtools::load_all()
# library(gnafr)
library(data.table)

# ---- 1. Settings: edit these -------------------------------------------------
db_path <- "C:/temp/gnafx.duckdb"      # the database quick_start.R built
out_dir <- "C:/temp/gnafr_bench"       # results go here; copy it between computers
machine <- "home"                      # a name for this computer: "home" or "work"
sizes   <- c(100, 1000, 10000, 100000) # part C batch sizes
sweep_n <- 10000                       # batch size for parts D and E
reps    <- 1                           # repeats of every timed test
parts   <- c("B", "C", "D", "E")       # drop a letter to skip a part (A always runs)

# ---- 2. Set-up ---------------------------------------------------------------
options(width = 200)
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a   # R before 4.4
stopifnot(file.exists(db_path), nzchar(machine), reps >= 1)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
results_file <- file.path(out_dir, sprintf("results_%s_%s.rds", machine, stamp))
bench <- list(machine = machine, stamp = stamp, db_path = db_path, settings =
                list(sizes = sizes, sweep_n = sweep_n, reps = reps, parts = parts),
              env = list(), env_text = list(), runs = list(), answers = list())
now <- function() proc.time()[["elapsed"]]
save_bench <- function() saveRDS(bench, results_file)
quick_bases <- c("exact_label", "exact_index", "exact_components", "deterministic",
                 "address_detail_pid")

# One row per measurement. Extra columns (NULL ones are dropped) say more.
add_run <- function(part, test, rep, n = NA, seconds, ...) {
  row <- data.table(machine = machine, part = part, test = test, rep = as.integer(rep),
                    n = as.integer(n), seconds = round(seconds, 3), ...)
  bench$runs[[length(bench$runs) + 1L]] <<- row
  save_bench()
  cat(sprintf("%s  %s  %-36s rep %d %9s %9s s%s\n", format(Sys.time(), "%H:%M:%S"), part, test, rep,
              if (is.na(n)) "" else format(n, big.mark = ","),
              if (is.na(seconds)) "failed" else sprintf("%.2f", seconds),
              if (!is.null(row$error)) paste("  ", row$error) else ""))
  invisible(row)
}

# Run a function in a new R process (the way the app runs a batch).
fresh <- function(fun, args = list(), ...)
  callr::r(fun, args = args, show = FALSE, spinner = FALSE, ...)

# ---- 3. Is the database free? ------------------------------------------------
db_info <- tryCatch(fresh(function(path) {
  con <- gnafr::gnaf_connect(path, read_only = TRUE)
  on.exit(gnafr::gnaf_disconnect(con, shutdown = TRUE))
  list(rows = DBI::dbGetQuery(con, "SELECT source, count(*) AS n FROM gnaf_addresses GROUP BY 1 ORDER BY 1"),
       duckdb = DBI::dbGetQuery(con, "SELECT version() AS v")$v)
}, list(db_path)), error = function(e) e)
if (inherits(db_info, "error"))
  stop("Can't open ", db_path, ". Close the app and any R session using it ",
       "(gnaf_disconnect(con)), then run this again.\n", conditionMessage(db_info), call. = FALSE)

# ---- 4. The inputs: 100,000 perturbed real addresses -------------------------
inputs_file <- file.path(out_dir, sprintf("inputs_%dk.csv", max(sizes) %/% 1000))
if (!file.exists(inputs_file)) {
  cat("Making the inputs from the database (once)...\n")
  con <- gnaf_connect(db_path, read_only = TRUE)
  pool <- setDT(DBI::dbGetQuery(con, "
    SELECT address_detail_pid, address_label FROM gnaf_addresses
    WHERE source = 'gnaf' AND alias_type IS NULL AND address_label IS NOT NULL"))
  gnaf_disconnect(con, shutdown = TRUE)
  pool <- unique(pool, by = "address_detail_pid")
  setorder(pool, address_detail_pid)                # same order on any computer
  set.seed(20261214)
  pool <- pool[sample(.N, max(sizes))]
  p <- address_perturb_sample(pool, nrow(pool), seed = 20261214)
  fwrite(p[, .(address = simulated_address, truth_pid = address_detail_pid, perturbations)],
         inputs_file)
  rm(pool, p)
}
inputs <- fread(inputs_file, colClasses = "character")
stopifnot(nrow(inputs) >= max(sizes), nrow(inputs) >= sweep_n)
bench$inputs <- list(file = basename(inputs_file), md5 = unname(tools::md5sum(inputs_file)),
                     n = nrow(inputs))
cat(sprintf("Inputs: %s rows, md5 %s\n", format(nrow(inputs), big.mark = ","), bench$inputs$md5))

# ---- 5. Part A: this computer ------------------------------------------------
ps <- function(cmd) tryCatch(suppressWarnings(system2("powershell",
  c("-NoProfile", "-NonInteractive", "-Command", shQuote(cmd, type = "cmd")),
  stdout = TRUE, stderr = TRUE)), error = function(e) paste("failed:", conditionMessage(e)))
field <- function(lines, key) {
  hit <- grep(sprintf("^%s\\s*:", key), lines, value = TRUE)
  if (length(hit)) trimws(sub("^[^:]*:", "", hit[1])) else NA_character_
}
net_drives <- ps("Get-CimInstance Win32_LogicalDisk -Filter 'DriveType=4' | Select-Object -ExpandProperty DeviceID")
where_is <- function(p) {
  p <- normalizePath(p, "/", mustWork = FALSE)
  if (grepl("^//", p)) "network (UNC path)"
  else if (toupper(substr(p, 1, 2)) %in% toupper(trimws(net_drives))) "network drive"
  else if (grepl("onedrive", p, ignore.case = TRUE)) "OneDrive folder"
  else "local"
}
security <- c(
  "Microsoft Defender" = "^MsMpEng$", "Defender for Endpoint" = "^(MsSense|SenseIR|SenseNdr|SenseCncProxy)$",
  "CrowdStrike" = "^CSFalcon", "SentinelOne" = "^Sentinel", "Cortex XDR" = "^(cyserver|cytray|cyveraservice|tlaservice)$",
  "Carbon Black" = "^(RepMgr|cb|CbDefense|RepUtils)$", "Cylance" = "^Cylance", "Sophos" = "^(Sophos|SSPService|SAVService)",
  "Trellix/McAfee" = "^(mfe|masvc|macmnsvc|McAfee|xagt)", "Symantec" = "^(ccSvcHost|SepMasterService|Smc)$",
  "Trend Micro" = "^(ds_agent|coreServiceShell|PccNTMon|TmListen|Ntrtscan)$", "ESET" = "^(ekrn|egui)$",
  "Kaspersky" = "^avp$", "Bitdefender" = "^(bdagent|EPSecurityService|EPProtectedService)$",
  "ThreatLocker" = "^ThreatLocker", "Airlock" = "^Airlock", "BeyondTrust/Avecto" = "^(defendpointservice|Avecto)",
  "Ivanti" = "^(AppSense|EmCoreService|AMAgent|STAgent)$", "Tanium" = "^Tanium", "Netskope" = "^(stAgentSvc|nsdiag)$",
  "Zscaler" = "^(ZSATunnel|ZSAService)$", "Forcepoint" = "^(fppsvc|wepsvc)$", "Elastic" = "^(elastic-agent|elastic-endpoint)$",
  "Rapid7" = "^ir_agent$", "Qualys" = "^QualysAgent$", "Cisco Secure Endpoint" = "^(sfc|CiscoAMP)$",
  "Darktrace" = "^Darktrace", "Digital Guardian" = "^(dgagent|DgService)$", "Varonis" = "^Varonis")
procs <- ps("Get-Process | Select-Object -ExpandProperty ProcessName -Unique")
found <- names(security)[vapply(security, function(rx) any(grepl(rx, procs, ignore.case = TRUE)), TRUE)]

cpu <- ps("Get-CimInstance Win32_Processor | Format-List Name,NumberOfCores,NumberOfLogicalProcessors,MaxClockSpeed,CurrentClockSpeed")
sys <- ps("Get-CimInstance Win32_ComputerSystem | Format-List Manufacturer,Model")
power <- tryCatch(system2("powercfg", "/getactivescheme", stdout = TRUE), error = function(e) NA_character_)
battery <- ps("Get-CimInstance Win32_Battery | Format-List BatteryStatus,EstimatedChargeRemaining")
defender <- ps("Get-MpComputerStatus | Format-List AMRunningMode,RealTimeProtectionEnabled,OnAccessProtectionEnabled,BehaviorMonitorEnabled,IsTamperProtected")
disks <- ps("Get-PhysicalDisk | Format-Table -AutoSize FriendlyName,MediaType,BusType")
mem <- tryCatch(gnafr:::.system_memory(), error = function(e) NULL)
ide <- if (nzchar(Sys.getenv("RSTUDIO"))) "RStudio" else if (nzchar(Sys.getenv("POSITRON"))) "Positron" else
  if (identical(Sys.getenv("TERM_PROGRAM"), "vscode")) "VS Code terminal" else .Platform$GUI
gnafr_desc <- packageDescription("gnafr")

bench$env <- list(
  "R" = R.version.string, "R front end" = paste0(ide, if (interactive()) " (interactive)" else " (Rscript)"),
  "gnafr" = format(packageVersion("gnafr")), "gnafr commit" = substr(gnafr_desc$RemoteSha %||% "not from GitHub", 1, 7),
  "gnafr loaded from" = find.package("gnafr"),
  "duckdb (R package)" = format(packageVersion("duckdb")), "data.table" = format(packageVersion("data.table")),
  "callr" = format(packageVersion("callr")),
  "CPU" = field(cpu, "Name"), "cores / logical" = paste(field(cpu, "NumberOfCores"), "/", field(cpu, "NumberOfLogicalProcessors")),
  "max / current MHz" = paste(field(cpu, "MaxClockSpeed"), "/", field(cpu, "CurrentClockSpeed")),
  "computer" = paste(field(sys, "Manufacturer"), field(sys, "Model")),
  "RAM total / free GB" = if (is.null(mem)) NA else sprintf("%.0f / %.0f", mem$total / 2^30, mem$avail / 2^30),
  "gnafr default memory cap" = tryCatch(gnafr:::.default_memory_limit(), error = function(e) NA),
  "power plan" = sub(".*\\((.*)\\).*", "\\1", paste(power, collapse = " ")),
  "battery" = if (is.na(field(battery, "BatteryStatus"))) "none (desktop)" else
    paste0(if (field(battery, "BatteryStatus") == "2") "plugged in" else "ON BATTERY", ", ", field(battery, "EstimatedChargeRemaining"), "%"),
  "security software" = if (length(found)) paste(found, collapse = ", ") else "none recognised",
  "Defender real-time" = field(defender, "RealTimeProtectionEnabled"),
  "Defender mode" = field(defender, "AMRunningMode"),
  "data.table threads" = getDTthreads(),
  "OMP / DT thread vars" = paste(Sys.getenv(c("OMP_NUM_THREADS", "OMP_THREAD_LIMIT", "R_DATATABLE_NUM_THREADS")), collapse = " / "),
  "database" = sprintf("%s (%.1f GB, %s)", db_path, file.size(db_path) / 2^30, where_is(db_path)),
  "database rows" = paste(sprintf("%s %s", db_info$rows$source, format(db_info$rows$n, big.mark = ",")), collapse = ", "),
  "database .wal file" = if (file.exists(paste0(db_path, ".wal"))) sprintf("%.0f MB", file.size(paste0(db_path, ".wal")) / 2^20) else "none",
  "R library" = sprintf("%s (%s)", .libPaths()[1], where_is(.libPaths()[1])),
  "temp folder" = sprintf("%s (%s)", normalizePath(tempdir(), "/"), where_is(tempdir())),
  "home folder (~, DuckDB keeps ~/.duckdb)" = sprintf("%s (%s)", normalizePath("~", "/"), where_is(path.expand("~"))))
bench$env_text <- list(cpu = cpu, power = power, defender = defender, disks = disks,
                       network_drives = net_drives, processes = sort(procs))
save_bench()
cat("\n---- This computer ----\n")
for (k in names(bench$env)) cat(sprintf("%-40s %s\n", k, bench$env[[k]]))
cat("\n")

# CPU use, CPU speed (100 = rated speed, more when boosting; well under 100
# means it is held back, e.g. by a power plan) and disk traffic, every 2 s.
monitor_file <- file.path(out_dir, sprintf("cpu_%s_%s.csv", machine, stamp))
monitor <- tryCatch(processx::process$new("typeperf", c(
  "\\Processor(_Total)\\% Processor Time",
  "\\Processor Information(_Total)\\% Processor Performance",
  "\\PhysicalDisk(_Total)\\Disk Bytes/sec",
  "-si", "2", "-o", monitor_file, "-y"), stdout = NULL, stderr = NULL),
  error = function(e) NULL)

# ---- 6. The jobs -------------------------------------------------------------
# A whole match in one process: load gnafr, open the database, match, and
# report what each took. Self-contained, so it can run in a new process.
match_job <- function(db_path, addresses, connect = list(), match = list(),
                      lookups = list(), pre_sql = character(), verbose = FALSE) {
  now <- function() proc.time()[["elapsed"]]
  t0 <- now()
  suppressPackageStartupMessages(loadNamespace("gnafr"))
  t1 <- now()
  if (length(lookups)) { old <- options(lookups); on.exit(options(old), add = TRUE) }
  con <- do.call(gnafr::gnaf_connect, c(list(db_path), connect))
  on.exit(gnafr::gnaf_disconnect(con, shutdown = TRUE), add = TRUE)
  for (s in pre_sql) DBI::dbExecute(con, s)
  invisible(DBI::dbGetQuery(con, "SELECT count(*) FROM gnaf_addresses"))
  t2 <- now()
  r <- do.call(gnafr::gnaf_match, c(list(addresses, con, cache = FALSE, verbose = verbose), match))
  t3 <- now()
  s <- DBI::dbGetQuery(con, paste(
    "SELECT current_setting('threads') AS threads, current_setting('memory_limit') AS memory_limit,",
    "current_setting('temp_directory') AS temp_directory, current_setting('enable_progress_bar') AS progress_bar"))
  first <- !duplicated(r$input_id)
  list(load = t1 - t0, connect = t2 - t1, match = t3 - t2, settings = s,
       dt_threads = data.table::getDTthreads(), pid = r$address_detail_pid[first],
       basis = r$match_basis[first])
}

run_match <- function(part, test, rep, n, connect = list(), match = list(), lookups = list(),
                      pre_sql = character(), session = FALSE, keep = FALSE) {
  x <- inputs$address[seq_len(n)]
  from <- as.numeric(Sys.time())
  t0 <- now()
  args <- list(db_path, x, connect, match, lookups, pre_sql)
  r <- tryCatch(if (session) do.call(match_job, args) else fresh(match_job, args),
                error = function(e) e)
  wall <- now() - t0
  if (inherits(r, "error"))
    return(add_run(part, test, rep, n, NA_real_, total = round(wall, 3),
                   error = gsub("\\s+", " ", conditionMessage(r)), from = from, to = as.numeric(Sys.time())))
  if (keep && rep == 1L) bench$answers[[sprintf("%s n=%d", test, n)]] <<- r$pid
  add_run(part, test, rep, n, r$match, total = round(wall, 3), load = round(r$load, 3),
          connect = round(r$connect, 3), threads = r$settings$threads,
          memory_limit = r$settings$memory_limit, temp_directory = r$settings$temp_directory,
          progress_bar = r$settings$progress_bar, dt_threads = r$dt_threads,
          matched = round(100 * mean(!is.na(r$pid)), 2),
          same_as_source = round(100 * mean((r$pid == inputs$truth_pid[seq_len(n)]) %in% TRUE), 2),
          quick_route = round(100 * mean(r$basis %in% quick_bases), 2),
          from = from, to = as.numeric(Sys.time()))
}

# The app's own background batch: a new R process via callr, the database
# opened there, matched in 100,000-row chunks and written to Parquet files
# in the temp folder.
run_app <- function(rep, n) {
  dir <- tempfile("gnafr_bench_app_"); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  rows <- data.table(address = inputs$address[seq_len(n)], pid = NA_character_)
  from <- as.numeric(Sys.time())
  t0 <- now()
  out <- tryCatch({
    w <- gnafr:::.app_start_worker(db_path, rows, list(cache = FALSE, verbose = FALSE), dir, FALSE)
    w$wait()
    w$get_result()
  }, error = function(e) e)
  wall <- now() - t0
  add_run("D", "app background batch", rep, n, wall, total = round(wall, 3),
          error = if (inherits(out, "error")) gsub("\\s+", " ", conditionMessage(out)),
          from = from, to = as.numeric(Sys.time()))
}

cpu_job <- function() {
  now <- function() proc.time()[["elapsed"]]
  set.seed(1)
  x <- stats::runif(5e6)
  s <- sprintf("%d SMITH STREET UNIT %d", sample.int(999L, 3e5L, TRUE), seq_len(3e5L))
  y <- stats::runif(2e7)
  t <- c(now())
  invisible(sort(x)); t <- c(t, now())
  invisible(gsub("([0-9]+) ([A-Z]+) STREET", "\\2 \\1", s)); t <- c(t, now())
  invisible(stringi::stri_detect_regex(s, "UNIT [0-9]+$")); t <- c(t, now())
  invisible(data.table::fsort(y)); t <- c(t, now())
  invisible(stringdist::stringdist(s, rev(s), method = "jw")); t <- c(t, now())
  stats::setNames(diff(t), c("R: sort 5M numbers (1 thread)", "R: regex on 300k strings (1 thread)",
                             "stringi: regex on 300k strings", "data.table: sort 20M (all threads)",
                             "stringdist: 300k comparisons (all threads)"))
}

duck_job <- function(db_path, threads, dirs) {
  now <- function() proc.time()[["elapsed"]]
  t0 <- now()
  con <- gnafr::gnaf_connect(db_path, read_only = TRUE, threads = threads)
  on.exit(gnafr::gnaf_disconnect(con, shutdown = TRUE))
  out <- c("DuckDB: open database" = now() - t0)
  q <- function(sql) { a <- now(); DBI::dbGetQuery(con, sql); now() - a }
  out["DuckDB: scan and count streets"] <- q("SELECT count(*), count(DISTINCT street_name) FROM gnaf_addresses")
  out["DuckDB: string similarity, every row"] <- q(
    "SELECT avg(jaro_winkler_similarity(street_name, 'ESPLANADE')) FROM gnaf_addresses WHERE street_name IS NOT NULL")
  out["DuckDB: group and join"] <- q(paste(
    "SELECT count(*) FROM (SELECT locality_name, street_name, count(*) AS n FROM gnaf_addresses GROUP BY ALL) a",
    "JOIN (SELECT locality_name, count(*) AS m FROM gnaf_addresses GROUP BY ALL) b USING (locality_name)"))
  for (d in names(dirs)) {
    f <- gsub("\\\\", "/", file.path(dirs[[d]], sprintf("gnafr_bench_%d.parquet", Sys.getpid())))
    a <- now()
    DBI::dbExecute(con, sprintf("COPY (SELECT * FROM gnaf_addresses LIMIT 2000000) TO '%s' (FORMAT PARQUET)", f))
    out[sprintf("DuckDB: write 2M rows to Parquet, %s", d)] <- now() - a
    unlink(f)
  }
  out
}

small_files <- function(dir, n = 1000L) {
  d <- file.path(dir, sprintf("gnafr_bench_%d", Sys.getpid()))
  dir.create(d, showWarnings = FALSE)
  on.exit(unlink(d, recursive = TRUE))
  t0 <- now()
  for (i in seq_len(n)) writeLines(rep("1 EXAMPLE STREET BRISBANE QLD 4000", 30), file.path(d, sprintf("f%04d.txt", i)))
  for (f in list.files(d, full.names = TRUE)) readLines(f)
  unlink(list.files(d, full.names = TRUE))
  now() - t0
}

big_file <- function(dir, mb = 1024L) {
  f <- file.path(dir, sprintf("gnafr_bench_%d.bin", Sys.getpid()))
  on.exit(unlink(f))
  chunk <- as.raw(sample(0:255, 2^20, TRUE))
  t0 <- now()
  con <- file(f, "wb"); for (i in seq_len(mb)) writeBin(chunk, con); close(con)
  t1 <- now()
  con <- file(f, "rb"); while (length(readBin(con, "raw", 2^24))) NULL; close(con)
  c(write = t1 - t0, read = now() - t1)
}

dirs <- c("database folder" = dirname(db_path), "temp folder" = tempdir())

# ---- 7. Part B: the basics ---------------------------------------------------
if ("B" %in% parts) {
  cat("---- B. The basics ----\n")
  for (rep in seq_len(reps)) {
    t0 <- now(); fresh(function() NULL); add_run("B", "start a new R process", rep, NA, now() - t0)
    t0 <- now()
    inner <- fresh(function() { a <- proc.time()[[3]]; loadNamespace("gnafr"); loadNamespace("duckdb"); proc.time()[[3]] - a })
    add_run("B", "new R process + load gnafr", rep, NA, now() - t0, load = round(inner, 3))
    for (k in names(r <- fresh(cpu_job))) add_run("B", k, rep, NA, r[[k]])
    for (d in names(dirs)) {
      add_run("B", sprintf("1,000 small files, %s", d), rep, NA, small_files(dirs[[d]]))
      r <- big_file(dirs[[d]])
      add_run("B", sprintf("write 1 GB, %s", d), rep, NA, r[["write"]])
      add_run("B", sprintf("read 1 GB back, %s", d), rep, NA, r[["read"]])
    }
    for (th in list(1L, NULL)) {
      r <- tryCatch(fresh(duck_job, list(db_path, th, as.list(dirs))), error = function(e) e)
      label <- if (is.null(th)) "all threads" else "1 thread"
      if (inherits(r, "error")) add_run("B", paste("DuckDB,", label), rep, NA, NA_real_, error = conditionMessage(r))
      else for (k in names(r)) add_run("B", sprintf("%s (%s)", k, label), rep, NA, r[[k]])
    }
  }
}

# ---- 8. Parts C and D: matching ----------------------------------------------
# The repeats go round all the tests, so a slow patch on the computer doesn't
# land on just one of them.
spill_dir <- file.path(tempdir(), "duckdb_spill")
for (rep in seq_len(reps)) {
  if ("C" %in% parts) {
    cat(sprintf("---- C. Default settings, repeat %d of %d ----\n", rep, reps))
    for (n in sizes) run_match("C", "default", rep, n, keep = TRUE)
  }
  if ("D" %in% parts) {
    cat(sprintf("---- D. Settings at %s addresses, repeat %d of %d ----\n", format(sweep_n, big.mark = ","), rep, reps))
    if (!("C" %in% parts && sweep_n %in% sizes)) run_match("D", "default", rep, sweep_n, keep = TRUE)
    for (th in c(1L, 4L, 8L)) run_match("D", sprintf("threads = %d", th), rep, sweep_n, connect = list(threads = th))
    run_match("D", "memory cap 16GB", rep, sweep_n, connect = list(memory_limit = "16GB"))
    run_match("D", "spill to the temp folder", rep, sweep_n, connect = list(temp_directory = spill_dir))
    run_match("D", "read-only", rep, sweep_n, connect = list(read_only = TRUE))
    run_match("D", "DuckDB progress bar off", rep, sweep_n, pre_sql = "SET enable_progress_bar = false")
    run_match("D", "quick lookups off (testing mode)", rep, sweep_n,
              lookups = list(gnafr.exact_index = FALSE, gnafr.det_keys = FALSE))
    run_app(rep, sweep_n)
    run_match("D", "this R session", rep, sweep_n, session = TRUE)
    run_match("D", "this R session, progress bar off", rep, sweep_n, session = TRUE,
              pre_sql = "SET enable_progress_bar = false")
  }
}

# ---- 9. Part E: where the time goes ------------------------------------------
if ("E" %in% parts) {
  cat("---- E. Step-by-step logs ----\n")
  for (n in unique(c(sweep_n, max(sizes)))) {
    log <- file.path(out_dir, sprintf("steps_%s_%s_n%d.txt", machine, stamp, n))
    t0 <- now()
    r <- tryCatch(fresh(match_job, list(db_path, inputs$address[seq_len(n)], verbose = TRUE),
                        stdout = log, stderr = "2>&1", env = c(callr::rcmd_safe_env(), NO_COLOR = "1")),
                  error = function(e) e)
    add_run("E", "verbose = TRUE (see the steps log)", 1L, n,
            if (inherits(r, "error")) NA_real_ else r$match, total = round(now() - t0, 3))
  }
}

# ---- 10. CPU use during each test --------------------------------------------
if (!is.null(monitor)) {
  monitor$kill()
  m <- tryCatch(fread(monitor_file, header = TRUE, na.strings = ""), error = function(e) NULL)
  if (!is.null(m) && nrow(m) && ncol(m) >= 4L) {
    m <- m[, 1:4]
    setnames(m, c("time", "cpu_pct", "speed_pct", "disk_bytes"))
    # typeperf writes dates in the computer's own format: try both orders
    # and keep the one that falls inside this run.
    started <- as.numeric(as.POSIXct(stamp, format = "%Y%m%d-%H%M%S"))
    for (fmt in c("%m/%d/%Y %H:%M:%OS", "%d/%m/%Y %H:%M:%OS")) {
      tt <- as.numeric(as.POSIXct(m$time, format = fmt))
      if (sum(tt >= started - 60 & tt <= as.numeric(Sys.time()) + 60, na.rm = TRUE) > nrow(m) / 2) break
    }
    m[, t := tt][, (2:4) := lapply(.SD, as.numeric), .SDcols = 2:4]
    for (i in seq_along(bench$runs)) {
      r <- bench$runs[[i]]
      if (is.null(r$from)) next
      w <- m[t >= r$from & t <= r$to]
      if (!nrow(w)) next
      r[, `:=`(cpu_pct = round(mean(w$cpu_pct, na.rm = TRUE)), speed_pct = round(mean(w$speed_pct, na.rm = TRUE)),
               disk_mb_s = round(mean(w$disk_bytes, na.rm = TRUE) / 2^20))]
      bench$runs[[i]] <- r
    }
    save_bench()
  }
}
cat("\nSaved:", results_file, "\n\n")

# ---- 11. Compare computers ---------------------------------------------------
# Uses the newest results file for each computer in out_dir. With one computer
# it shows that computer's medians; with two, the second column is each test's
# time divided by the first computer's ("home" when there is one).
bench_compare <- function(out_dir) {
  files <- list.files(out_dir, "^results_.+_\\d{8}-\\d{6}\\.rds$", full.names = TRUE)
  b <- lapply(files, readRDS)
  b <- b[order(vapply(b, `[[`, "", "stamp"), decreasing = TRUE)]
  b <- b[!duplicated(vapply(b, `[[`, "", "machine"))]
  machines <- vapply(b, `[[`, "", "machine")
  base <- if ("home" %in% machines) "home" else machines[1]
  machines <- c(base, setdiff(machines, base))
  b <- b[match(machines, vapply(b, `[[`, "", "machine"))]

  cat("==== Computers ====\n")
  env <- rbindlist(lapply(b, function(x) data.table(item = names(x$env), value = vapply(x$env, function(v) paste(v, collapse = " "), ""),
                                                    machine = x$machine)))
  env <- dcast(env, item ~ machine, value.var = "value")[order(match(item, names(b[[1]]$env)))]
  print(env[, c("item", machines), with = FALSE], nrows = 100)
  md5 <- vapply(b, function(x) x$inputs$md5 %||% NA_character_, "")
  if (length(unique(md5)) > 1L) cat("\nWARNING: the computers matched different inputs; copy inputs_100k.csv between them.\n")

  runs <- rbindlist(lapply(b, function(x) rbindlist(x$runs, fill = TRUE)), fill = TRUE)
  for (col in c("total", "cpu_pct", "speed_pct")) if (!col %in% names(runs)) runs[, (col) := NA_real_]
  runs[, pos := seq_len(.N), by = machine]
  med <- runs[!is.na(seconds), .(seconds = median(seconds), total = median(total, na.rm = TRUE),
                                 cpu = median(cpu_pct, na.rm = TRUE), speed = median(speed_pct, na.rm = TRUE),
                                 reps = .N, pos = min(pos)), by = .(part, test, n, machine)]
  key <- unique(med[, .(part, test, n, pos)], by = c("part", "test", "n"))
  wide <- dcast(med, part + test + n ~ machine, value.var = c("seconds", "total", "cpu", "speed"))
  wide <- wide[key, on = c("part", "test", "n")][order(part, pos)]
  cols <- c("part", "test", "n")
  for (m in machines) {
    cols <- c(cols, paste0("seconds_", m))
    if (m != base) {
      wide[, (paste0("x_", m)) := round(get(paste0("seconds_", m)) / get(paste0("seconds_", base)), 1)]
      cols <- c(cols, paste0("x_", m))
    }
  }
  cols <- c(cols, intersect(c(paste0("total_", machines), paste0("cpu_", machines), paste0("speed_", machines)), names(wide)))
  cat("\n==== Median seconds (x_ = times slower than ", base, ")\n", sep = "")
  cat("seconds = the step itself; total = including starting R and opening the database;\n",
      "cpu = % of the whole computer's CPU in use; speed = % of rated CPU speed (over 100 = boosting)\n", sep = "")
  print(wide[, ..cols], nrows = 500)

  fit <- med[part == "C" & test == "default", if (.N >= 2) {
    f <- stats::coef(stats::lm(seconds ~ n))
    .(fixed_seconds = round(f[[1]], 2), ms_per_address = round(1000 * f[[2]], 3))
  }, by = machine]
  if (nrow(fit)) { cat("\n==== Fixed cost per call, and cost per address (part C) ====\n"); print(fit) }

  if (length(b) > 1L) {
    cat("\n==== Same answers on both computers? ====\n")
    for (k in intersect(names(b[[1]]$answers), names(b[[2]]$answers))) {
      a1 <- b[[1]]$answers[[k]]; a2 <- b[[2]]$answers[[k]]
      cat(sprintf("%-28s %.2f%% identical\n", k, 100 * mean((a1 == a2) | (is.na(a1) & is.na(a2)), na.rm = TRUE)))
    }
  }
  invisible(wide)
}
bench_compare(out_dir)
