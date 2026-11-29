suppressMessages({
  opts_slurmR$debug_on()
  opts_slurmR$verbose_off()
})

b <- list(1:5, 1:10)
a <- list(USArrests, USAccDeaths)

ans <- suppressMessages(suppressWarnings(
  Slurm_Map(function(x,y) list(x=x, y=y), njobs=2, mc.cores = 1L, x=a, y=b,
            plan = "wait", job_name = "test-Slurm_map1"))
  )
sol <- Slurm_collect(ans)

expect_equal(sol[[1]], list(x=a[[1]], y=b[[1]]))

b <- list(1:5, 1:10)
a <- list(USArrests, USAccDeaths)
myf <- function(...) list(...)

ans <- suppressMessages(suppressWarnings(
  Slurm_Map(function(x,y) list(x=x, y=y), njobs=2, mc.cores = 1L, x=a, y=b,
            export = "myf", plan = "wait", job_name = "test-Slurm_map2")
  )
  )
sol <- Slurm_collect(ans)

expect_equal(sol[[1]], list(x=a[[1]], y=b[[1]]))

expect_warning(
  Slurm_Map(
    function(x,y) mean(x,y),
    x        = 1,
    y        = 1:2,
    njobs    = 4,
    plan     = "none",
    job_name = "test-Slurm_map3"
  ),
  "length"
 )

expect_error(
  Slurm_Map(
    function(x) mean(x),
    x        = list(1),
    4,
    njobs    = 2,
    plan     = "none",
    job_name = "test-Slurm_map4"
  ),
  "unname"
  )

# Exported objects cannot clash with reserved names (issue #49) ---------------
nclash <- 0L
for (v in c("seeds", "f", "mc.cores", "INDICES", "tcq", "x")) {
  nclash <- nclash + 1L
  jname  <- paste0("test-Slurm_map-clash", nclash)
  assign(v, 1)
  expect_error(
    Slurm_Map(
      function(x, y) x + y,
      x        = 1:2,
      y        = 1:2,
      njobs    = 2,
      export   = v,
      plan     = "none",
      job_name = jname
    ),
    pattern = v
  )

  # Nothing should be written to disk
  expect_false(dir.exists(file.path(opts_slurmR$get_tmp_path(), jname)))
}

suppressMessages({
  opts_slurmR$debug_off()
})

# plan = "submit" must not wait for job completion ----------------------------
if ((.Platform$OS.type == "unix") && !slurm_available()) local({

  fake_bin <- tempfile("slurmr-fake-bin-")
  dir.create(fake_bin)
  log_file <- tempfile("slurmr-fake-log-")
  tmp_dir  <- tempfile("slurmr-map-plan-")
  dir.create(tmp_dir)

  old_env      <- Sys.getenv(c("PATH", "FAKE_SLURM_LOG"), NA)
  old_tmp_path <- opts_slurmR$get_tmp_path()
  old_job_name <- opts_slurmR$get_job_name()
  job_record   <- slurmR:::LAST_SUBMITTED_JOB
  old_job      <- job_record$job
  on.exit({
    job_record$job <- old_job
    opts_slurmR$set_tmp_path(old_tmp_path)
    opts_slurmR$set_job_name(old_job_name)
    for (v in names(old_env)) {
      if (is.na(old_env[[v]]))
        Sys.unsetenv(v)
      else
        do.call(Sys.setenv, structure(list(old_env[[v]]), names = v))
    }
    unlink(c(fake_bin, log_file, tmp_dir), recursive = TRUE)
  })

  script <- c(
    "#!/bin/sh",
    "echo \"$(basename \"$0\") $*\" >> \"$FAKE_SLURM_LOG\"",
    "case \"$(basename \"$0\")\" in",
    "  sbatch) echo 'Submitted batch job 321' ;;",
    "  sacct)  printf 'JobID|State|ExitCode|\\n321_1|COMPLETED|0:0|\\n321_2|COMPLETED|0:0|\\n' ;;",
    "esac"
  )
  for (cmd in c("sbatch", "sacct")) {
    f <- file.path(fake_bin, cmd)
    writeLines(script, f)
    Sys.chmod(f, mode = "0755")
  }

  Sys.setenv(
    PATH           = paste(fake_bin, Sys.getenv("PATH"), sep = .Platform$path.sep),
    FAKE_SLURM_LOG = log_file
  )

  job <- suppressMessages(
    Slurm_Map(
      function(x, y) x + y,
      x        = 1:2,
      y        = 3:4,
      njobs    = 2L,
      plan     = "submit",
      tmp_path = tmp_dir,
      job_name = "test-Slurm_map-plan-submit"
    )
  )
  expect_inherits(job, "slurm_job")
  expect_equal(job$jobid, 321L)
  calls <- readLines(log_file)
  expect_true(any(grepl("^sbatch ", calls)))
  expect_false(any(grepl("^sacct ", calls)))

  # plan = "wait" still waits via sacct
  writeLines(character(0), log_file)
  job_wait <- suppressMessages(
    Slurm_Map(
      function(x, y) x + y,
      x        = 1:2,
      y        = 3:4,
      njobs    = 2L,
      plan     = "wait",
      tmp_path = tmp_dir,
      job_name = "test-Slurm_map-plan-wait"
    )
  )
  expect_inherits(job_wait, "slurm_job")
  calls_wait <- readLines(log_file)
  expect_true(any(grepl("^sbatch ", calls_wait)))
  expect_true(any(grepl("^sacct ", calls_wait)))

})


