# run_all.R -- run the seven numbered scripts in fresh R processes and log
#   the run (about 18 minutes in all, 11 of them in script 06; about 22 on
#   a first run, when script 01 builds its caches from the raw extract)
# Author - Jiaxin He
# research title - Critique of the upcoming Borjas and Johnston paper
# research question - Do the results of "The Labor Market Impact of Temporary
#   High-Skill Immigration Programs" (Borjas, NBER Working Paper 36014,
#   November 2026) stand up to scrutiny?

rm(list = ls())
options(scipen = 999)
set.seed(42)

################################################################################
###                           1. Select scripts                              ###
################################################################################

# 1) Toggle numbered scripts with TRUE/FALSE; they run in the order listed.
#    Script 01 writes the inputs the others read, so run it first; script
#    07 reads a file script 02 writes.
run_script_flag <- c(
  "01 Replicate Borjas.R" = TRUE,
  "02 Empirical Problems.R" = TRUE,
  "03 Did Average Wages Fall.R" = TRUE,
  "04 What Do High-Skilled Immigrants Do.R" = TRUE,
  "05 Two-Step vs One-Stage Regression.R" = TRUE,
  "06 Bootstrap Comparison.R" = TRUE,
  "07 Specification Curve.R" = TRUE
)

scripts_to_run <- names(run_script_flag)[run_script_flag]

################################################################################
###                    2. Find the project and open the log                  ###
################################################################################

# 2) Stop unless this file sits at code/run_all.R under the working directory
if (!requireNamespace("here", quietly = TRUE)) {
  stop(
    "Package 'here' is required; install it with install.packages(\"here\")",
    call. = FALSE
  )
}
here::i_am("code/run_all.R")

# 3) Run from the root, so each child loads the project .Rprofile (renv);
#    section 3 restores the prior directory, even after a failure
prior_wd <- setwd(here::here())

# 4) Name one log per run; every path below is relative to the project root
dir.create(file.path("output", "logs"), recursive = TRUE, showWarnings = FALSE)
log_file <- file.path(
  "output", "logs",
  paste0("run_all_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log")
)

# 5) Write one timestamped line to the console and to the run log
log_step <- function(text) {
  line <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", text)
  message(line)
  write(line, file = log_file, append = TRUE)
}

# 6) Record what produced this run: R version, git commit, renv.lock hash
git_sha <- suppressWarnings(tryCatch(
  system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE,
          stderr = FALSE),
  error = function(e) character(0L)
))
if (length(git_sha) != 1L) git_sha <- "unavailable (not a git checkout)"

renv_lock_md5 <- "none (no renv.lock)"
if (file.exists("renv.lock")) {
  renv_lock_md5 <- unname(tools::md5sum("renv.lock"))
}

log_step("Starting code/run_all.R")
log_step(paste("R version:", R.version.string))
log_step(paste("Git commit:", git_sha))
log_step(paste("renv.lock md5:", renv_lock_md5))
log_step(paste("Log file:", log_file))

################################################################################
###                            3. Run scripts                                ###
################################################################################

# 7) Run the scripts, then return to the prior directory even after a failure,
#    so an interactive session is not left in the project root
tryCatch(
  {
    # 8) Check every selected script exists before running any of them
    script_paths <- file.path("code", scripts_to_run)
    missing_scripts <- script_paths[!file.exists(script_paths)]
    if (length(missing_scripts) > 0L) {
      log_step(paste("ERROR: selected script not found:", missing_scripts))
      stop(
        "Selected script not found: ",
        paste(missing_scripts, collapse = ", "),
        call. = FALSE
      )
    }

    if (length(scripts_to_run) == 0L) {
      log_step("No scripts selected; every flag is FALSE.")
    }

    # 9) Source each script in its own Rscript process, then record its
    #    session information
    rscript_path <- file.path(R.home("bin"), "Rscript")

    for (script_path in script_paths) {
      log_step(paste("Running:", script_path))
      child_expression <- paste0(
        "source(\"", script_path, "\"); ",
        "writeLines(c(\"--- sessionInfo() ---\", ",
        "utils::capture.output(utils::sessionInfo())))"
      )
      child_output <- tempfile(fileext = ".log")
      script_start <- Sys.time()

      # 10) Merge the child's stdout and stderr into one file, then append it
      exit_status <- system2(
        rscript_path,
        c("-e", shQuote(child_expression)),
        stdout = child_output,
        stderr = child_output
      )
      file.append(log_file, child_output)
      output_lines <- readLines(child_output, warn = FALSE)
      unlink(child_output)

      elapsed_seconds_num <- round(
        as.numeric(difftime(Sys.time(), script_start, units = "secs")), 2L
      )

      # 11) Stop at the first failure and show the end of the child's output
      if (exit_status != 0L) {
        message(paste(utils::tail(output_lines, 20L), collapse = "\n"))
        log_step(paste0(
          "ERROR: ", script_path, " failed with exit status ", exit_status,
          " after ", elapsed_seconds_num, " seconds"
        ))
        stop(
          script_path, " failed with exit status ", exit_status,
          "; see ", log_file,
          call. = FALSE
        )
      }

      log_step(paste0(
        "Completed: ", script_path, " (", elapsed_seconds_num, " seconds)"
      ))
    }

    log_step("Finished code/run_all.R")
  },
  finally = setwd(prior_wd)
)
