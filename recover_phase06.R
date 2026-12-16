# Reconstruct Phase 06 up to (but not including) Glicko grid.
# Run from the sports_scheduling project root in a fresh R session.
local({
  recover <- function() {
    input <- "analysis/06_dynamic_team_ratings.Rmd"
    stopifnot(file.exists(input),
              file.exists("database/sports_scheduling.sqlite"))
    input <- normalizePath(input, winslash = "/")
    lines <- readLines(input, warn = FALSE, encoding = "UTF-8")
    starts <- grep("^```\\{r[[:space:]]+[^}]+\\}[[:space:]]*$", lines)
    ends <- grep("^```[[:space:]]*$", lines)
    labels <- sub("^```\\{r[[:space:]]+([^,}[:space:]]+).*$", "\\1", lines[starts])
    stopifnot(!anyDuplicated(labels), labels[1] == "setup")
    chunks <- lapply(starts, function(start) {
      end <- ends[which(ends > start)[1L]]
      stopifnot(!is.na(end), end > start + 1L)
      lines[seq.int(start + 1L, end - 1L)]
    })
    names(chunks) <- labels
    stop_at <- match("glicko-parameter-grid", labels) - 1L
    stopifnot(!is.na(stop_at), stop_at > 1L)
    chunks <- chunks[seq_len(stop_at)]
    labels <- names(chunks)

    fingerprint <- function(n) {
      f <- tempfile()
      on.exit(unlink(f))
      writeLines(enc2utf8(unlist(Map(function(nm, code) {
        c(paste0("CHUNK: ", nm), code)
      }, labels[seq_len(n)], chunks[seq_len(n)]), use.names = FALSE)), f,
      useBytes = TRUE)
      unname(tools::md5sum(f))
    }

    root <- normalizePath(".", winslash = "/")
    local_base <- Sys.getenv("LOCALAPPDATA", unset = "")
    if (!nzchar(local_base)) local_base <- root
    path_file <- tempfile()
    writeLines(root, path_file)
    project_key <- unname(tools::md5sum(path_file))
    unlink(path_file)
    checkpoint_dir <- file.path(local_base, "sports_scheduling_recovery", project_key)
    dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
    checkpoint <- file.path(checkpoint_dir, "phase06.RData")
    backup <- paste0(checkpoint, ".previous")
    cat("Checkpoint location:", checkpoint, "\n")

    run_chunk <- function(i) {
      expr <- parse(text = chunks[[i]], keep.source = FALSE)
      for (e in expr) eval(e, envir = .GlobalEnv)
      invisible(NULL)
    }

    save_checkpoint <- function(i) {
      assign(".phase06_recovery_state", list(
        completed = i, label = labels[i],
        prefix_md5 = fingerprint(i), project = root
      ), envir = .GlobalEnv)
      temp <- tempfile("phase06-", tmpdir = checkpoint_dir)
      on.exit(unlink(temp), add = TRUE)
      save(list = ls(envir = .GlobalEnv, all.names = TRUE),
           envir = .GlobalEnv, file = temp,
           compress = "gzip", compression_level = 1)
      if (file.exists(checkpoint)) {
        if (file.exists(backup)) unlink(backup)
        stopifnot(file.rename(checkpoint, backup))
      }
      if (!file.rename(temp, checkpoint)) {
        if (file.exists(backup)) file.rename(backup, checkpoint)
        stop("Could not install checkpoint; previous checkpoint retained.")
      }
      if (file.exists(backup)) unlink(backup)
      cat("CHECKPOINT SAVED:", labels[i], "\n")
      flush.console()
    }

    # Setup attaches the same packages and establishes the same options.
    run_chunk(1L)
    completed <- 1L
    if (!file.exists(checkpoint) && file.exists(backup)) {
      stopifnot(file.rename(backup, checkpoint))
    }
    if (file.exists(checkpoint)) {
      load(checkpoint, envir = .GlobalEnv)
      state <- get(".phase06_recovery_state", envir = .GlobalEnv)
      stopifnot(identical(state$project, root),
                state$completed <= stop_at,
                identical(state$prefix_md5, fingerprint(state$completed)))
      completed <- state$completed
      cat("RESUMING AFTER:", state$label, "\n")
    }

    # No HTML rendering or automatic plot printing during recovery.
    grDevices::pdf(file = NULL)
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device), add = TRUE)
    checkpoint_labels <- c(
      "elo-parameter-grid-evaluation", "elo-continuous-optimization-validation",
      "mov-elo-grid-evaluation", "mov-elo-joint-optimization-validation",
      "mov-elo-paired-bootstrap-evaluation", "continuous-margin-grid-search",
      "continuous-margin-multistart-optimization", "continuous-margin-bootstrap-inference",
      "adaptive-home-joint-grid-search", "adaptive-home-h4-optimization",
      "adaptive-home-final-bootstrap", "recursive-schedule-bootstrap",
      "extended-schedule-bootstrap", "glicko-training-objective"
    )
    if (completed < stop_at) {
      for (i in seq.int(completed + 1L, stop_at)) {
        cat(sprintf("[%d/%d] %s\n", i, stop_at, labels[i]))
        flush.console()
        tryCatch(run_chunk(i), error = function(e) {
          stop(sprintf("Recovery stopped at chunk '%s': %s", labels[i], conditionMessage(e)), call. = FALSE)
        })
        if (i %% 50L == 0L || labels[i] %in% checkpoint_labels || i == stop_at) {
          save_checkpoint(i)
          gc(verbose = FALSE)
        }
      }
    }
    stopifnot(all(get("glicko_historical_checks", envir = .GlobalEnv)$passed),
              get("glicko_reference_objective", envir = .GlobalEnv)$games == 15469)
    cat("\nPHASE 06 RECOVERY COMPLETE\n")
    cat("Next chunk: glicko-parameter-grid (use lightweight replacement).\n")
    print(get("glicko_reference_objective", envir = .GlobalEnv))
  }
  recover()
})
