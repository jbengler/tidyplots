# Test the tests of the statistics
#
# Plants one deliberate bug at a time into a copy of the package, and checks
# that the stats tests notice. A bug that is missed is a blind spot of the tests.
# The package itself is never changed.
#
# Run it from the package folder, before a release or after larger changes to
# the statistics or their tests:
#
#   Rscript data-raw/planted-bugs.R              is every bug caught?
#   Rscript data-raw/planted-bugs.R --all        ... and by which test files?
#   Rscript data-raw/planted-bugs.R tukey_se     only some bugs, by name
#
# Image tests are left out on purpose, because they do not run on CI.
#
# To add a bug, add an entry to `bugs`. `find` has to occur exactly once in
# `R/stat-test.R`. If the code changes and `find` no longer matches, the script
# says so, and the entry needs an update.

bug <- function(what, find, replace) list(what = what, find = find, replace = replace)

bugs <- list(
  # Wrong numbers
  tukey_se = bug(
    "Tukey: wrong standard error",
    "sqrt(mse / 2 * (", "sqrt(mse * ("
  ),
  games_howell_df = bug(
    "Games-Howell: wrong degrees of freedom",
    "w1^2 / (n[g1] - 1)", "w1^2 / (n[g1])"
  ),
  dunn_ties = bug(
    "Dunn: no correction for ties",
    "(big_n * (big_n + 1) / 12 - tie_correction)", "(big_n * (big_n + 1) / 12)"
  ),
  groups_swapped = bug(
    "t test and Wilcoxon: the two groups are swapped",
    "x = y1, y = y2, paired", "x = y2, y = y1, paired"
  ),
  pairs_mixed_up = bug(
    "Paired tests: values are not matched by pair",
    "y2 <- d2$y[i[!is.na(i)]]", "y2 <- d2$y[seq_along(y1)]"
  ),
  adjust_by_group = bug(
    "p values are adjusted over the wrong set of comparisons",
    'spec$p.adjust.by == "group"', "FALSE"
  ),

  # Correct numbers, displayed wrongly
  missing_group = bug(
    "Brackets shift if a group is missing",
    "return(match(g, x_levels))", "return(match(g, present))"
  ),
  labels_reversed = bug(
    "Labels are on the wrong brackets",
    "text$y <- data$y + test_label_gap * value_range",
    "text$y <- data$y + test_label_gap * value_range; text$label <- rev(text$label)"
  ),
  letters_reversed = bug(
    "Letters are on the wrong groups",
    '  omnibus <- data$row_type == "omnibus"\n  data$hjust',
    '  omnibus <- data$row_type == "omnibus"\n  data$label <- rev(data$label)\n  data$hjust'
  ),
  label_unadjusted = bug(
    "Labels show p values that are not adjusted",
    "out$p.adj.signif else out$p.adj,", "out$p.adj.signif else out$p,"
  ),
  stars_unadjusted = bug(
    "Asterisks show p values that are not adjusted",
    "if (spec$signif) out$p.adj.signif else", "if (spec$signif) out$p.signif else"
  ),
  half_brackets = bug(
    "Brackets are drawn at half their width",
    "segment(data$xmin, data$xmax, data$y, data$y)",
    "segment(data$xmin, data$x, data$y, data$y)"
  ),
  dodge_mirrored = bug(
    "Brackets of color groups are mirrored",
    "(match(g, dodged) - (k + 1) / 2)", "((k + 1) / 2 - match(g, dodged))"
  ),
  hidden_gaps = bug(
    "Hidden comparisons leave gaps between brackets",
    "as.numeric(out$shown), test_block_key", "rep(1, nrow(out)), test_block_key"
  ),
  letters_height = bug(
    "Letters are at the top of the panel, not above their group",
    "groups$y <- groups$y_top + ", "groups$y <- frame$max + "
  ),
  letters_unadjusted = bug(
    "Letters are based on p values that are not adjusted",
    "comparisons$p.adj <= spec$alpha", "comparisons$p <= spec$alpha"
  )
)

# Helpers ----------------------------------------------------------------------

source_file <- "R/stat-test.R"

# All stats tests except for the images, slow ones last
find_test_files <- function() {
  files <- list.files("tests/testthat", "^test-stats?-.*[.]R$")
  slow <- files == "test-stats-rules.R"
  c(files[!slow], files[slow])
}

# Plant a bug into a copy of the package. Returns the reason if not possible.
plant <- function(bug, dir) {
  parts <- c("DESCRIPTION", "NAMESPACE", "R", "data", "tests")
  dir.create(dir)
  file.copy(parts[file.exists(parts)], dir, recursive = TRUE)
  if (is.null(bug)) return(NULL)

  path <- file.path(dir, source_file)
  code <- paste(readLines(path, encoding = "UTF-8"), collapse = "\n")
  hits <- gregexpr(bug$find, code, fixed = TRUE)[[1]]
  n <- sum(hits > 0)
  if (n != 1) return(sprintf("`find` occurs %d times in %s", n, source_file))
  code <- sub(bug$find, gsub("\\", "\\\\", bug$replace, fixed = TRUE), code, fixed = TRUE)
  writeLines(enc2utf8(code), path, useBytes = TRUE)
  tryCatch({
    parse(path, encoding = "UTF-8")
    NULL
  }, error = function(e) "the code with the bug is not valid R code")
}

# Runs in a separate R session. Returns the test files that fail.
run_tests <- function(dir, files, stop_early) {
  setwd(dir)
  suppressMessages(pkgload::load_all(quiet = TRUE))
  failed <- character()
  n <- 0
  for (file in files) {
    result <- as.data.frame(testthat::test_file(
      file.path("tests/testthat", file),
      reporter = "silent", package = "tidyplots", load_package = "none"
    ))
    n <- n + sum(result$nb)
    if (any(result$failed > 0 | result$error)) {
      failed <- c(failed, file)
      if (stop_early) break
    }
  }
  list(failed = failed, n = n)
}

# Run ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
show_all <- "--all" %in% args
selected <- setdiff(args, "--all")
unknown <- setdiff(selected, names(bugs))
if (length(unknown) > 0) {
  stop(
    "Unknown bug: ", paste(unknown, collapse = ", "),
    "\nAvailable: ", paste(names(bugs), collapse = ", "), call. = FALSE
  )
}
if (!file.exists(source_file)) stop("Run this script from the package folder.", call. = FALSE)
if (length(selected) > 0) bugs <- bugs[selected]

files <- find_test_files()
if (length(files) == 0) stop("No stats tests found.", call. = FALSE)
work_dir <- tempfile("planted-bugs-")
dir.create(work_dir)

# The first job has no bug: if the tests fail anyway, "caught" means nothing
jobs <- c(list(no_bug = NULL), bugs)
problems <- lapply(names(jobs), function(name) plant(jobs[[name]], file.path(work_dir, name)))
names(problems) <- names(jobs)
waiting <- names(jobs)[vapply(problems, is.null, logical(1))]

# Half of the cores, so that the computer stays usable
workers <- max(1, parallel::detectCores() %/% 2, na.rm = TRUE)
cat(sprintf("Testing %d planted bugs, %d at a time ...\n", length(bugs), workers))

running <- list()
results <- list()
while (length(waiting) > 0 || length(running) > 0) {
  while (length(waiting) > 0 && length(running) < workers) {
    name <- waiting[1]
    waiting <- waiting[-1]
    running[[name]] <- callr::r_bg(
      run_tests,
      args = list(file.path(work_dir, name), files, stop_early = !show_all),
      env = c(callr::rcmd_safe_env(), CI = "true", NOT_CRAN = "true")
    )
  }
  Sys.sleep(0.2)
  for (name in names(running)) {
    if (running[[name]]$is_alive()) next
    results[[name]] <- tryCatch(
      running[[name]]$get_result(),
      error = function(e) list(crash = conditionMessage(e))
    )
    running[[name]] <- NULL
  }
}
unlink(work_dir, recursive = TRUE)

# Report ------------------------------------------------------------------------

short <- function(files) paste(sub("^test-(.*)[.]R$", "\\1", files), collapse = ", ")

clean <- results$no_bug
if (!is.null(clean$crash) || length(clean$failed) > 0) {
  cat("\nThe tests already fail without a planted bug. Fix this first:\n ")
  cat(if (is.null(clean$crash)) short(clean$failed) else clean$crash, "\n")
  quit(status = 1)
}

status <- vapply(names(bugs), function(name) {
  if (!is.null(problems[[name]])) return("NOT TESTED")
  if (!is.null(results[[name]]$crash)) return("NOT TESTED")
  if (length(results[[name]]$failed) > 0) "caught" else "MISSED"
}, character(1))
detail <- vapply(names(bugs), function(name) {
  c(problems[[name]], results[[name]]$crash, short(results[[name]]$failed))[1]
}, character(1))

cat(sprintf("\n%-10s  %-18s  %-58s  %s\n", "Result", "Name", "Bug",
            if (show_all) "Caught by" else "First caught by"))
cat(sprintf("%-10s  %-18s  %-58s  %s\n", status, names(bugs),
            vapply(bugs, function(x) x$what, character(1)), detail), sep = "")
cat(sprintf("\n%d of %d planted bugs caught. Without a bug, all %d checks pass.\n",
            sum(status == "caught"), length(bugs), clean$n))
if (any(status == "MISSED")) cat("MISSED: the tests have a blind spot here.\n")
if (any(status == "NOT TESTED")) cat("NOT TESTED: update the entry in `bugs`.\n")
quit(status = as.integer(any(status != "caught")))
