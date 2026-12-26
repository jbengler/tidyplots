# Statistical comparisons ------------------------------------------------------
#
# Tests are computed with base R when the plot is built, separately for each
# block and on the final plot data. A block is a panel, or a group of the
# discrete axis when color groups are compared. Each block gives two tables:
# * comparisons: one row per pair of groups, drawn as brackets
# * groups: one row per group, e.g. the number of values
# * omnibus: one row per block with the omnibus test (`add_test_omnibus()`)
# The layer data holds the tables as rows of one data frame, with the column
# `row_type`. `get_stats()` returns them. Comparisons are drawn as brackets,
# or summarized as compact letters above each group (`add_test_letters()`).

# R function that computes a method, via its default method. The methods are
# listed in `test_methods`.
test_function <- function(method) {
  utils::getS3method(test_methods[[method]]$generic, "default")
}

test_method_aliases <- c(
  t_test = "t_test",
  t.test = "t_test",
  ttest = "t_test",
  wilcox_test = "wilcox_test",
  wilcox.test = "wilcox_test",
  wilcox = "wilcox_test",
  wilcoxon = "wilcox_test",
  tukey_hsd = "tukey_hsd",
  tukey = "tukey_hsd",
  TukeyHSD = "tukey_hsd",
  games_howell = "games_howell",
  games_howell_test = "games_howell",
  dunn_test = "dunn_test",
  dunn = "dunn_test"
)

# Argument checks ----------------------------------------------------------------
#
# Settings are checked when the test is added, so that mistakes are errors
# instead of missing or wrong comparisons in the plot.

check_test_method <- function(method, call = rlang::caller_env()) {
  if (!rlang::is_string(method) || !method %in% names(test_method_aliases)) {
    cli::cli_abort(
      c(
        "{.arg method} must be one of {.val {names(test_methods)}}.",
        "i" = "For other methods, compute the statistics yourself and use {.fn add_test_pvalue_manual}."
      ),
      call = call
    )
  }
  unname(test_method_aliases[method])
}

# Tests compare the groups of a discrete axis on a continuous axis. Returns
# whether the plot is flipped, i.e. has a discrete y axis.
check_test_axes <- function(plot, call = rlang::caller_env()) {
  if (is_discrete(plot, "x") && is_continuous(plot, "y")) {
    return(FALSE)
  }
  if (test_is_flipped(plot)) {
    return(TRUE)
  }
  cli::cli_abort(
    "Statistical tests require one discrete and one continuous axis.",
    call = call
  )
}

# `method.args` must be arguments of the test function. Unknown arguments
# would otherwise be silently swallowed by its `...`.
check_test_method_args <- function(method, method.args, call = rlang::caller_env()) {
  if (!is.list(method.args) || (length(method.args) > 0 && !rlang::is_named(method.args))) {
    cli::cli_abort("{.arg method_args} must be a named list.", call = call)
  }
  if ("paired" %in% names(method.args)) {
    cli::cli_abort(
      "Use {.arg paired_by} instead of {.code method_args = list(paired = ...)}.",
      call = call
    )
  }
  if ("comparisons" %in% names(method.args)) {
    cli::cli_abort(
      "Use {.arg comparisons} instead of {.code method_args = list(comparisons = ...)}.",
      call = call
    )
  }
  if (is.null(test_methods[[method]]$generic)) {
    if (length(method.args) > 0) {
      cli::cli_abort("{.arg method_args} are not supported for {.val {method}}.", call = call)
    }
    return(method.args)
  }
  allowed <- setdiff(names(formals(test_function(method))), c("x", "y", "paired", "..."))
  unknown <- setdiff(names(method.args), allowed)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Unknown {.arg method_args} for {.val {method}}: {.arg {unknown}}.",
        "i" = "Allowed are {.arg {allowed}}."
      ),
      call = call
    )
  }
  method.args
}

# Settings that a method does not support are errors, not silently ignored
check_test_settings <- function(method, paired, p.adjust.method, call = rlang::caller_env()) {
  properties <- test_methods[[method]]
  if (paired && !properties$paired) {
    cli::cli_abort(
      c(
        "{.val {method}} does not support paired comparisons.",
        "i" = "Use {.val t_test} or {.val wilcox_test} with {.arg paired_by}."
      ),
      call = call
    )
  }
  if (properties$adjusted && p.adjust.method != "none") {
    cli::cli_abort(
      c(
        "The p values of {.val {method}} are already adjusted for multiple comparisons.",
        "i" = "Use {.code p_adjust_method = \"none\"}."
      ),
      call = call
    )
  }
}

# Groups of a discrete variable, in the order of the axis or legend
test_levels <- function(v) {
  if (is.factor(v)) levels(v) else sort(unique(as.character(v[!is.na(v)])))
}

# Groups are given by their names, i.e. the labels in the plot. Numbers are
# read as names, e.g. for a variable with levels 1, 2, and 5. Positions are
# not supported, because they would silently refer to other groups after the
# levels are reordered. Returns the names.
test_group_names <- function(x, levels, var, arg, call) {
  if (!(is.character(x) || is.numeric(x) || is.factor(x))) {
    cli::cli_abort("{.arg {arg}} must contain group names.", call = call)
  }
  names <- as.character(x)
  bad <- setdiff(names, levels)
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} refers to group{?s} {.val {bad}}, which {?is/are} not in {.field {var}}.",
        "i" = "Groups of {.field {var}} are {.val {levels}}."
      ),
      call = call
    )
  }
  names
}

# Numbers that are no group names but valid positions were probably meant as
# positions, as in earlier versions. Suggests the names instead.
test_abort_positions <- function(x, levels, arg, call) {
  numbers <- unlist(x)
  if (!is.numeric(numbers) || any(as.character(numbers) %in% levels)) {
    return(invisible())
  }
  if (all(numbers == round(numbers) & numbers >= 1 & numbers <= length(levels))) {
    suggestion <- if (is.list(x)) {
      lapply(x, function(i) levels[i])
    } else {
      levels[x]
    }
    cli::cli_abort(
      c(
        "Group positions are no longer supported in {.arg {arg}}.",
        "i" = "Use group names instead: {.code {arg} = {paste(deparse(suggestion), collapse = '')}}."
      ),
      call = call
    )
  }
}

# Checks `ref.group` and `comparisons` and returns them as group names
check_test_comparisons <- function(ref.group, comparisons, levels, var, call = rlang::caller_env()) {
  if (!is.null(ref.group) && !is.null(comparisons)) {
    cli::cli_abort("Use either {.arg ref_group} or {.arg comparisons}, not both.", call = call)
  }
  if (!is.null(ref.group)) {
    if (length(ref.group) != 1) {
      cli::cli_abort("{.arg ref_group} must be a single group.", call = call)
    }
    test_abort_positions(ref.group, levels, "ref_group", call)
    ref.group <- test_group_names(ref.group, levels, var, "ref_group", call)
  }
  if (!is.null(comparisons)) {
    if (!is.list(comparisons) || !all(lengths(comparisons) == 2)) {
      cli::cli_abort(
        "{.arg comparisons} must be a list of pairs of groups, e.g. {.code list(c(\"A\", \"B\"), c(\"A\", \"C\"))}.",
        call = call
      )
    }
    test_abort_positions(comparisons, levels, "comparisons", call)
    comparisons <- lapply(comparisons, test_group_names, levels, var, "comparisons", call)
  }
  list(ref.group = ref.group, comparisons = comparisons)
}

check_test_hide_ns <- function(hide_ns, call = rlang::caller_env()) {
  if (!(rlang::is_bool(hide_ns) || identical(hide_ns, "p") || identical(hide_ns, "p.adj"))) {
    cli::cli_abort(
      "{.arg hide_ns} must be {.code TRUE}, {.code FALSE}, {.val p}, or {.val p.adj}.",
      call = call
    )
  }
}

# `signif_symbols` is a named vector of the upper limits of the p value
# intervals, so that symbols and limits cannot get out of sync. Returns the
# cutpoints and symbols, as in `stats::symnum()`.
check_signif_symbols <- function(x, call = rlang::caller_env()) {
  if (
    !is.numeric(x) ||
      is.null(names(x)) ||
      any(names(x) %in% c("", NA)) ||
      anyNA(x) ||
      is.unsorted(x, strictly = TRUE) ||
      x[1] <= 0 ||
      x[length(x)] != 1
  ) {
    cli::cli_abort(
      c(
        "{.arg signif_symbols} must be a named vector of increasing upper limits of p values, ending with 1.",
        "i" = "For example {.code c(\"***\" = 0.001, \"**\" = 0.01, \"*\" = 0.05, \"ns\" = 1)}."
      ),
      call = call
    )
  }
  list(cutpoints = c(0, unname(x)), symbols = names(x))
}

# Arguments renamed from dots to underscores. The names of tidyplots 0.4.0
# are still accepted by the functions of 0.4.0, with a deprecation warning.
test_renamed_args <- c(
  p.adjust.method = "p_adjust_method",
  p.adjust.by = "p_adjust_by",
  ref.group = "ref_group",
  hide.ns = "hide_ns",
  method.args = "method_args",
  step.increase = "step_increase",
  bracket.nudge.y = "bracket_nudge",
  label.size = "fontsize",
  symnum.args = "signif_symbols",
  tip.length = "tip_length"
)

# Functions of tidyplots 0.4.0, in which the names of 0.4.0 are deprecated
test_released_functions <- c("add_test_pvalue", "add_test_asterisks")

# Names of the development version before the renaming, never released
test_renamed_unreleased <- c(
  xmin = "bracket_start",
  xmax = "bracket_end",
  y.position = "bracket_position",
  bracket.size = "linewidth",
  remove.bracket = "hide_brackets",
  nudge.y = "nudge"
)

# Checks `dots` of the function the user called (`fn`, with the arguments
# `fn_args` and the frame `env`) for old argument names. In functions of
# tidyplots 0.4.0, the names of 0.4.0 are moved to their new names in `env`,
# with a deprecation warning. Otherwise, old names are errors that name the
# new argument, so that they are not silently ignored. Returns the other
# `dots`.
test_deprecated_args <- function(dots, fn, fn_args, env, call = rlang::caller_env()) {
  released <- fn %in% test_released_functions
  renamed <- c(test_renamed_args, test_renamed_unreleased)
  old <- intersect(names(dots), names(renamed))
  for (o in old) {
    new <- renamed[[o]]
    if (!new %in% fn_args) {
      cli::cli_abort("{.arg {o}} is not an argument of {.fn {fn}}.", call = call)
    }
    if (!released || !o %in% names(test_renamed_args)) {
      cli::cli_abort("Use {.arg {new}} instead of {.arg {o}}.", call = call)
    }
    # given directly or forwarded by a wrapper function
    if (!eval(call("missing", as.name(new)), env)) {
      cli::cli_abort("Use {.arg {new}} instead of {.arg {o}}, not both.", call = call)
    }
    lifecycle::deprecate_warn(
      "0.5.0",
      paste0(fn, "(", o, ")"),
      paste0(fn, "(", new, ")"),
      user_env = rlang::caller_env(2)
    )
    value <- dots[[o]]
    # `label.size` was in mm, `fontsize` is in points
    if (o == "label.size") value <- value * ggplot2::.pt
    if (o == "symnum.args") value <- test_symnum_to_signif(value)
    assign(new, value, envir = env)
  }
  dots[setdiff(names(dots), old)]
}

# `symnum.args` of tidyplots 0.4.0 as `signif_symbols`
test_symnum_to_signif <- function(x) {
  if (!is.list(x) || is.null(x$cutpoints) || is.null(x$symbols)) {
    return(x)
  }
  stats::setNames(pmin(x$cutpoints[-1], 1), x$symbols)
}

# `accuracy` and `alpha`
check_test_fraction <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1 || !(x > 0 && x < 1)) {
    cli::cli_abort("{.arg {arg}} must be a single number between 0 and 1, e.g. {.code 0.001}.", call = call)
  }
}

# `label` with glue templates was replaced by `accuracy`. In `...`, it would
# otherwise set the same text for all brackets.
check_test_no_label <- function(dots, signif, call = rlang::caller_env()) {
  if ("label" %in% names(dots)) {
    cli::cli_abort(
      c(
        "{.arg label} is no longer supported.",
        "i" = if (!signif) "Use {.arg accuracy} to set the precision of the p values, e.g. {.code accuracy = 0.001}.",
        "i" = "For other labels, get the results with {.fn get_stats}, add a column with the labels, and use {.fn add_test_pvalue_manual}."
      ),
      call = call
    )
  }
}

# Horizontal plots have a discrete y axis and a continuous x axis
test_is_flipped <- function(plot) {
  is_discrete(plot, "y") && is_continuous(plot, "x")
}

# Significance symbols of `add_test_letters()`: the default `signif_symbols`
# of `add_test_pvalue()` and `add_test_asterisks()`
test_symnum_args <- check_signif_symbols(c("***" = 0.001, "**" = 0.01, "*" = 0.05, "ns" = 1))

# Groups compared: those of the discrete axis, or the color groups within
# each group of the discrete axis if a different discrete variable is mapped
# to color
test_grouping <- function(plot, flipped) {
  x_var <- get_variable(plot, if (flipped) "y" else "x")
  color_var <- get_variable(plot, "colour")
  within_colour <- color_var != ".single_color" &&
    color_var != x_var &&
    is_discrete(plot, "colour")
  list(
    x_var = x_var,
    within_colour = within_colour,
    group_var = if (within_colour) color_var else x_var
  )
}

# Adds the layer of `add_test_pvalue()` and `add_test_letters()`. The tests
# use the values of the continuous axis as they are in the data.
test_layer <- function(plot, spec, flipped, paired_quo, params) {
  mapping <- ggplot2::aes(test_y = !!plot$mapping[[if (flipped) "x" else "y"]])
  if (spec$paired) {
    mapping$pair_id <- paired_quo
  }
  if (spec$within_colour) {
    mapping$test_group <- plot$mapping$colour
  }
  plot +
    ggplot2::layer(
      stat = StatTidyplotsTest,
      geom = GeomTidyplotsBracket,
      mapping = mapping,
      data = NULL,
      position = "identity",
      inherit.aes = TRUE,
      show.legend = FALSE,
      params = c(
        list(spec = spec, flipped_aes = flipped, dodge_width = plot$tidyplot$dodge_width),
        params
      )
    )
}

# Padding on the continuous axis above the data, from its parts: the padding
# of brackets or letters (`compare`), which replaces the plot's padding
# (`base`), and the padding of the label of `add_test_omnibus()`
# (`omnibus`), which is added. Each layer sets only its own part, so that the
# order of the layers does not matter.
test_set_padding <- function(plot, flipped, part, value) {
  axis <- if (flipped) "padding_x" else "padding_y"
  parts <- plot$tidyplot$test_padding %||% list(base = plot$tidyplot[[axis]][[2]])
  parts[[part]] <- value
  plot$tidyplot$test_padding <- parts
  top <- (parts$compare %||% parts$base) + (parts$omnibus %||% 0)
  adjust <- if (flipped) adjust_x_axis else adjust_y_axis
  adjust(plot, padding = c(NA, top))
}

# Tests --------------------------------------------------------------------------

# Evaluates `expr`, recording its error and warnings instead of raising
# them. Returns a list with the `value`, the `error` message or `NULL`, and
# the warnings as `notes`.
test_capture <- function(expr) {
  notes <- character()
  value <- withCallingHandlers(
    tryCatch(expr, error = function(e) structure(list(conditionMessage(e)), class = "test_error")),
    warning = function(w) {
      notes <<- c(notes, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  error <- if (inherits(value, "test_error")) value[[1]]
  list(value = if (is.null(error)) value, error = error, notes = notes)
}

# Values of the groups of a block without missing values, and only groups
# with values, as used by post-hoc and omnibus tests
test_group_values <- function(by_group) {
  groups <- lapply(by_group, function(d) d$y[!is.na(d$y)])
  groups[lengths(groups) > 0]
}

test_row <- function(
  n1 = NA_integer_,
  n2 = NA_integer_,
  method = NA_character_,
  statistic_name = NA_character_,
  statistic = NA_real_,
  df = NA_real_,
  p = NA_real_,
  status = "computed",
  notes = ""
) {
  list(
    n1 = n1, n2 = n2, method = method, statistic_name = statistic_name,
    statistic = statistic, df = df, p = p, status = status, notes = notes
  )
}

# One comparison of two samples. Paired values are matched by `pair_id`, not
# by row order. Values without an id or without a partner are excluded, and
# ids must be unique within each group. Errors and warnings of the test are
# recorded, not raised.
test_compare <- function(d1, d2, fun, paired, args) {
  notes <- character()
  if (paired) {
    ids1 <- d1$pair_id[!is.na(d1$pair_id)]
    ids2 <- d2$pair_id[!is.na(d2$pair_id)]
    if (anyDuplicated(ids1) || anyDuplicated(ids2)) {
      return(test_row(
        sum(!is.na(d1$y)), sum(!is.na(d2$y)),
        status = "failed",
        notes = "paired_by ids are not unique within a group"
      ))
    }
    n_values <- sum(!is.na(d1$y)) + sum(!is.na(d2$y))
    d1 <- d1[!is.na(d1$y) & !is.na(d1$pair_id), , drop = FALSE]
    d2 <- d2[!is.na(d2$y) & !is.na(d2$pair_id), , drop = FALSE]
    i <- match(d1$pair_id, d2$pair_id)
    y1 <- d1$y[!is.na(i)]
    y2 <- d2$y[i[!is.na(i)]]
    unmatched <- n_values - 2 * length(y1)
    if (unmatched > 0) {
      notes <- paste(unmatched, ngettext(unmatched, "value", "values"), "without a complete pair excluded")
    }
  } else {
    y1 <- d1$y[!is.na(d1$y)]
    y2 <- d2$y[!is.na(d2$y)]
  }
  result <- test_capture(rlang::exec(fun, x = y1, y = y2, paired = paired, !!!args))
  notes <- c(notes, result$notes)
  if (!is.null(result$error)) {
    return(test_row(
      length(y1), length(y2),
      status = "failed",
      notes = paste(c(result$error, notes), collapse = "; ")
    ))
  }
  r <- result$value
  test_row(
    length(y1), length(y2),
    method = r$method,
    statistic_name = names(r$statistic),
    statistic = unname(r$statistic),
    df = if (is.null(r$parameter)) NA_real_ else unname(r$parameter),
    p = r$p.value,
    notes = paste(notes, collapse = "; ")
  )
}

# Methods ------------------------------------------------------------------------
#
# Each method has
# * `generic`: the R function that computes it, see `test_function()`, or
#   `NULL` if tidyplots computes it. Its arguments are allowed in
#   `method.args`.
# * `compare(by_group, pairs, method, paired, args)`: one result row per pair
#   of groups. `by_group` holds the values of all groups of the block, not
#   only those compared, because post-hoc tests use all groups.
# * `paired`: whether `paired_by` is supported.
# * `adjusted`: whether the p values are already adjusted for all pairs of
#   groups in the block, so that `p.adjust.method` must be `"none"`.

test_compare_pairs <- function(by_group, pairs, method, paired, args) {
  fun <- test_function(method)
  lapply(pairs, function(cmp) {
    test_compare(by_group[[cmp[1]]], by_group[[cmp[2]]], fun, paired, args)
  })
}

# Post-hoc tests use all groups of the block with values, e.g. for a pooled
# variance or ranks. `compute(groups, g1, g2)` gets a named list with the
# values of each group and returns a list with `method`, `statistic_name`,
# and vectors `statistic`, `df`, and `p`, one per pair.
test_compare_all_groups <- function(compute) {
  function(by_group, pairs, method, paired, args) {
    groups <- test_group_values(by_group)
    g1 <- vapply(pairs, `[[`, character(1), 1)
    g2 <- vapply(pairs, `[[`, character(1), 2)
    n <- function(g) if (g %in% names(groups)) length(groups[[g]]) else 0L
    result <- test_capture(compute(groups, g1, g2))
    res <- result$value
    notes <- result$notes
    lapply(seq_along(pairs), function(i) {
      if (!is.null(result$error) || !is.finite(res$p[i])) {
        return(test_row(
          n(g1[i]), n(g2[i]),
          status = "failed",
          notes = paste(c(result$error %||% "not enough values", notes), collapse = "; ")
        ))
      }
      test_row(
        n(g1[i]), n(g2[i]),
        method = res$method,
        statistic_name = res$statistic_name,
        statistic = unname(res$statistic[i]),
        df = unname(res$df[i]),
        p = unname(res$p[i]),
        notes = paste(notes, collapse = "; ")
      )
    })
  }
}

# Without variation within the groups, differences between them would get
# p = 0. As in `stats::t.test()`, this is an error, with a tolerance for
# rounding errors relative to the size of the means.
test_check_variation <- function(groups) {
  df <- sum(lengths(groups)) - length(groups)
  if (df < 1) {
    return(invisible())
  }
  m <- vapply(groups, mean, numeric(1))
  ss <- sum(vapply(groups, function(v) sum((v - mean(v))^2), numeric(1)))
  if (isTRUE(sqrt(ss / df) <= 10 * .Machine$double.eps * max(abs(m)))) {
    stop("no variation within the groups")
  }
}

# Tukey's HSD with the Tukey-Kramer standard error for unequal group sizes,
# as in `stats::TukeyHSD()`. The variance is pooled over all groups.
test_tukey <- function(groups, g1, g2) {
  test_check_variation(groups)
  n <- lengths(groups)
  m <- vapply(groups, mean, numeric(1))
  df <- sum(n) - length(groups)
  if (df < 1) {
    stop("not enough values to estimate the variance")
  }
  mse <- sum(vapply(groups, function(v) sum((v - mean(v))^2), numeric(1))) / df
  q <- (m[g1] - m[g2]) / sqrt(mse / 2 * (1 / n[g1] + 1 / n[g2]))
  list(
    method = "Tukey's HSD (Tukey-Kramer)",
    statistic_name = "q",
    statistic = q,
    df = rep(df, length(g1)),
    p = stats::ptukey(abs(q), nmeans = length(groups), df = df, lower.tail = FALSE)
  )
}

# Games-Howell test: Welch standard error and degrees of freedom for each
# pair, p values from the studentized range distribution
test_games_howell <- function(groups, g1, g2) {
  test_check_variation(groups)
  n <- lengths(groups)
  m <- vapply(groups, mean, numeric(1))
  v <- vapply(groups, stats::var, numeric(1))
  w1 <- v[g1] / n[g1]
  w2 <- v[g2] / n[g2]
  t <- (m[g1] - m[g2]) / sqrt(w1 + w2)
  df <- (w1 + w2)^2 / (w1^2 / (n[g1] - 1) + w2^2 / (n[g2] - 1))
  list(
    method = "Games-Howell test",
    statistic_name = "t",
    statistic = t,
    df = df,
    p = stats::ptukey(abs(t) * sqrt(2), nmeans = length(groups), df = df, lower.tail = FALSE)
  )
}

# Dunn's test: mean ranks over all groups, corrected for ties, normal
# approximation. The p values are not adjusted, see `p.adjust.method`.
test_dunn <- function(groups, g1, g2) {
  n <- lengths(groups)
  r <- rank(unlist(groups, use.names = FALSE))
  big_n <- length(r)
  mean_rank <- vapply(
    split(r, factor(rep(names(groups), n), levels = names(groups))),
    mean,
    numeric(1)
  )
  ties <- table(r)
  tie_correction <- sum(ties^3 - ties) / (12 * (big_n - 1))
  z <- (mean_rank[g1] - mean_rank[g2]) /
    sqrt((big_n * (big_n + 1) / 12 - tie_correction) * (1 / n[g1] + 1 / n[g2]))
  list(
    method = "Dunn's test (ties corrected)",
    statistic_name = "z",
    statistic = z,
    df = rep(NA_real_, length(g1)),
    p = 2 * stats::pnorm(-abs(z))
  )
}

# Omnibus tests of all groups of a block. Each returns a list with `method`,
# `statistic_name`, `statistic`, `df1`, `df2`, and `p`.
test_anova <- function(groups, var.equal) {
  test_check_variation(groups)
  y <- unlist(groups, use.names = FALSE)
  g <- factor(rep(names(groups), lengths(groups)), levels = names(groups))
  r <- stats::oneway.test(y ~ g, var.equal = var.equal)
  list(
    method = r$method,
    statistic_name = "F",
    statistic = unname(r$statistic),
    df1 = unname(r$parameter[1]),
    df2 = unname(r$parameter[2]),
    p = r$p.value
  )
}

test_kruskal <- function(groups) {
  r <- stats::kruskal.test(unname(groups))
  list(
    method = r$method,
    statistic_name = "chi-squared",
    statistic = unname(r$statistic),
    df1 = unname(r$parameter),
    df2 = NA_real_,
    p = r$p.value
  )
}

# Omnibus tests of `add_test_omnibus()`, with the name shown in the label
test_omnibus_methods <- list(
  anova = list(name = "ANOVA", compute = function(g) test_anova(g, var.equal = TRUE)),
  welch_anova = list(name = "Welch ANOVA", compute = function(g) test_anova(g, var.equal = FALSE)),
  kruskal_wallis = list(name = "Kruskal-Wallis", compute = test_kruskal)
)

test_methods <- list(
  t_test = list(
    generic = "t.test", compare = test_compare_pairs,
    paired = TRUE, adjusted = FALSE
  ),
  wilcox_test = list(
    generic = "wilcox.test", compare = test_compare_pairs,
    paired = TRUE, adjusted = FALSE
  ),
  tukey_hsd = list(
    generic = NULL, compare = test_compare_all_groups(test_tukey),
    paired = FALSE, adjusted = TRUE
  ),
  games_howell = list(
    generic = NULL, compare = test_compare_all_groups(test_games_howell),
    paired = FALSE, adjusted = TRUE
  ),
  dunn_test = list(
    generic = NULL, compare = test_compare_all_groups(test_dunn),
    paired = FALSE, adjusted = FALSE
  )
)

# Omnibus test of a block, one row. Needs at least two groups with values.
test_omnibus <- function(by_group, method) {
  omnibus <- test_omnibus_methods[[method]]
  groups <- test_group_values(by_group)
  row <- list(
    method = NA_character_, statistic_name = NA_character_, statistic = NA_real_,
    df1 = NA_real_, df2 = NA_real_, p = NA_real_, status = "computed", notes = ""
  )
  if (length(groups) < 2) {
    return(utils::modifyList(row, list(status = "skipped", notes = "fewer than two groups with values")))
  }
  result <- test_capture(omnibus$compute(groups))
  notes <- paste(c(result$error, result$notes), collapse = "; ")
  if (!is.null(result$error) || !is.finite(result$value$p)) {
    if (is.null(result$error)) notes <- paste(c("not enough values", result$notes), collapse = "; ")
    return(utils::modifyList(row, list(status = "failed", notes = notes)))
  }
  utils::modifyList(row, c(result$value, list(name = omnibus$name, notes = notes)))
}

# Significance symbols. As in `stats::symnum()`, intervals include their upper
# cutpoint, e.g. p = 0.05 gets the symbol of the interval (0.01, 0.05].
test_signif <- function(p, symnum.args) {
  as.character(cut(
    p,
    breaks = symnum.args$cutpoints,
    labels = symnum.args$symbols,
    right = TRUE,
    include.lowest = TRUE
  ))
}

# `label` of pre-computed statistics has no default, so that the column
# shown, e.g. adjusted or unadjusted p values, is a deliberate choice
test_abort_missing_label <- function(data, call = rlang::caller_env()) {
  cli::cli_abort(
    c(
      "{.arg label} is missing.",
      "i" = "Choose the column of {.arg data} with the labels, e.g. {.code label = \"p.adj\"}.",
      "i" = if (is.data.frame(data)) "Columns of {.arg data} are {.val {names(data)}}."
    ),
    call = call
  )
}

# `label` of pre-computed statistics is the name of a column of `data`
check_manual_label <- function(label, data, call = rlang::caller_env()) {
  if (!rlang::is_string(label) || !label %in% names(data)) {
    cli::cli_abort(
      c(
        "{.arg label} must be the name of a column in {.arg data}.",
        "i" = if (rlang::is_string(label) && grepl("{", label, fixed = TRUE)) {
          "Glue templates are no longer supported. Add a column with the labels to {.arg data}, and use {.arg accuracy} for the precision of p values."
        }
      ),
      call = call
    )
  }
}

# Which pre-computed comparisons are not significant? The label decides if it
# holds significance symbols. Otherwise, the symbols that belong to it are
# used, so that adjusted p values are not hidden by unadjusted significance.
test_manual_ns <- function(data, label) {
  symbols <- c("p.adj.signif", "p.signif")
  if (label %in% symbols || any(data[[label]] %in% "ns")) {
    return(data[[label]] %in% "ns")
  }
  if (label == "p") symbols <- rev(symbols)
  column <- intersect(symbols, names(data))
  if (length(column) == 0) {
    return(rep(FALSE, nrow(data)))
  }
  data[[column[1]]] %in% "ns"
}

# Labels of brackets: p values formatted with `accuracy`, or other values,
# e.g. significance symbols, as they are. Missing values give no label.
test_format_labels <- function(x, accuracy) {
  out <- if (is.numeric(x)) format_p_value(x, accuracy) else as.character(x)
  out[is.na(x)] <- ""
  out
}

# Is a comparison hidden by `hide.ns`? Non-significant comparisons are those
# in the last interval of the significance symbols, whatever its symbol.
test_hidden <- function(results, hide.ns, symnum.args) {
  if (isFALSE(hide.ns)) {
    return(rep(FALSE, nrow(results)))
  }
  p <- if (identical(hide.ns, "p")) results$p else results$p.adj
  cutpoints <- symnum.args$cutpoints
  !is.na(p) & p > cutpoints[length(cutpoints) - 1]
}

# Comparisons of one block, i.e. a panel or a group of the discrete axis.
# Requested comparisons (`ref.group`, `comparisons`) are always reported,
# also when a group is not present. Without a request, all pairs of the
# groups present are compared.
test_pairs <- function(present, ref, comparisons) {
  if (!is.null(comparisons)) {
    return(comparisons)
  }
  if (!is.null(ref)) {
    return(lapply(setdiff(present, ref), function(g) c(ref, g)))
  }
  if (length(present) < 2) {
    return(list())
  }
  asplit(utils::combn(present, 2), 2)
}

StatTidyplotsTest <- ggplot2::ggproto(
  "StatTidyplotsTest",
  ggplot2::Stat,
  # `test_y` holds the values of the continuous axis as they are in the data,
  # i.e. before axis transformations and limits. Tests use these values.
  # Flipped plots (discrete y axis) are computed in the orientation of a
  # vertical plot, as in ggplot2's `flip_data()` pattern.
  #
  # There is no required aesthetic, so that `Stat$compute_layer()` keeps rows
  # with missing values: comparisons of groups without values are reported as
  # failed. `test_y` is always mapped by `test_layer()`.
  required_aes = character(),
  optional_aes = c("x", "y", "test_y", "pair_id", "test_group"),
  dropped_aes = c("test_y", "pair_id", "test_group", "colour", "fill", "group", "shape", "size"),

  # Warnings are given once per layer, for the results of all panels
  finish_layer = function(self, data, params) {
    test_warn_layer(data, params$spec)
    data
  },

  compute_panel = function(
    data,
    scales,
    spec,
    flipped_aes = FALSE,
    dodge_width = 0.8,
    step.increase = 0.15,
    bracket.nudge.y = 0.1
  ) {
    data <- ggplot2::flip_data(data, flipped_aes)
    if (flipped_aes) {
      scales <- list(x = scales$y, y = scales$x)
    }
    data <- data[!is.na(data$x), , drop = FALSE]
    x_levels <- scales$x$get_limits()
    data$.group <- if (spec$within_colour) as.character(data$test_group) else x_levels[data$x]
    group_levels <- if (spec$within_colour) test_levels(data$test_group) else x_levels
    values <- data.frame(
      x = data$x,
      .group = data$.group,
      y = data$test_y,
      y_shown = data$y,
      pair_id = data$pair_id %||% NA
    )
    blocks <- if (spec$within_colour) split(values, values$x) else list(values)
    results <- lapply(
      blocks,
      test_block,
      spec = spec,
      group_levels = group_levels,
      x_levels = x_levels,
      dodge_width = dodge_width
    )
    table <- function(name) dplyr::bind_rows(lapply(results, `[[`, name))
    comparisons <- table("comparisons")
    if (nrow(comparisons) > 0) {
      comparisons <- test_adjust(comparisons, spec)
      if (spec$display == "brackets") {
        comparisons <- test_place_brackets(comparisons, data$y, spec, step.increase, bracket.nudge.y)
      }
    }
    omnibus <- table("omnibus")
    if (nrow(omnibus) > 0) {
      omnibus <- test_finish_omnibus(omnibus, spec, x_levels, flipped_aes)
    }
    groups <- table("groups")
    if (spec$display == "letters" && nrow(groups) > 0) {
      groups <- test_finish_letters(groups, comparisons, data$y, spec, bracket.nudge.y)
    }
    out <- dplyr::bind_rows(
      comparison = comparisons,
      group = groups,
      omnibus = omnibus,
      .id = "row_type"
    )
    if (nrow(out) == 0) {
      return(data.frame())
    }
    # Comparisons are drawn as brackets, omnibus tests and letters as text
    out <- as.data.frame(out)
    out$shown <- if (is.null(out$shown)) FALSE else out$shown %in% TRUE
    out$label <- if (is.null(out$label)) "" else ifelse(is.na(out$label), "", out$label)
    out$x <- (out$xmin + out$xmax) / 2
    out$flipped_aes <- flipped_aes
    ggplot2::flip_data(out, flipped_aes)
  }
)

# Results of one block, i.e. the panel, or one group of the discrete axis
# when color groups are compared. `values` has the columns `x`, `.group`,
# `y`, and `pair_id`. Returns a list with the tables `comparisons`, `groups`,
# and `omnibus`.
test_block <- function(values, spec, group_levels, x_levels, dodge_width) {
  present <- group_levels[group_levels %in% values$.group]
  by_group <- split(values[c("y", "y_shown", "pair_id")], values$.group)
  n <- vapply(present, function(g) sum(!is.na(by_group[[g]]$y)), integer(1), USE.NAMES = FALSE)
  axis_group <- if (spec$within_colour) x_levels[values$x[1]] else NA_character_
  # positions of the color groups, as in `position_dodge()`, which dodges
  # only the groups with values
  dodged <- present[n > 0]
  position <- function(g) {
    if (!spec$within_colour) {
      return(match(g, x_levels))
    }
    k <- length(dodged)
    values$x[1] + (match(g, dodged) - (k + 1) / 2) * dodge_width / k
  }

  groups <- data.frame(
    group = present,
    n = n,
    axis_group = rep(axis_group, length(present)),
    xmin = position(present),
    # highest value shown, to place letters above the group
    y_top = vapply(present, function(g) {
      y <- by_group[[g]]$y_shown
      y <- y[is.finite(y)]
      if (length(y) > 0) max(y) else NA_real_
    }, numeric(1), USE.NAMES = FALSE)
  )
  groups$xmax <- groups$xmin

  if (spec$display == "omnibus") {
    omnibus <- test_omnibus(by_group[present], spec$omnibus)
    omnibus$axis_group <- axis_group
    return(list(comparisons = NULL, groups = groups, omnibus = omnibus))
  }
  omnibus <- NULL

  # group names, see `check_test_comparisons()`
  pairs <- test_pairs(present, spec$ref.group, spec$comparisons)
  if (length(pairs) == 0) {
    return(list(comparisons = NULL, groups = groups, omnibus = omnibus))
  }
  # Requested pairs with a group that is not present are skipped
  valid <- vapply(pairs, function(cmp) all(cmp %in% present), logical(1))
  rows <- vector("list", length(pairs))
  rows[!valid] <- lapply(pairs[!valid], function(cmp) {
    test_row(
      status = "skipped",
      notes = paste("not present:", paste(setdiff(cmp, present), collapse = ", "))
    )
  })
  rows[valid] <- test_methods[[spec$method]]$compare(
    by_group, pairs[valid], spec$method, spec$paired, spec$method_args
  )
  res <- dplyr::bind_rows(rows)
  res$group1 <- vapply(pairs, `[[`, character(1), 1)
  res$group2 <- vapply(pairs, `[[`, character(1), 2)
  res$axis_group <- axis_group
  res$xmin <- position(res$group1)
  res$xmax <- position(res$group2)
  list(comparisons = res, groups = groups, omnibus = omnibus)
}

# Rows that belong together, for adjusting p values, stacking brackets, and
# letters: the panel, or each group of the discrete axis when color groups
# are compared
test_block_key <- function(table, spec) {
  if (spec$within_colour) table$axis_group else rep("panel", nrow(table))
}

# Multiple testing and significance, adjusted across the panel or within
# each group of the discrete axis. Comparisons that were not computed do not
# count.
test_adjust <- function(out, spec) {
  adjust_block <- if (spec$p.adjust.by == "group") test_block_key(out, spec) else rep("panel", nrow(out))
  out$p.adj <- stats::ave(out$p, adjust_block, FUN = function(p) {
    stats::p.adjust(p, method = spec$p.adjust.method)
  })
  out$p.adjust.method <- spec$p.adjust.method
  out$p.signif <- test_signif(out$p, spec$symnum.args)
  out$p.adj.signif <- test_signif(out$p.adj, spec$symnum.args)
  out
}

# Labels and positions of brackets, stacked above the values in the panel
# (`y`, as shown), per block
test_place_brackets <- function(out, y, spec, step.increase, bracket.nudge.y) {
  out$shown <- out$status == "computed" & !test_hidden(out, spec$hide.ns, spec$symnum.args)
  out$label <- test_format_labels(
    if (spec$signif) out$p.adj.signif else out$p.adj,
    spec$accuracy
  )
  frame <- test_y_frame(y)
  level <- stats::ave(as.numeric(out$shown), test_block_key(out, spec), FUN = cumsum)
  out$y <- ifelse(
    out$shown,
    frame$max + frame$range * (bracket.nudge.y + step.increase * (level - 1)),
    frame$max
  )
  out
}

# Highest value shown in the panel and the range of values, to place
# brackets and labels above the data
test_y_frame <- function(y) {
  y <- y[is.finite(y)]
  y_max <- if (length(y) > 0) max(y) else 0
  y_range <- diff(range(y))
  if (!is.finite(y_range) || y_range == 0) {
    y_range <- max(abs(y_max), 1)
  }
  list(max = y_max, range = y_range)
}

# Compact letters of the groups of each block: groups that share a letter are
# not significantly different (`p.adj` above `alpha`). As for the
# significance symbols, `p.adj` equal to `alpha` is significant. Comparisons that
# could not be computed count as not different. Groups without values get no
# letters. Letters are placed above the highest value shown of each group, or
# of the panel with `align_top`.
test_finish_letters <- function(groups, comparisons, y, spec, nudge) {
  frame <- test_y_frame(y)
  block <- test_block_key(groups, spec)
  different <- comparisons[
    comparisons$status %in% "computed" & comparisons$p.adj <= spec$alpha, ,
    drop = FALSE
  ]
  different_block <- test_block_key(different, spec)
  groups$letters <- NA_character_
  for (b in unique(block)) {
    i <- which(block == b & groups$n > 0)
    d <- different[different_block == b, , drop = FALSE]
    groups$letters[i] <- test_cld(groups$group[i], unname(Map(c, d$group1, d$group2)))
  }
  groups$shown <- !is.na(groups$letters) & is.finite(groups$y_top)
  groups$label <- ifelse(groups$shown, groups$letters, "")
  top <- if (spec$align_top) frame$max else groups$y_top
  groups$y <- top + frame$range * nudge
  groups
}

# Compact letter display with the insert-absorb algorithm (Piepho 2004).
# `different` is a list of pairs of `groups` that are significantly
# different. Returns the letters of each group. Letters are assigned in the
# order of the groups, so the first group gets "a".
test_cld <- function(groups, different) {
  k <- length(groups)
  if (k == 0) return(character())
  cols <- list(rep(TRUE, k))
  for (pair in different) {
    i <- match(pair[1], groups)
    j <- match(pair[2], groups)
    cols <- unlist(lapply(cols, function(col) {
      if (!(col[i] && col[j])) return(list(col))
      a <- col; a[i] <- FALSE
      b <- col; b[j] <- FALSE
      list(a, b)
    }), recursive = FALSE)
    cols <- test_cld_absorb(cols)
  }
  first <- vapply(cols, function(col) which(col)[1], integer(1))
  rest <- vapply(cols, function(col) paste(as.integer(!col), collapse = ""), character(1))
  cols <- cols[order(first, rest)]
  symbols <- c(letters, LETTERS)
  symbols <- c(symbols, paste0(rep(symbols, each = 9), 1:9))
  vapply(seq_len(k), function(g) {
    paste(symbols[which(vapply(cols, `[`, logical(1), g))], collapse = "")
  }, character(1))
}
test_cld_absorb <- function(cols) {
  keep <- rep(TRUE, length(cols))
  for (a in seq_along(cols)) {
    for (b in seq_along(cols)) {
      if (a != b && keep[a] && keep[b] && all(cols[[a]] <= cols[[b]])) {
        if (!identical(cols[[a]], cols[[b]]) || a > b) keep[a] <- FALSE
      }
    }
  }
  cols[keep]
}

# Labels of the omnibus tests, at the top of the panel, in the space added
# by `add_test_omnibus()`. For a panel, at the start of the discrete axis
# (left); for a group of the discrete axis, centered above it.
#
# In horizontal plots, the label of a panel is above the top group. The space
# for it comes from its position beyond the discrete axis, which extends the
# axis by `padding_top`: discrete axes have no padding that could be set
# without replacing other settings of the axis. Labels of groups are to the
# right of them. `test_draw_labels()` moves the labels to the edges.
test_finish_omnibus <- function(omnibus, spec, x_levels, flipped) {
  omnibus$y <- Inf
  omnibus$xmin <- if (spec$within_colour) {
    match(omnibus$axis_group, x_levels)
  } else if (flipped) {
    # discrete axes are expanded by 0.6 on both sides
    n <- length(x_levels)
    rep(n + 0.6 + spec$padding_top * (n + 0.2), nrow(omnibus))
  } else {
    rep(0.5, nrow(omnibus))
  }
  omnibus$xmax <- omnibus$xmin
  omnibus$shown <- omnibus$status == "computed"
  p <- format_p_value(omnibus$p, 0.0001)
  p <- paste("p", ifelse(omnibus$p < 0.0001, p, paste("=", p)))
  # labels centered above a group of the discrete axis take two lines, so
  # that neighboring labels do not overlap
  omnibus$label <- ifelse(
    omnibus$shown,
    paste0(omnibus$name, if (spec$within_colour) "\n" else ", ", p),
    ""
  )
  omnibus
}

# Warnings about comparisons and omnibus tests that were not computed
test_warn_layer <- function(out, spec) {
  is_comparison <- out$row_type %in% "comparison"
  # Without any rows, the computation failed, which ggplot2 already reported
  if (nrow(out) > 0 && !any(is_comparison) && spec$display != "omnibus") {
    test_warn_none(spec)
  }
  test_warn_not_computed(
    out, is_comparison,
    "Statistical comparisons not computed",
    hint = paste(
      "Groups in {.arg ref_group} or {.arg comparisons} must match the labels in the plot.",
      "If you renamed levels after adding the test, use the new names."
    ),
    details = "See {.fn get_stats} for details."
  )
  test_warn_not_computed(
    out, out$row_type %in% "omnibus",
    "Omnibus tests not computed",
    details = "See {.code get_stats(table = \"omnibus\")} for details."
  )
}

# One warning for the rows (`rows`, logical) of `out` that were not
# computed, with up to three reasons. `hint` is added if a row was skipped.
test_warn_not_computed <- function(out, rows, title, details, hint = NULL) {
  not_computed <- rows & out$status != "computed"
  if (!any(not_computed)) {
    return(invisible())
  }
  reasons <- unique(out$notes[not_computed])
  cli::cli_warn(c(
    paste0(title, ": {sum(not_computed)} of {sum(rows)}."),
    "i" = "{utils::head(reasons, 3)}{if (length(reasons) > 3) ' ...'}",
    "i" = if (any(out$status[not_computed] == "skipped")) hint,
    "i" = details
  ))
}

test_warn_none <- function(spec) {
  groups <- if (spec$within_colour) {
    "two color groups within a group of {.field {spec$x_var}}"
  } else {
    "two groups of {.field {spec$x_var}}"
  }
  cli::cli_warn(c(
    "No statistical comparisons possible.",
    "i" = paste("Comparisons need at least", groups, "in the same panel.")
  ))
}

# Pre-computed statistics: positions are given, only stacking and hiding.
# Flipped plots are computed in the orientation of a vertical plot.
StatTidyplotsBracket <- ggplot2::ggproto(
  "StatTidyplotsBracket",
  ggplot2::Stat,
  required_aes = c("xmin|ymin", "xmax|ymax", "y|x", "label"),
  optional_aes = "hidden",
  dropped_aes = "hidden",

  compute_panel = function(
    data,
    scales,
    step.increase = 0,
    bracket.nudge.y = 0,
    flipped_aes = FALSE
  ) {
    data <- ggplot2::flip_data(data, flipped_aes)
    value_scale <- if (flipped_aes) scales$x else scales$y
    y_range <- diff(value_scale$dimension())
    if (!is.finite(y_range) || y_range == 0) {
      y_range <- 1
    }
    shown <- !(data$hidden %in% TRUE)
    data$y[shown] <- data$y[shown] +
      y_range * (bracket.nudge.y + step.increase * (seq_len(sum(shown)) - 1))
    data$shown <- shown
    data$x <- (data$xmin + data$xmax) / 2
    data$flipped_aes <- flipped_aes
    ggplot2::flip_data(data, flipped_aes)
  }
)

# Range of the continuous axis of a panel, in data units
test_value_range <- function(panel_params, flipped_aes) {
  diff(if (flipped_aes) panel_params$x.range else panel_params$y.range)
}

# Gap between a bracket or the data and its label, as a fraction of the range
test_label_gap <- 0.008

# In flipped plots (discrete y axis), brackets are drawn in the orientation
# of a vertical plot and then flipped. Labels are rotated by -90 degrees, like
# the title of a secondary y axis, so `vjust` and the stacking of brackets
# work the same in both orientations.
GeomTidyplotsBracket <- ggplot2::ggproto(
  "GeomTidyplotsBracket",
  ggplot2::Geom,
  required_aes = c("xmin|ymin", "xmax|ymax", "y|x", "label"),
  default_aes = ggplot2::aes(
    colour = ggplot2::from_theme(colour %||% ink),
    linewidth = 0.3,
    linetype = 1,
    alpha = NA,
    size = 7 / ggplot2::.pt,
    family = ggplot2::from_theme(family),
    fontface = 1,
    lineheight = 1.2,
    angle = 0,
    hjust = 0.5,
    vjust = -0.25
  ),

  draw_panel = function(
    data,
    panel_params,
    coord,
    tip.length = 0.02,
    remove.bracket = FALSE,
    flipped_aes = FALSE
  ) {
    data <- data[data$shown %in% TRUE, , drop = FALSE]
    # pre-computed statistics have no `row_type`
    is_text <- if (is.null(data$row_type)) {
      rep(FALSE, nrow(data))
    } else {
      data$row_type %in% c("omnibus", "group")
    }
    omnibus <- test_draw_labels(data[is_text, , drop = FALSE], panel_params, coord, flipped_aes)
    data <- data[!is_text, , drop = FALSE]
    if (nrow(data) == 0) {
      return(omnibus)
    }
    data <- ggplot2::flip_data(data, flipped_aes)
    value_range <- test_value_range(panel_params, flipped_aes)
    text <- data
    text$y <- data$y + test_label_gap * value_range
    if (flipped_aes) {
      text$angle <- text$angle - 90
    }
    text <- ggplot2::flip_data(text, flipped_aes)
    labels <- grid::gList(ggplot2::GeomText$draw_panel(text, panel_params, coord), omnibus)
    if (remove.bracket) {
      return(grid::gTree(children = labels))
    }
    tip <- tip.length * value_range
    segment <- function(x, xend, y, yend) {
      d <- data
      d$x <- x
      d$xend <- xend
      d$y <- y
      d$yend <- yend
      d
    }
    segments <- rbind(
      segment(data$xmin, data$xmax, data$y, data$y),
      segment(data$xmin, data$xmin, data$y, data$y - tip),
      segment(data$xmax, data$xmax, data$y, data$y - tip)
    )
    segments <- ggplot2::flip_data(segments, flipped_aes)
    grid::gTree(children = grid::gList(
      ggplot2::GeomSegment$draw_panel(segments, panel_params, coord),
      labels
    ))
  }
)

# Text without brackets: compact letters above their group, and labels of
# the omnibus tests, which hang from the top of the panel. Labels of a panel
# start at the anchor, labels of a group are centered on it. In horizontal
# plots, all of them stay upright: letters start to the right of the data,
# labels of a panel are at the top left, and labels of a group at the right
# edge.
test_draw_labels <- function(data, panel_params, coord, flipped_aes) {
  if (nrow(data) == 0) {
    return(grid::nullGrob())
  }
  data <- ggplot2::flip_data(data, flipped_aes)
  data$y <- data$y + test_label_gap * test_value_range(panel_params, flipped_aes)
  omnibus <- data$row_type == "omnibus"
  data$hjust <- ifelse(omnibus & is.na(data$axis_group), 0, 0.5)
  # a small gap to the top of the panel
  data$vjust[omnibus] <- 1.3
  if (flipped_aes) {
    of_panel <- omnibus & is.na(data$axis_group)
    of_group <- omnibus & !of_panel
    edges <- panel_params$x.range + c(1, -1) * 0.02 * diff(panel_params$x.range)
    data$x[of_panel] <- Inf
    data$y[of_panel] <- edges[1]
    data$y[of_group] <- edges[2]
    data$hjust[of_group] <- 1
    data$hjust[!omnibus] <- 0
    data$vjust[!of_panel] <- 0.5
  }
  data <- ggplot2::flip_data(data, flipped_aes)
  ggplot2::GeomText$draw_panel(data, panel_params, coord)
}
