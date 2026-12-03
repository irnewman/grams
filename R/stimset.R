
#' Define a GRAMS stimulus design
#'
#' Collects every setting for a stimulus selection in one object and checks
#' it. Solutions and anagrams are each described with the same three
#' settings:
#' \describe{
#'   \item{filter}{Which are eligible: a named list of column ranges,
#'     e.g. \code{list(Zipf = c(3, 6))}. A single value means exactly that
#'     value.}
#'   \item{split}{The conditions: one column, with a named range for each
#'     condition, e.g. \code{list(Length = list(L4 = 4, L5 = 5))}. The names
#'     become the condition labels. \code{NULL} for no conditions.}
#'   \item{match}{What is held equal across conditions within an item: a
#'     named list of tolerances, e.g. \code{list(Zipf = 0.2)}.}
#' }
#' Anagram settings can also differ by solution condition via
#' \code{by_solution_level}. Any element you leave out of a list is treated
#' as not set (no filter, no split, no matching).
#'
#' @param n_items Number of items wanted in the final set.
#' @param solutions List of \code{filter}, \code{split}, \code{match} for
#'   solution words.
#' @param anagrams List of \code{filter}, \code{split}, \code{match} for
#'   anagrams, and optionally \code{by_solution_level}.
#' @param unsolvables \code{NULL} for no unsolvables, or a list with
#'   \code{match} (variables and tolerances that each unsolvable must match
#'   its anagram on) and optionally \code{options} (advanced: n_candidates,
#'   n_swaps, swap_type, swap_strategy, max_attempts).
#'
#' @return A \code{grams_design} object.
#'
#' @examples
#' design <- grams_design()
#' design
#'
#' # 4-letter anagrams can only have 1-2 moves
#' design <- grams_design(
#'   anagrams = list(
#'     filter = list(Moves = c(2, 4)),
#'     split  = list(aMLBF = list(HARD = c(0.5, 2.0), EASY = c(3.0, 4.5))),
#'     by_solution_level = list(L4 = list(filter = list(Moves = c(1, 2))))
#'   )
#' )
#' @export
grams_design <- function(
    n_items = 80,

    solutions = list(
      filter = list(Zipf = c(3, 6), Nwords = 1, Vratio = c(0.2, 0.6)),
      split  = list(Length = list(L4 = 4, L5 = 5, L6 = 6)),
      match  = list(Zipf = 0.2, MLBF = 0.2)
    ),

    anagrams = list(
      filter = list(Moves = c(2, 4)),
      split  = list(aMLBF = list(HARD = c(0.5, 2.0), EASY = c(3.0, 4.5)))
    ),

    unsolvables = list(
      match = list(MLBF = 0.1)
    ))
{
  solutions <- normalise_side(solutions, "solutions",
                              allowed = c("filter", "split", "match"))
  anagrams  <- normalise_side(anagrams, "anagrams",
                              allowed = c("filter", "split", "match",
                                          "by_solution_level"))

  if (!is.null(unsolvables)) {
    unsolvables$options <- utils::modifyList(
      list(n_candidates = 3, n_swaps = 1, swap_type = "either",
           swap_strategy = "phonetic", keep_order = FALSE, reorder_depth = 2),
      if (is.null(unsolvables$options)) list() else unsolvables$options
    )
  }

  design <- structure(
    list(n_items     = n_items,
         solutions   = solutions,
         anagrams    = anagrams,
         unsolvables = unsolvables),
    class = "grams_design"
  )

  validate_design(design)
  design
}


#' Anagram settings for one solution condition
#'
#' Returns the design's anagram settings with any \code{by_solution_level}
#' overrides for that condition applied. Selection functions use this
#' rather than reading the design directly.
#'
#' @param design A \code{grams_design}.
#' @param level A solution condition name (e.g. \code{"L4"}), or \code{NULL}
#'   if solutions are not split.
#' @return A list with \code{filter}, \code{split} and \code{match}.
#' @export
anagram_settings <- function(design, level = NULL)
{
  base <- design$anagrams[c("filter", "split", "match")]
  override <- if (is.null(level)) NULL else design$anagrams$by_solution_level[[level]]
  if (is.null(override)) return(base)

  if (!is.null(override$filter))
    base$filter <- utils::modifyList(
      if (is.null(base$filter)) list() else base$filter, override$filter)

  # split overrides replace the ranges but keep the same variable
  if (!is.null(override$split))
    base$split[[1]] <- utils::modifyList(base$split[[1]], override$split[[1]])

  base
}


#' Names of the conditions on each side of a design
#'
#' @param design A \code{grams_design}.
#' @param side \code{"solutions"} or \code{"anagrams"}.
#' @return Character vector of condition names, or \code{NULL} if that side
#'   is not split.
#' @export
design_levels <- function(design, side = c("solutions", "anagrams"))
{
  side <- match.arg(side)
  split <- design[[side]]$split
  if (is.null(split)) NULL else names(split[[1]])
}


# ---- internal helpers -------------------------------------------------------

# turn single values into c(v, v) ranges, check names
normalise_side <- function(side, label, allowed)
{
  if (is.null(side)) side <- list()

  unknown <- setdiff(names(side), allowed)
  if (length(unknown) > 0)
    stop("Unknown setting(s) in '", label, "': ",
         paste(unknown, collapse = ", "), ". Allowed: ",
         paste(allowed, collapse = ", "), call. = FALSE)

  as_range <- function(x) if (length(x) == 1) c(x, x) else x

  if (!is.null(side$filter))
    side$filter <- lapply(side$filter, as_range)

  if (!is.null(side$split))
    side$split[[1]] <- lapply(side$split[[1]], as_range)

  if (!is.null(side$by_solution_level)) {
    for (lv in names(side$by_solution_level)) {
      o <- side$by_solution_level[[lv]]
      if (!is.null(o$filter)) o$filter <- lapply(o$filter, as_range)
      if (!is.null(o$split))  o$split[[1]] <- lapply(o$split[[1]], as_range)
      side$by_solution_level[[lv]] <- o
    }
  }

  side
}


# stop with a plain message if anything in the design is wrong
validate_design <- function(design)
{
  fail <- function(...) stop(..., call. = FALSE)

  is_range <- function(x) is.numeric(x) && length(x) == 2 && x[1] <= x[2]

  check_filter <- function(filter, where) {
    if (is.null(filter)) return()
    if (!is.list(filter) || is.null(names(filter)))
      fail("'filter' in ", where, " must be a named list, e.g. list(Zipf = c(3, 6)).")
    for (v in names(filter))
      if (!is_range(filter[[v]]))
        fail("Filter '", v, "' in ", where,
             " must be a value or c(min, max) with min <= max.")
  }

  check_split <- function(split, where) {
    if (is.null(split)) return()
    if (!is.list(split) || length(split) != 1 || is.null(names(split)))
      fail("'split' in ", where,
           " must name one column, e.g. list(aMLBF = list(HARD = c(0.5, 2), EASY = c(3, 4.5))).")

    levels <- split[[1]]
    if (!is.list(levels) || length(levels) < 2 || is.null(names(levels)) ||
        any(names(levels) == ""))
      fail("The split in ", where, " needs at least two named conditions.")

    for (lv in names(levels))
      if (!is_range(levels[[lv]]))
        fail("Condition '", lv, "' in ", where,
             " must be a value or c(min, max) with min <= max.")

    # no two conditions may overlap
    ranges <- do.call(rbind, levels)
    ranges <- ranges[order(ranges[, 1]), , drop = FALSE]
    if (nrow(ranges) > 1 && any(ranges[-1, 1] <= ranges[-nrow(ranges), 2]))
      fail("Conditions in the ", where, " split overlap. ",
           "Each condition's range must end before the next one starts.")
  }

  check_match <- function(match, split, where) {
    if (is.null(match)) return()
    if (!is.list(match) || is.null(names(match)))
      fail("'match' in ", where, " must be a named list, e.g. list(Zipf = 0.2).")
    for (v in names(match))
      if (!is.numeric(match[[v]]) || length(match[[v]]) != 1 || match[[v]] <= 0)
        fail("Match tolerance for '", v, "' in ", where,
             " must be a single positive number.")
    if (!is.null(split) && names(split) %in% names(match))
      fail("'", names(split), "' is both split and matched in ", where,
           ". A variable can't be held equal across its own conditions.")
  }

  # items
  if (!is.numeric(design$n_items) || length(design$n_items) != 1 || design$n_items < 1)
    fail("'n_items' must be a single positive number.")

  # solutions
  s <- design$solutions
  check_filter(s$filter, "solutions")
  check_split(s$split, "solutions")
  check_match(s$match, s$split, "solutions")

  if (is.null(s$split) && !is.null(s$match))
    fail("'match' in solutions needs a 'split': matching only applies across conditions. ",
         "Remove 'match', or add a 'split'.")

  # anagrams, for every solution condition
  a <- design$anagrams
  check_filter(a$filter, "anagrams")
  check_split(a$split, "anagrams")
  check_match(a$match, a$split, "anagrams")

  if (is.null(a$split) && !is.null(a$match))
    fail("'match' in anagrams needs a 'split': matching only applies across conditions. ",
         "Remove 'match', or add a 'split'.")

  if (!is.null(a$by_solution_level)) {
    sol_levels <- design_levels(design, "solutions")
    unknown <- setdiff(names(a$by_solution_level), sol_levels)
    if (length(unknown) > 0)
      fail("'by_solution_level' names condition(s) not in the solution split: ",
           paste(unknown, collapse = ", "), ". Solution conditions are: ",
           if (is.null(sol_levels)) "(none)" else paste(sol_levels, collapse = ", "))

    for (lv in names(a$by_solution_level)) {
      o <- a$by_solution_level[[lv]]
      bad <- setdiff(names(o), c("filter", "split"))
      if (length(bad) > 0)
        fail("'by_solution_level' for ", lv, " can only change 'filter' and 'split'.")

      if (!is.null(o$split)) {
        if (is.null(a$split) || !identical(names(o$split), names(a$split)))
          fail("'by_solution_level' for ", lv,
               " must split on the same column as the main anagram split.")
        if (!all(names(o$split[[1]]) %in% names(a$split[[1]])))
          fail("'by_solution_level' for ", lv,
               " can only change the ranges of existing anagram conditions.")
      }

      resolved <- anagram_settings(design, lv)
      check_filter(resolved$filter, paste0("anagrams (", lv, ")"))
      check_split(resolved$split, paste0("anagrams (", lv, ")"))
    }
  }

  # unsolvables
  u <- design$unsolvables
  if (!is.null(u)) {
    if (is.null(u$match))
      fail("'unsolvables' needs a 'match' list, e.g. list(match = list(MLBF = 0.1)), ",
           "or set unsolvables = NULL to skip them.")
    check_match(u$match, NULL, "unsolvables")

    known <- c("n_candidates", "n_swaps", "swap_type", "swap_strategy",
               "keep_order", "reorder_depth")
    bad <- setdiff(names(u$options), known)
    if (length(bad) > 0)
      fail("Unknown unsolvable option(s): ", paste(bad, collapse = ", "),
           ". Allowed: ", paste(known, collapse = ", "))
  }

  invisible(TRUE)
}


#' @export
print.grams_design <- function(x, ...)
{
  show_ranges <- function(l) {
    if (is.null(l) || length(l) == 0) return("none")
    paste(vapply(names(l), function(n) {
      r <- l[[n]]
      paste0(n, " ", if (r[1] == r[2]) r[1] else paste0(r[1], "-", r[2]))
    }, character(1)), collapse = ", ")
  }
  show_split <- function(split) {
    if (is.null(split)) return("none")
    paste0(names(split), ": ", show_ranges(split[[1]]))
  }
  show_match <- function(m) {
    if (is.null(m)) return("none")
    paste(paste0(names(m), " ±", unlist(m)), collapse = ", ")
  }

  cat("GRAMS design:", x$n_items, "items\n\n")

  cat("Solutions\n")
  cat("  filter:", show_ranges(x$solutions$filter), "\n")
  cat("  split: ", show_split(x$solutions$split), "\n")
  cat("  match: ", show_match(x$solutions$match), "\n\n")

  cat("Anagrams\n")
  sol_levels <- design_levels(x, "solutions")
  if (is.null(x$anagrams$by_solution_level) || is.null(sol_levels)) {
    a <- anagram_settings(x)
    cat("  filter:", show_ranges(a$filter), "\n")
    cat("  split: ", show_split(a$split), "\n")
  } else {
    for (lv in sol_levels) {
      a <- anagram_settings(x, lv)
      cat("  [", lv, "] filter: ", show_ranges(a$filter),
          " | split: ", show_split(a$split), "\n", sep = "")
    }
  }
  cat("  match: ", show_match(x$anagrams$match), "\n\n")

  cat("Unsolvables\n")
  if (is.null(x$unsolvables)) cat("  none\n")
  else cat("  match:", show_match(x$unsolvables$match), "\n")

  invisible(x)
}

# internal: which condition each value falls in (NA if none)
assign_level <- function(x, levels)
{
  out <- rep(NA_character_, length(x))
  for (lv in names(levels)) {
    r <- levels[[lv]]
    out[!is.na(x) & x >= r[1] & x <= r[2]] <- lv
  }
  out
}


# internal: keep rows within every range in a filter list
apply_filters <- function(df, filter)
{
  for (v in names(filter)) {
    if (!v %in% names(df))
      stop("Column '", v, "' is not in the database. ",
           "See grams_columns() for available columns.", call. = FALSE)
    r <- filter[[v]]
    df <- df[!is.na(df[[v]]) & df[[v]] >= r[1] & df[[v]] <= r[2], ]
  }
  df
}


# internal: one row per eligible solution word, with the spread of the
# anagram split variable and which anagram conditions it can reach
solution_reach <- function(design, database)
{
  sol <- design$solutions

  # solution filters
  db <- apply_filters(database, sol$filter)

  # solution condition
  if (is.null(sol$split)) {
    db$solution_level <- "all"
  } else {
    sv <- names(sol$split)
    if (!sv %in% names(db))
      stop("Solution split column '", sv, "' is not in the database.", call. = FALSE)
    db$solution_level <- assign_level(db[[sv]], sol$split[[1]])
    db <- db[!is.na(db$solution_level), ]
  }

  # anagram filters and condition, per solution condition
  parts <- lapply(unique(db$solution_level), function(lv) {
    s <- anagram_settings(design, if (lv == "all") NULL else lv)
    d <- apply_filters(db[db$solution_level == lv, ], s$filter)

    if (is.null(s$split)) {
      d$anagram_level <- "all"
    } else {
      av <- names(s$split)
      d$anagram_level <- assign_level(d[[av]], s$split[[1]])
    }
    d
  })

  eligible <- dplyr::bind_rows(parts)

  av <- names(design$anagrams$split)
  levels <- if (is.null(av)) "all" else design_levels(design, "anagrams")

  eligible |>
    dplyr::summarise(
      lowest      = if (is.null(av)) NA_real_ else min(.data[[av]], na.rm = TRUE),
      highest     = if (is.null(av)) NA_real_ else max(.data[[av]], na.rm = TRUE),
      n_eligible  = dplyr::n(),
      reaches_all = all(levels %in% anagram_level),
      .by = c(Word, solution_level)
    )
}


#' Explore whether a design's anagram split is reachable
#'
#' For each solution condition, summarises the range of the anagram split
#' variable across eligible words, and counts how many words have at least
#' one eligible anagram in every anagram condition. Use this to choose
#' ranges before selecting stimuli.
#'
#' @param design A \code{grams_design}.
#' @param database The GRAMS anagram database, from \code{load_grams_database()}.
#' @return A data frame with one row per solution condition.
#' @export
check_design <- function(design, database)
{
  reach <- solution_reach(design, database)

  sol_levels <- design_levels(design, "solutions")
  if (is.null(sol_levels)) sol_levels <- "all"

  out <- reach |>
    dplyr::summarise(
      words          = dplyr::n(),
      lowest_median  = stats::median(lowest),
      lowest_75pct   = stats::quantile(lowest, .75, names = FALSE),
      highest_median = stats::median(highest),
      highest_25pct  = stats::quantile(highest, .25, names = FALSE),
      usable         = sum(reaches_all),
      pct_usable     = round(100 * mean(reaches_all)),
      .by = solution_level
    )

  out[order(match(out$solution_level, sol_levels)), ]
}

#' Find solution words that can support every condition
#'
#' Returns the solution words that pass the design's solution filters and
#' have at least one eligible anagram in every anagram condition. Stage 1
#' selects only from these, so no selected word can fail later for lack of
#' anagrams.
#'
#' @param design A \code{grams_design}.
#' @param database The GRAMS anagram database, from \code{load_grams_database()}.
#' @return A data frame with one row per usable word: \code{Word},
#'   \code{solution_level} and \code{n_eligible} (its number of eligible
#'   anagrams).
#' @export
find_usable_solutions <- function(design, database)
{
  usable <- solution_reach(design, database) |>
    dplyr::filter(reaches_all) |>
    dplyr::select(Word, solution_level, n_eligible)

  # report counts per solution condition
  sol_levels <- design_levels(design, "solutions")
  if (is.null(sol_levels)) sol_levels <- "all"

  counts <- table(factor(usable$solution_level, levels = sol_levels))

  message("Usable solution words per condition:")
  for (lv in sol_levels) {
    message("  ", lv, ": ", counts[[lv]])
  }

  # each item needs one word per condition, so the smallest condition
  # caps the number of items
  if (min(counts) < design$n_items) {
    warning("Fewest usable words in one condition: ", min(counts),
            ", but n_items is ", design$n_items, ". ",
            "Loosen the filters or anagram ranges, or lower n_items.",
            call. = FALSE)
  }

  usable
}

#' Select solution words for a design (Stage 1)
#'
#' Selects matched items of solution words from the usable words, using the
#' design's solution filter, split and matching. Opens the review window
#' unless \code{auto_review = FALSE}.
#'
#' @param design A \code{grams_design}.
#' @param usable Usable words, from \code{find_usable_solutions()}.
#' @param n Number of items to generate. Defaults to twice \code{n_items}
#'   (or 1.5 times if the design has no unsolvables), since items are lost
#'   in later stages. Use \code{"all"} for as many as possible.
#' @param auto_review Open the review window when done (default \code{TRUE}).
#' @param seed Optional random seed.
#' @return The selected solutions, with \code{condition} named by the design's
#'   solution conditions.
#' @export
select_solutions_for <- function(design, usable, n = NULL,
                                 auto_review = TRUE, seed = NULL)
{
  sol <- design$solutions

  # how many items to start with
  if (is.null(n)) {
    n <- ceiling(design$n_items * if (is.null(design$unsolvables)) 1.5 else 2)
  }

  # solution pool: usable words only
  pool <- grams::GRAMS[tolower(grams::GRAMS$Word) %in% usable$Word, ]

  # no solution split: nothing to match, so sample words directly
  if (is.null(sol$split)) {
    if (!is.null(seed)) set.seed(seed)

    pool <- apply_filters(pool, sol$filter)
    n_take <- if (identical(n, "all")) nrow(pool) else min(n, nrow(pool))

    solutions <- pool[sample(nrow(pool), n_take), ]
    solutions$string    <- tolower(solutions$Word)
    solutions$condition <- "all"
    solutions$item_nr   <- seq_len(n_take)

    # no LexOPS parameters, so the review window can't regenerate
    attr(solutions, "selection_params") <- NULL
    if (auto_review) solutions <- review_solutions(solutions)

    attr(solutions, "design") <- design
    return(solutions)
  }

  # split as a LexOPS string, e.g. "4:4 ~ 5:5 ~ 6:6"
  split_by <- NULL
  if (!is.null(sol$split)) {
    levels <- sol$split[[1]]
    split_by <- setNames(
      list(paste(vapply(levels, function(r) paste0(r[1], ":", r[2]), character(1)),
                 collapse = " ~ ")),
      names(sol$split)
    )
  }

  # matching tolerances as c(-t, t)
  control_for <- NULL
  if (!is.null(sol$match)) {
    control_for <- lapply(sol$match, function(t) c(-t, t))
  }

  solutions <- select_solutions(
    data        = pool,
    filter      = sol$filter,
    split_by    = split_by,
    control_for = control_for,
    n           = n,
    auto_review = FALSE,          # review opened below, after the fix
    seed        = seed
  )

  # temporary fix: store the pool itself, so "Regenerate" can find it
  # (remove once select_solutions() stores data instead of its name)
  params <- attr(solutions, "selection_params")
  params$data <- pool
  attr(solutions, "selection_params") <- params

  if (auto_review) {
    solutions <- review_solutions(solutions)
  }

  # rename LexOPS conditions (A1, A2, ...) to the design's names, by position
  if (!is.null(sol$split)) {
    level_names <- names(sol$split[[1]])
    idx <- as.integer(sub("^A", "", solutions$condition))
    solutions$condition <- level_names[idx]
  }

  attr(solutions, "design") <- design
  solutions
}

#' Save a stage's output as both .rds and .csv
#'
#' @param x Data frame to save.
#' @param name File name without extension, e.g. "solutions".
#' @param dir Folder to save into (created if needed).
#' @return The two file paths, invisibly.
#' @export
save_stage <- function(x, name, dir)
{
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)

  rds <- file.path(dir, paste0(name, ".rds"))
  csv <- file.path(dir, paste0(name, ".csv"))

  saveRDS(x, rds)
  utils::write.csv(x, csv, row.names = FALSE)

  message("Saved ", name, " to ", dir)
  invisible(c(rds, csv))
}

#' Build the candidate anagram pool for a design (Stage 2, part 1)
#'
#' Draws candidate anagrams for every solution in each anagram condition,
#' using the design's anagram filter and split (including any per-condition
#' settings). If the design includes unsolvables, also makes them now and
#' keeps only items where every anagram can get one, so every choice in
#' the next step is guaranteed to work.
#'
#' @param design A \code{grams_design}.
#' @param solutions Selected solutions, from \code{select_solutions_for()}.
#' @param database The GRAMS anagram database.
#' @param n_per_cell Candidate anagrams per solution per condition (default 3).
#' @return The candidate pool. If the design has unsolvables, their
#'   candidates are attached as the attribute \code{"unsolvable_pool"}.
#' @export
make_anagram_pool <- function(design, solutions, database, n_per_cell = 3)
{
  sol_levels <- design_levels(design, "solutions")
  ana_levels <- design_levels(design, "anagrams")

  if (!is.null(ana_levels) && length(ana_levels) != 2) {
    stop("Anagram splits currently support exactly two conditions.", call. = FALSE)
  }

  # translate one set of anagram settings into select_anagrams()'s config;
  # the first condition written is "low", the second "high"
  build_config <- function(s) {
    if (is.null(s$split)) {
      bins <- list(.none = list(all = c(-Inf, Inf)))
      split_by <- NULL
    } else {
      r <- s$split[[1]]
      bins <- setNames(list(list(low = r[[1]], high = r[[2]])), names(s$split))
      split_by <- setNames(list(c("low", "high")), names(s$split))
    }
    list(split_by = split_by, filter = s$filter,
         anagram_bins = bins, filter_ranges = s$filter)
  }

  # one call per solution condition, so per-condition settings apply
  groups <- if (is.null(sol_levels)) list(NULL) else as.list(sol_levels)

  parts <- lapply(groups, function(lv) {
    sols <- if (is.null(lv)) solutions else solutions[solutions$condition == lv, ]
    select_anagrams(sols, build_config(anagram_settings(design, lv)),
                    database = database, n_per_cell = n_per_cell)
  })

  pool <- dplyr::bind_rows(parts)
  params <- list(solutions = solutions,
                 config    = build_config(anagram_settings(design)),
                 database  = NULL)
  attr(pool, "selection_params") <- params

  if (is.null(design$unsolvables)) return(pool)

  # ---- unsolvable pre-check -------------------------------------------------
  u <- design$unsolvables
  o <- u$options

  us <- generate_unsolvable_sets(pool, names(u$match), u$match,
                                 n_swaps = o$n_swaps, swap_type = o$swap_type,
                                 swap_strategy = o$swap_strategy,
                                 keep_order = o$keep_order,
                                 reorder_depth = o$reorder_depth)

  # per solution, pick the letter change that works for at least one
  # candidate in every anagram condition, and for the most candidates
  n_cond <- max(1, length(ana_levels))
  best <- us |>
    dplyr::summarise(conds = dplyr::n_distinct(anagram_condition),
                     n_ok  = dplyr::n_distinct(Anagram),
                     score = mean(match_score),
                     .by = c(item_nr, Solution, substitution)) |>
    dplyr::filter(conds == n_cond) |>
    dplyr::arrange(dplyr::desc(n_ok), score) |>
    dplyr::slice(1, .by = c(item_nr, Solution))

  # keep only candidates that work with their solution's chosen change
  keep <- us |>
    dplyr::semi_join(best, by = c("item_nr", "Solution", "substitution")) |>
    dplyr::distinct(item_nr, Solution, Anagram)

  n_start <- length(unique(pool$item_nr))
  pool <- dplyr::semi_join(pool, keep, by = c("item_nr", "Solution", "Anagram"))

  # keep items where every solution x anagram condition still has a candidate
  n_cells <- max(1, length(sol_levels)) * n_cond
  complete_items <- pool |>
    dplyr::distinct(item_nr, Solution, anagram_condition) |>
    dplyr::count(item_nr) |>
    dplyr::filter(n == n_cells) |>
    dplyr::pull(item_nr)

  pool <- pool[pool$item_nr %in% complete_items, ]
  attr(pool, "selection_params") <- params

  n_have <- length(complete_items)
  message("\n", n_have, " of ", n_start,
          " items can have a full set of unsolvables. You need ", design$n_items, ".")
  if (n_have >= design$n_items) {
    message("Enough items. Continue with filter_anagrams().")
  } else {
    message("Not enough items. Raise the tolerance in 'unsolvables' in ",
            "grams_design(), rerun it, then rerun make_anagram_pool(). ",
            "If that doesn't help, select more solutions in Stage 1 (n = ...).")
  }

  pool
}


#' Choose the final anagrams (Stage 2, part 2)
#'
#' Opens the filter window (choose one anagram per solution and condition,
#' keep the best items), then the review window. Conditions are shown as
#' LOW and HIGH in the windows (the first and second condition in the
#' design) and renamed to the design's names at the end.
#'
#' @param pool Candidate pool, from \code{make_anagram_pool()}.
#' @param design A \code{grams_design}.
#' @return The final anagrams.
#' @export
choose_anagrams <- function(pool, design)
{
  message("In the filter window, use 'Apply Sort & Select' to keep ",
          design$n_items, " items.")

  filtered <- filter_anagrams(pool)
  final    <- review_anagrams(filtered)

  # rename LOW/HIGH to the design's condition names
  ana_levels <- design_levels(design, "anagrams")
  if (!is.null(ana_levels)) {
    final$anagram_condition <- c(LOW = ana_levels[1],
                                 HIGH = ana_levels[2])[final$anagram_condition]
  }

  # carry the unsolvable candidates forward for Stage 3
  attr(final, "unsolvable_pool") <- attr(pool, "unsolvable_pool")
  attr(final, "design") <- design

  n_final <- length(unique(final$item_nr))
  message("Final items: ", n_final, " (planned: ", design$n_items, ")")
  if (n_final > design$n_items) {
    message("More items than planned. Rerun choose_anagrams() and use ",
            "'Apply Sort & Select' to keep ", design$n_items, ", ",
            "or keep them all.")
  }

  final
}


#' Finish the chosen anagrams (Stage 2)
#'
#' Renames LOW/HIGH to the design's condition names, carries the unsolvable
#' candidates forward for Stage 3, and reports the number of items.
#'
#' @param anagrams Reviewed anagrams, from \code{review_anagrams()}.
#' @param pool The candidate pool, from \code{make_anagram_pool()}.
#' @param design A \code{grams_design}.
#' @return The final anagrams.
#' @export
finish_anagrams <- function(anagrams, pool, design)
{
  ana_levels <- design_levels(design, "anagrams")
  if (!is.null(ana_levels)) {
    anagrams$anagram_condition <- c(LOW = ana_levels[1],
                                    HIGH = ana_levels[2])[anagrams$anagram_condition]
  }

  attr(anagrams, "unsolvable_pool") <- attr(pool, "unsolvable_pool")
  attr(anagrams, "design") <- design

  n_final <- length(unique(anagrams$item_nr))
  message("Final items: ", n_final, " (planned: ", design$n_items, ")")
  if (n_final > design$n_items) {
    message("More items than planned. Rerun the filter step and use ",
            "'Apply Sort & Select' to keep ", design$n_items, " items, ",
            "or keep them all.")
  }

  anagrams
}

#' Prepare unsolvables for the chosen anagrams (Stage 3)
#'
#' Takes the unsolvable candidates made in Stage 2 and keeps those that
#' belong to the anagrams you chose, ready for the filter window.
#'
#' @param anagrams Final anagrams, from \code{finish_anagrams()}.
#' @return Unsolvable candidates for those anagrams.
#' @export
prepare_unsolvables <- function(anagrams)
{
  design <- attr(anagrams, "design")
  if (is.null(design$unsolvables))
    stop("This design has no unsolvables (unsolvables = NULL in grams_design()). ",
         "Skip Stage 3.", call. = FALSE)

  u <- design$unsolvables
  o <- u$options

  us <- generate_unsolvable_sets(anagrams, names(u$match), u$match,
                                 n_swaps = o$n_swaps, swap_type = o$swap_type,
                                 swap_strategy = o$swap_strategy,
                                 keep_order = o$keep_order,
                                 reorder_depth = o$reorder_depth)

  # a change is offered only if it works for every anagram of its solution
  n_anagrams <- dplyr::count(dplyr::distinct(anagrams, item_nr, Solution, Anagram),
                             item_nr, Solution, name = "n_needed")
  valid <- us |>
    dplyr::summarise(n = dplyr::n_distinct(Anagram), score = sum(match_score),
                     .by = c(item_nr, Solution, substitution)) |>
    dplyr::left_join(n_anagrams, by = c("item_nr", "Solution")) |>
    dplyr::filter(n == n_needed) |>
    dplyr::arrange(score) |>
    dplyr::mutate(sub_rank = dplyr::row_number(), .by = c(item_nr, Solution)) |>
    dplyr::filter(sub_rank <= o$n_candidates)

  out <- us |>
    dplyr::inner_join(dplyr::select(valid, item_nr, Solution, substitution, sub_rank),
                      by = c("item_nr", "Solution", "substitution")) |>
    dplyr::arrange(item_nr, Solution, anagram_condition, sub_rank)

  attr(out, "generation_params") <- list(match_metrics = names(u$match),
                                         tolerance = u$match,
                                         n_swaps = o$n_swaps,
                                         swap_type = o$swap_type,
                                         swap_strategy = o$swap_strategy)
  attr(out, "anagram_source") <- anagrams
  out
}

# internal: metrics that can be recomputed from a letter string
metric_functions <- function()
{
  list(SBF = sbf, MLBF = mlbf, SLF = slf, STF = stf, MLLF = mllf, MLTF = mltf,
       OLD20 = old20, ED1 = ed1, Articulability = articulability,
       GTzero = gtzero)   # use the actual function name
}


# internal: metrics the design uses, without a/u prefixes, that can be
# recomputed; falls back to MLBF
design_metrics <- function(design)
{
  vars <- c(names(design$solutions$split), names(design$solutions$match),
            names(design$anagrams$split),  names(design$anagrams$match),
            names(design$unsolvables$match))
  m <- unique(sub("^[au](?=[A-Z])", "", vars, perl = TRUE))
  m <- intersect(m, names(metric_functions()))
  if (length(m) == 0) "MLBF" else m
}


#' Independently verify the final stimuli
#'
#' Recomputes metrics directly from each solution, anagram and unsolvable
#' string and compares them with the values stored during selection. Also
#' checks that each anagram uses exactly its solution's letters and has
#' only that one solution, and that each unsolvable has no solution.
#'
#' @param anagrams Final anagrams, from \code{finish_anagrams()}.
#' @param unsolvables Final unsolvables (optional).
#' @param metrics Metrics to recompute (without a/u prefix), e.g.
#'   \code{c("MLBF", "OLD20")}. Defaults to those used in the design that
#'   can be recomputed, or MLBF.
#' @return One row per anagram, with stored and recomputed values and an
#'   \code{ok} column. Stored values that don't exist are left empty and
#'   are not counted as mismatches.
#' @export
verify_stimuli <- function(anagrams, unsolvables = NULL, metrics = NULL)
{
  design <- attr(anagrams, "design")
  if (is.null(metrics)) metrics <- design_metrics(design)

  fns <- metric_functions()
  unknown <- setdiff(metrics, names(fns))
  if (length(unknown) > 0)
    stop("Can't recompute: ", paste(unknown, collapse = ", "), ". Available: ",
         paste(names(fns), collapse = ", "), call. = FALSE)

  # helpers
  compute <- function(x, f) vapply(x, f, numeric(1), USE.NAMES = FALSE)

  n_sol <- function(x) vapply(x, function(s) {
    length(solve_anagram(s, sig_index = grams::sig_index, include_self = TRUE))
  }, integer(1), USE.NAMES = FALSE)

  sorted <- function(x) vapply(strsplit(tolower(x), ""), function(l)
    paste(sort(l), collapse = ""), character(1))

  # a missing stored value never counts as a mismatch
  same <- function(stored, recomputed) is.na(stored) | abs(stored - recomputed) < 1e-6

  # a column of NAs when the column doesn't exist
  col_or_na <- function(df, col) {
    if (col %in% names(df)) df[[col]] else rep(NA_real_, nrow(df))
  }

  v <- data.frame(
    item_nr            = anagrams$item_nr,
    solution_condition = anagrams$condition,
    Solution           = anagrams$Solution,
    anagram_condition  = anagrams$anagram_condition,
    Anagram            = anagrams$Anagram
  )
  ok <- rep(TRUE, nrow(v))

  # solutions and anagrams
  for (m in metrics) {
    f <- fns[[m]]

    s_stored <- col_or_na(anagrams, m)
    a_stored <- col_or_na(anagrams, paste0("a", m))
    s_recomputed <- compute(v$Solution, f)
    a_recomputed <- compute(v$Anagram, f)

    v[[paste0("s", m, "_stored")]]     <- s_stored
    v[[paste0("s", m, "_recomputed")]] <- s_recomputed
    v[[paste0("a", m, "_stored")]]     <- a_stored
    v[[paste0("a", m, "_recomputed")]] <- a_recomputed

    ok <- ok & same(s_stored, s_recomputed) & same(a_stored, a_recomputed)
  }

  v$same_letters        <- sorted(v$Anagram) == sorted(v$Solution)
  v$anagram_n_solutions <- n_sol(v$Anagram)
  ok <- ok & v$same_letters & v$anagram_n_solutions == 1

  # unsolvables
  if (!is.null(unsolvables)) {
    keep <- intersect(c("item_nr", "Solution", "Anagram", "Unsolvable",
                        paste0("u", metrics)), names(unsolvables))
    v <- dplyr::left_join(v, unsolvables[, keep],
                          by = c("item_nr", "Solution", "Anagram"))

    for (m in metrics) {
      u_col <- paste0("u", m)
      stored <- col_or_na(v, u_col)
      v[[u_col]] <- NULL
      recomputed <- compute(v$Unsolvable, fns[[m]])

      v[[paste0("u", m, "_stored")]]     <- stored
      v[[paste0("u", m, "_recomputed")]] <- recomputed

      ok <- ok & same(stored, recomputed)
    }

    v$unsolvable_n_solutions <- n_sol(v$Unsolvable)
    ok <- ok & !is.na(v$Unsolvable) & v$unsolvable_n_solutions == 0
  }

  v$ok <- ok

  n_bad <- sum(!v$ok)
  message("Verified ", nrow(v), " anagrams on ", paste(metrics, collapse = ", "),
          ": ", if (n_bad == 0) "all ok." else paste(n_bad, "with problems (ok = FALSE)."))

  v
}


#' Save the final stimuli and their verification
#'
#' Writes two files: \code{stimuli.csv}, the final stimulus list (one row
#' per anagram), and \code{verification.csv}, the output of
#' \code{verify_stimuli()}.
#'
#' @param anagrams Final anagrams, from \code{finish_anagrams()}.
#' @param unsolvables Final unsolvables (optional).
#' @param dir Folder to save into.
#' @param metrics Metrics to verify; see \code{verify_stimuli()}.
#' @return A list with \code{stimuli} and \code{verification}, invisibly.
#' @export
save_stimuli <- function(anagrams, unsolvables = NULL, dir, metrics = NULL)
{
  design <- attr(anagrams, "design")

  # stimulus list: ids, strings, and the variables the design used
  design_vars <- c(names(design$solutions$split), names(design$solutions$match),
                   names(design$anagrams$split),  names(design$anagrams$match))

  stimuli <- data.frame(
    item_nr            = anagrams$item_nr,
    solution_condition = anagrams$condition,
    Solution           = anagrams$Solution,
    anagram_condition  = anagrams$anagram_condition,
    Anagram            = anagrams$Anagram
  )
  for (col in intersect(design_vars, names(anagrams))) stimuli[[col]] <- anagrams[[col]]

  if (!is.null(unsolvables)) {
    u_cols <- intersect(c("Unsolvable", paste0("u", names(design$unsolvables$match))),
                        names(unsolvables))
    stimuli <- dplyr::left_join(
      stimuli,
      unsolvables[, c("item_nr", "Solution", "Anagram", u_cols)],
      by = c("item_nr", "Solution", "Anagram")
    )
  }

  stimuli <- stimuli[order(stimuli$item_nr, stimuli$solution_condition,
                           stimuli$anagram_condition), ]

  verification <- verify_stimuli(anagrams, unsolvables, metrics)

  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  utils::write.csv(stimuli,      file.path(dir, "stimuli.csv"),      row.names = FALSE)
  utils::write.csv(verification, file.path(dir, "verification.csv"), row.names = FALSE)

  message("Saved stimuli.csv (", nrow(stimuli), " rows) and verification.csv to ", dir)
  invisible(list(stimuli = stimuli, verification = verification))
}

# internal: phonetically similar consonant replacements
.consonant_subs_phonetic <- list(
  p = c("b", "f"), b = c("p", "v"), t = c("d", "s"), d = c("t", "z"),
  k = c("g", "c"), g = c("k"),      f = c("v", "p"), v = c("f", "b"),
  s = c("z", "c"), z = c("s"),      m = c("n"),      n = c("m"),
  l = c("r"),      r = c("l"),      w = c("v"),      h = c("k"),
  c = c("k", "s"), j = c("g"),      q = c("k"),      x = c("z")
)


# internal: every letter change to a solution's letter set that leaves no
# dictionary word; returns one row per change, with from/to letters
unsolvable_substitutions <- function(solution, n_swaps, swap_type,
                                     swap_strategy, sig_index)
{
  vowels <- c("a", "e", "i", "o", "u", "y")
  consonants <- setdiff(letters, vowels)
  ltrs <- strsplit(tolower(solution), "")[[1]]
  is_v <- ltrs %in% vowels

  # which letters may change together
  pos_sets <- utils::combn(seq_along(ltrs), n_swaps, simplify = FALSE)
  pos_sets <- Filter(function(p) switch(swap_type,
                                        vowels_only     = all(is_v[p]),
                                        consonants_only = all(!is_v[p]),
                                        both            = any(is_v[p]) && any(!is_v[p]),
                                        either          = TRUE), pos_sets)

  # replacement options for one letter
  options_for <- function(l) {
    if (l %in% vowels) return(setdiff(vowels, l))
    if (swap_strategy == "phonetic" && l %in% names(.consonant_subs_phonetic))
      return(.consonant_subs_phonetic[[l]])
    setdiff(consonants, l)
  }

  n_unique <- length(unique(ltrs))
  out <- list()

  for (p in pos_sets) {
    grid <- expand.grid(lapply(ltrs[p], options_for), stringsAsFactors = FALSE)
    for (g in seq_len(nrow(grid))) {
      new <- ltrs
      new[p] <- unlist(grid[g, ])

      # same number of distinct letters, and no word in any order
      if (length(unique(new)) != n_unique) next
      if (length(solve_anagram(paste(new, collapse = ""), sig_index = sig_index,
                               include_self = TRUE)) > 0) next

      from <- ltrs[p]
      to   <- unlist(grid[g, ])
      out[[length(out) + 1]] <- data.frame(
        from  = paste(from, collapse = ","),
        to    = paste(to, collapse = ","),
        label = paste(paste0(from, "\u2192", to), collapse = ", ")
      )
    }
  }

  if (length(out) == 0) return(NULL)
  unique(dplyr::bind_rows(out))
}


# internal: apply a letter change to one anagram, keeping its letter order
apply_substitution <- function(anagram, from, to)
{
  chars <- strsplit(anagram, "")[[1]]
  from  <- strsplit(from, ",")[[1]]
  to    <- strsplit(to, ",")[[1]]
  done  <- rep(FALSE, length(chars))

  for (i in seq_along(from)) {
    idx <- which(chars == from[i] & !done)[1]
    chars[idx] <- to[i]
    done[idx]  <- TRUE
  }
  paste(chars, collapse = "")
}


#' Make unsolvable anagrams by changing each solution's letter set
#'
#' For each solution, finds every change of \code{n_swaps} letters that
#' leaves a letter set forming no dictionary word, and applies the same
#' change to each of that solution's anagrams, so all of a solution's
#' unsolvables share one letter set. With \code{keep_order = TRUE}, each
#' unsolvable keeps its anagram's letter order exactly. With
#' \code{keep_order = FALSE}, the in-place version is used if it matches
#' within \code{tolerance}; otherwise the nearest rearrangement that does
#' (up to \code{reorder_depth} swaps of two letters).
#'
#' @param anagrams Anagrams, with item_nr, Solution, condition,
#'   anagram_condition and Anagram columns.
#' @param match_metrics Metrics to match, without prefix, e.g. "MLBF".
#' @param tolerance Named list of tolerances, e.g. list(MLBF = 0.1).
#' @param n_swaps Number of letters changed.
#' @param swap_type "either", "vowels_only", "consonants_only" or "both".
#' @param swap_strategy "phonetic", "random" or "weighted".
#' @param keep_order Keep each anagram's letter order exactly (TRUE), or
#'   allow the nearest rearrangement that matches (FALSE).
#' @param reorder_depth Maximum number of two-letter swaps when
#'   \code{keep_order = FALSE}.
#' @param sig_index Signature index; defaults to grams::sig_index.
#' @return One row per anagram and workable letter change, with the
#'   unsolvable (\code{candidate}), the change (\code{substitution}),
#'   letters out of place relative to the anagram (\code{n_changed}),
#'   metric values and differences, and \code{match_score}.
#' @export
generate_unsolvable_sets <- function(anagrams, match_metrics = "MLBF",
                                     tolerance = list(MLBF = 0.1),
                                     n_swaps = 1, swap_type = "either",
                                     swap_strategy = "phonetic",
                                     keep_order = FALSE, reorder_depth = 2,
                                     sig_index = NULL)
{
  if (is.null(sig_index)) sig_index <- grams::sig_index
  if (swap_strategy == "weighted") swap_strategy <- "random"   # all options

  fns <- metric_functions()[match_metrics]
  if (any(vapply(fns, is.null, logical(1))))
    stop("No function to compute: ",
         paste(setdiff(match_metrics, names(metric_functions())), collapse = ", "),
         call. = FALSE)

  a <- dplyr::distinct(anagrams, item_nr, Solution, condition,
                       anagram_condition, Anagram)
  sols <- unique(a$Solution)
  message("Finding letter changes for ", length(sols), " solutions...")

  # letter changes depend only on the solution, so compute once per word
  subs_cache <- lapply(sols, unsolvable_substitutions, n_swaps = n_swaps,
                       swap_type = swap_type, swap_strategy = swap_strategy,
                       sig_index = sig_index)
  names(subs_cache) <- sols

  # metric values of a vector of strings: one row per string, one column per metric
  metric_values <- function(x) {
    vals <- vapply(match_metrics, function(m)
      vapply(x, fns[[m]], numeric(1), USE.NAMES = FALSE),
      numeric(length(x)))
    matrix(vals, nrow = length(x), dimnames = list(NULL, match_metrics))
  }

  rows <- lapply(seq_len(nrow(a)), function(i) {
    subs <- subs_cache[[a$Solution[i]]]
    if (is.null(subs)) return(NULL)

    anagram  <- a$Anagram[i]
    a_chars  <- strsplit(anagram, "")[[1]]
    a_vals   <- metric_values(anagram)[1, ]

    picked <- lapply(seq_len(nrow(subs)), function(k) {
      base  <- apply_substitution(anagram, subs$from[k], subs$to[k])
      cands <- if (keep_order) base else nearby_orderings(base, reorder_depth)

      vals  <- matrix(metric_values(cands), nrow = length(cands))
      diffs <- sweep(vals, 2, a_vals)
      ok    <- apply(abs(diffs), 1, function(d) all(d <= unlist(tolerance[match_metrics])))
      if (!any(ok)) return(NULL)

      # nearest order first (fewest letters out of place), then closest match
      moved <- vapply(cands, function(cc) sum(strsplit(cc, "")[[1]] != a_chars),
                      numeric(1), USE.NAMES = FALSE)
      score <- rowSums(abs(diffs))
      best  <- which(ok)[order(moved[ok], score[ok])[1]]

      data.frame(candidate = cands[best], substitution = subs$label[k],
                 n_changed = moved[best], match_score = score[best],
                 t(setNames(vals[best, ], match_metrics)),
                 check.names = FALSE)
    })

    picked <- dplyr::bind_rows(picked)
    if (nrow(picked) == 0) return(NULL)

    out <- data.frame(item_nr           = unname(a$item_nr[i]),
                      Solution          = unname(a$Solution[i]),
                      condition         = unname(a$condition[i]),
                      anagram_condition = unname(a$anagram_condition[i]),
                      Anagram           = unname(anagram),
                      candidate         = picked$candidate,
                      substitution      = picked$substitution,
                      n_swaps           = n_swaps,
                      n_changed         = picked$n_changed,
                      changes           = picked$substitution)

    for (m in match_metrics) {
      out[[paste0("Anagram_", m)]]    <- unname(a_vals[m])
      out[[paste0("Unsolvable_", m)]] <- picked[[m]]
      out[[paste0(m, "_diff")]]       <- picked[[m]] - unname(a_vals[m])
    }
    out$match_score <- picked$match_score
    out
  })

  dplyr::bind_rows(rows)
}


# internal: orderings of a string reachable by up to `depth` swaps of two
# letters, returned nearest first (fewest letters out of place)
nearby_orderings <- function(s, depth = 2)
{
  chars <- strsplit(s, "")[[1]]
  pairs <- utils::combn(length(chars), 2, simplify = FALSE)

  out <- s
  frontier <- s
  for (d in seq_len(depth)) {
    nxt <- character(0)
    for (f in frontier) {
      fc <- strsplit(f, "")[[1]]
      for (p in pairs) {
        x <- fc
        x[p] <- x[rev(p)]
        xs <- paste(x, collapse = "")
        if (!xs %in% out && !xs %in% nxt) nxt <- c(nxt, xs)
      }
    }
    out <- c(out, nxt)
    frontier <- nxt
  }

  moved <- vapply(out, function(o) sum(strsplit(o, "")[[1]] != chars), numeric(1))
  out[order(moved)]
}
