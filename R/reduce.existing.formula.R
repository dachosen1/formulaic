#' Reduce Existing Formula
#'
#' The reduce.existing.formula function was designed to perform quality checks and automatic removal of impractical variables can also be accessed when an existing formula has been previously constructed. The formula is parsed with R's own parser, so transformations such as log(x) or I(x^2) are kept intact. Supported terms are main effects, `.`, transformations, interactions (`x * z`, `x:z`, `x %in% z`, `x/z`), powers of a sum (`(x + z)^2`), removal of a main effect (`. - x`) and the intercept (`+ 0`, `- 1`).
#'
#' @param  the.initial.formula is an object of class "formula" or "character" that states the inputs and output in the form y ~ x1 + x2. One-sided formulas (e.g. ~ x1 + x2 or "~ x1 + x2") are also accepted, in which case the outcome is treated as NULL.
#' @param  dat A data.frame or data.table, or an object coercible to one (matrix, list or environment), containing the variables in the model.
#' @param  max.input.categories The maximum number of distinct categories a character or factor input may have; inputs with more categories are excluded. The default is 20.
#' @param  max.outcome.categories.to.search A numeric value. The create.formula function includes a feature that identifies input variables exhibiting a lack of contrast. When reduce = TRUE, these variables are automatically excluded from the resulting formula. This search may be expanded to subsets of the outcome when the number of unique measured values of the outcome is no greater than max.outcome.categories.to.search. In this case, each subset of the outcome will be separately examined, and any inputs that exhibit a lack of contrast within at least one subset will be excluded.
#' @param  force.main.effects This is a logical value.  When TRUE, the intent is that any term included as an interaction (of multiple variables) must also be listed individually as a main effect.
#' @param  order.as One of 'as.specified' (default), 'increasing', 'decreasing' or 'column.order'; see create.formula.
#' @param  include.backtick Either 'as.needed' (the default; add backticks only to non-syntactic names) or 'all'.
#' @param  format.as The data type of the output.  If not set as "formula", then a character vector will be returned.
#' @param  envir The environment attached to the returned formula. The global environment is the default.
#'
#' @import data.table
#'
#' @export
#' @examples
#' data('snack.dat')
#' the.initial.formula <- 'Income ~ .'
#'
#' reduce.existing.formula(the.initial.formula = the.initial.formula,dat = snack.dat,
#'   max.input.categories = 30)$formula
#'
#' # Drop a variable from "."
#' reduce.existing.formula(Income ~ . - Age, dat = snack.dat)$formula
#'
#' @export
reduce.existing.formula <-
  function(the.initial.formula,
           dat,
           max.input.categories = 20,
           max.outcome.categories.to.search = 4,
           force.main.effects = TRUE,
           order.as = "as.specified",
           include.backtick = "as.needed",
           format.as = "formula", envir = .GlobalEnv) {

    status.formula.object <- methods::is(object = the.initial.formula, class2 = "formula")
    status.character.object <- base::is.character(the.initial.formula)
    if(!status.formula.object & !status.character.object){
      stop("the.initial.formula must be a formula or character object.")
    }

    if (status.character.object) {
      if (length(the.initial.formula) != 1L || is.na(the.initial.formula)) {
        stop("the.initial.formula must be a single formula or character string.")
      }
      the.call <- tryCatch(
        expr = str2lang(the.initial.formula),
        error = function(e) stop("the.initial.formula could not be parsed: ", conditionMessage(e), call. = FALSE)
      )
    } else {
      the.call <- the.initial.formula
    }

    if (!is.call(the.call) || !identical(the.call[[1L]], as.name("~"))) {
      stop("the.initial.formula must contain a '~'.")
    }

    if (missing(dat) || is.null(dat)) {
      stop("dat must be supplied.")
    }
    if (is.matrix(dat) || (is.list(dat) && !is.data.frame(dat))) {
      dat <- as.data.frame(dat)
    } else if (is.environment(dat)) {
      dat <- as.data.frame(as.list(dat))
    } else if (!is.data.frame(dat)) {
      stop("dat must be a data.frame, data.table, matrix, list or environment.")
    }

    has.tilde <- function(x) is.call(x) && identical(x[[1L]], as.name("~"))
    if (length(the.call) == 3L && (has.tilde(the.call[[2L]]) || has.tilde(the.call[[3L]]))) {
      stop("the.initial.formula may contain only one '~'.")
    }

    if (length(the.call) == 2L) {
      outcome.name <- NULL
      rhs <- the.call[[2L]]
    } else {
      outcome.name <- term_label(the.call[[2L]])
      rhs <- the.call[[3L]]
    }

    parsed <- parse_formula_rhs(rhs)
    input.names <- parsed$input.names
    interactions <- parsed$interactions

    res <- create.formula(
      outcome.name = outcome.name,
      input.names = input.names,
      input.patterns = NULL,
      dat = dat,
      interactions = interactions,
      force.main.effects = force.main.effects,
      reduce = TRUE,
      max.input.categories = max.input.categories,
      max.outcome.categories.to.search = max.outcome.categories.to.search,
      order.as = order.as,
      include.backtick = include.backtick,
      format.as = format.as,
      include.intercept = parsed$include.intercept,
      variables.to.exclude = parsed$removed,
      colon.interactions = parsed$colon.interactions
    )

    if (methods::is(object = res$formula, class2 = "formula")) {
      environment(res$formula) <- envir
    }

    return(res)
  }

# Deparse a single term of a formula to the text used by create.formula().
term_label <- function(term) {
  if (is.name(term)) {
    return(as.character(term))
  }
  paste(deparse(term, width.cutoff = 500L), collapse = " ")
}

# Split the right-hand side of a formula into main effects, interactions and
# the intercept using R's own parser, so that terms such as I(a + b), log(x)
# or sqrt(a * b) are kept intact.
#
# Supported: main effects, transformations, crossed interactions (a * b),
# colon interactions (a:b, a %in% b), nesting (a/b), powers of a sum
# ((a + b + c)^2), removal of a main effect (- a) and the intercept (+ 0 / - 1).
parse_formula_rhs <- function(rhs) {
  inputs <- list()
  interactions <- list()
  colon.interactions <- list()
  removed <- list()
  include.intercept <- TRUE

  unsupported <- function(term) {
    stop(
      "Unsupported term in formula: ", term_label(term),
      ". reduce.existing.formula supports main effects, transformations such as log(x) or I(x^2), ",
      "interactions (x * z, x:z, x %in% z, x/z), powers of a sum ((x + z)^2), removal of a main effect (- x) and the intercept (+ 0 / - 1).",
      call. = FALSE
    )
  }

  is.op <- function(term, op) {
    is.call(term) && identical(term[[1L]], as.name(op))
  }

  is.structural <- function(term) {
    any(vapply(c("*", ":", "(", "^", "+", "-", "%in%", "/"), function(op) is.op(term, op), logical(1L))) ||
      is.numeric(term)
  }

  # Flatten a chain of a binary operator into its factors; factors may not
  # themselves be structural operators.
  flatten <- function(term, ops) {
    if (any(vapply(ops, function(op) is.op(term, op), logical(1L))) && length(term) == 3L) {
      return(c(flatten(term[[2L]], ops), flatten(term[[3L]], ops)))
    }
    if (is.structural(term)) {
      unsupported(term)
    }
    list(term)
  }

  labels <- function(factors) vapply(factors, term_label, character(1L))

  # (a + b + c)^n: every main effect plus all interactions up to order n.
  expand.power <- function(term) {
    base <- term[[2L]]
    n <- term[[3L]]
    if (!is.op(base, "(") || !is.numeric(n) || length(n) != 1L || n < 1 || n != round(n)) {
      unsupported(term)
    }
    pieces <- local({
      collect <- function(t) {
        if (is.op(t, "+") && length(t) == 3L) {
          c(collect(t[[2L]]), collect(t[[3L]]))
        } else if (is.structural(t)) {
          unsupported(term)
        } else {
          list(t)
        }
      }
      collect(base[[2L]])
    })
    lab <- labels(pieces)
    for (l in lab) {
      inputs[[length(inputs) + 1L]] <<- l
    }
    if (n >= 2 && length(lab) >= 2L) {
      for (k in 2:min(n, length(lab))) {
        combos <- utils::combn(lab, k, simplify = FALSE)
        colon.interactions <<- c(colon.interactions, combos)
      }
    }
  }

  walk <- function(term, sign = 1) {
    if (is.op(term, "+") && length(term) == 3L) {
      walk(term[[2L]], sign)
      walk(term[[3L]], sign)
    } else if (is.op(term, "+") && length(term) == 2L) {
      walk(term[[2L]], sign)
    } else if (is.op(term, "-") && length(term) == 3L) {
      walk(term[[2L]], sign)
      walk(term[[3L]], -sign)
    } else if (is.op(term, "-") && length(term) == 2L) {
      walk(term[[2L]], -sign)
    } else if (is.numeric(term) && length(term) == 1L && term %in% c(0, 1)) {
      # + 0 or - 1 removes the intercept; + 1 or - 0 keeps it.
      if ((term == 0 && sign > 0) || (term == 1 && sign < 0)) {
        include.intercept <<- FALSE
      }
    } else if (sign < 0) {
      # Removing a main effect, e.g. y ~ . - x
      if (is.structural(term)) {
        unsupported(term)
      }
      removed[[length(removed) + 1L]] <<- term_label(term)
    } else if (is.op(term, "/")) {
      # a/b/c is a + a:b + a:b:c
      lab <- labels(flatten(term, "/"))
      inputs[[length(inputs) + 1L]] <<- lab[1L]
      for (k in 2:length(lab)) {
        colon.interactions[[length(colon.interactions) + 1L]] <<- lab[seq_len(k)]
      }
    } else if (is.op(term, "*")) {
      interactions[[length(interactions) + 1L]] <<- labels(flatten(term, "*"))
    } else if (is.op(term, ":") || is.op(term, "%in%")) {
      colon.interactions[[length(colon.interactions) + 1L]] <<- labels(flatten(term, c(":", "%in%")))
    } else if (is.op(term, "^")) {
      expand.power(term)
    } else if (is.structural(term)) {
      unsupported(term)
    } else {
      inputs[[length(inputs) + 1L]] <<- term_label(term)
    }
    invisible(NULL)
  }

  walk(rhs)

  removed <- unique(unlist(removed))
  in.interaction <- intersect(removed, unlist(c(interactions, colon.interactions)))
  if (length(in.interaction) > 0L) {
    stop(
      "Cannot remove '", in.interaction[1L], "' because it is also part of an interaction; ",
      "remove the interaction term instead.",
      call. = FALSE
    )
  }

  nul <- function(x) if (length(x) > 0L) x else NULL
  list(
    input.names = if (length(inputs) > 0L) unique(unlist(inputs)) else NULL,
    interactions = nul(interactions),
    colon.interactions = nul(colon.interactions),
    removed = nul(removed),
    include.intercept = include.intercept
  )
}
