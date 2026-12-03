#' Reduce Existing Formula
#'
#' The reduce.existing.formula function was designed to perform quality checks and automatic removal of impractical variables can also be accessed when an existing formula has been previously constructed. This method uses natural language processing techniques to deconstruct the components of a formula.
#'
#' @param  the.initial.formula is an object of class "formula" or "character" that states the inputs and output in the form y ~ x1 + x2. One-sided formulas (e.g. ~ x1 + x2 or "~ x1 + x2") are also accepted, in which case the outcome is treated as NULL.
#' @param  dat Data frame, list or environment (or object coercible by as.data.frame to a data frame) containing the variables in the model.
#' @param  max.input.categories Limits the maximum number of variables that will be employed in the formula.As default it is set at 20, but users can still change at his/her convenience.
#' @param  max.outcome.categories.to.search A numeric value. The create.formula function includes a feature that identifies input variables exhibiting a lack of contrast. When reduce = TRUE, these variables are automatically excluded from the resulting formula. This search may be expanded to subsets of the outcome when the number of unique measured values of the outcome is no greater than max.outcome.categories.to.search. In this case, each subset of the outcome will be separately examined, and any inputs that exhibit a lack of contrast within at least one subset will be excluded.
#' @param  force.main.effects This is a logical value.  When TRUE, the intent is that any term included as an interaction (of multiple variables) must also be listed individually as a main effect.
#' @param  order.as  rearranges its first argument into ascending or descending order.
#' @param  include.backtick Add backticks to make a appropriate variable
#' @param  format.as The data type of the output.  If not set as "formula", then a character vector will be returned.
#' @param  envir The path to search. Global environment is default value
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
      include.intercept = parsed$include.intercept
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
parse_formula_rhs <- function(rhs) {
  inputs <- list()
  interactions <- list()
  include.intercept <- TRUE

  unsupported <- function(term) {
    stop(
      "Unsupported term in formula: ", term_label(term),
      ". reduce.existing.formula supports main effects, transformations such as log(x) or I(x^2), ",
      "crossed interactions (x * z) and the intercept (+ 0 / - 1).",
      call. = FALSE
    )
  }

  is.op <- function(term, op) {
    is.call(term) && identical(term[[1L]], as.name(op))
  }

  flatten.cross <- function(term) {
    if (is.op(term, "*") && length(term) == 3L) {
      return(c(flatten.cross(term[[2L]]), flatten.cross(term[[3L]])))
    }
    if (is.op(term, ":") || is.op(term, "(") || is.op(term, "^") ||
        is.op(term, "+") || is.op(term, "-") || is.op(term, "%in%") || is.op(term, "/")) {
      unsupported(term)
    }
    list(term)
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
      unsupported(term)
    } else if (is.op(term, "*")) {
      factors <- flatten.cross(term)
      interactions[[length(interactions) + 1L]] <<-
        vapply(factors, term_label, character(1L))
    } else if (is.op(term, ":") || is.op(term, "(") || is.op(term, "^") ||
               is.op(term, "%in%") || is.op(term, "/") || is.numeric(term)) {
      unsupported(term)
    } else {
      inputs[[length(inputs) + 1L]] <<- term_label(term)
    }
    invisible(NULL)
  }

  walk(rhs)

  list(
    input.names = if (length(inputs) > 0L) unlist(inputs) else NULL,
    interactions = if (length(interactions) > 0L) interactions else NULL,
    include.intercept = include.intercept
  )
}
