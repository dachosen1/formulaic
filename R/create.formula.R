#' Create Formula
#'
#' Create formula is a tool to automatically create a formula object from a provided variable and output names. Reduces the time required to manually input variables for modeling. Output can be used in linear regression, random forest, neural network etc. Create formula becomes useful when modeling data with multiple features. Reduces the time required for modeling and implementation :

#' @param outcome.name A character value specifying the name of the formula's outcome variable. In this version, only a single outcome may be included. If more than one is supplied, a warning is issued and only the first entry is used. When NULL, a one-sided formula is created (e.g., ~ x1 + x2), which is useful for functions like xtabs(), model.matrix(), matchit(), and others that accept one-sided formulas.
#' @param input.names The names of the variables with the full names delineated. User can specify '.' or 'all' to include all the column variables.
#' @param input.patterns Includes additional input variables. The user may enter patterns -- e.g. to include every variable with a name that matches the pattern. Multiple patterns may be included as a character vector. However, each pattern may not contain spaces and is otherwise subject to the same limits on patterns as used in the grep function.
#' @param dat User can specify a data.frame object that will be used to remove any variables that are not listed in names(dat). As default it is set as NULL. In this case, the formula is created simply from the outcome.name and input.names.
#' @param interactions A list of character vectors. Each character vector includes the names of the variables that form a single interaction. Specifying interactions = list(c("x", "y"), c("x", "z"), c("y", "z"), c("x", "y", "z")) would lead to the interactions x*y + x*z + y*z + x*y*z.
#' @param force.main.effects This is a logical value. When TRUE, the intent is that any term included as an interaction (of multiple variables) must also be listed individually as a main effect.
#' @param reduce A logical value. When dat is not NULL and reduce is TRUE, additional quality checks are performed to examine the input variables. Any input variables that exhibit a lack of contrast will be excluded from the model. This search is global by default but may be conducted separately in subsets of the outcome variables by specifying max.outcome.categories.to.search. Additionally, any input variables that exhibit too many contrasts, as defined by max.input.categories, will also be excluded.
#' @param max.input.categories Limits the maximum number of variables that will be employed in the formula. As default it is set at 20, but users can still change at his/her convenience.
#' @param max.outcome.categories.to.search A numeric value. The create.formula function includes a feature that identifies input variables exhibiting a lack of contrast. When reduce = TRUE, these variables are automatically excluded from the resulting formula. This search may be expanded to subsets of the outcome when the number of unique measured values of the outcome is no greater than max.outcome.categories.to.search. In this case, each subset of the outcome will be separately examined, and any inputs that exhibit a lack of contrast within at least one subset will be excluded.
#' @param order.as User can specify the order the input variables in the formula in a variety of ways for patterns: increasing for increasing alphabet order, decreasing for decreasing alphabet order, column.order for as they appear in data, and as.specified for maintaining the user's specified order.
#' @param include.backtick Add backticks if needed. As default it is set as 'as.needed', which add backticks when only it is needed. The other option is 'all'. The use of include.backtick = "all" is limited to cases in which the output is generated as a character variable. When the output is generated as a formula object, then R automatically removes all unnecessary backticks. That is, it is only compatible when format.as != formula.
#' @param format.as The data type of the output: "formula" or "character". Any other value triggers a warning and returns a character vector.
#' @param variables.to.exclude A character vector. Any variable specified in variables.to.exclude will be dropped from the formula, both in the individual inputs and in any associated interactions. This step supersedes the inclusion of any variables specified for inclusion in the other parameters.
#' @param include.intercept A logical value. When FALSE, the intercept will be removed from the formula.
#' @param colon.interactions A list of character vectors, like interactions, but each is written with the colon operator (x:z), i.e. only the interaction term without the implied main effects. The same quality checks apply. When force.main.effects is TRUE the individual variables are still added as main effects.
#'
#' @details  Return as the data type of the output.  If not set as "formula", then a character vector will be returned.
#' The input.names and names of variables matching the input.patterns will be concatenated to form the full list of input variables.
#'
#' @import data.table
#' @export
#' @examples
#'  n <- 10
#'  dd <- data.table::data.table(w = rnorm(n= n), x = rnorm(n = n), pixel_1 = rnorm(n = n))
#'  dd[, pixel_2 := 0.3 * pixel_1 + rnorm(n)]
#'  dd[, y := 5 * x + 3 * pixel_1 + 2 * pixel_2 + rnorm(n)]
#'
#'  create.formula(outcome.name = "y", input.names = "x", input.patterns = c("pi", "xel"), dat = dd)
#'
#'  # One-sided formula (useful for xtabs, model.matrix, matchit, etc.)
#'  create.formula(outcome.name = NULL, input.names = c("x", "w"), dat = dd)
#'
create.formula <-
  function(outcome.name = NULL,
           input.names = NULL,
           input.patterns = NULL,
           dat = NULL,
           interactions = NULL,
           force.main.effects = TRUE,
           reduce = FALSE,
           max.input.categories = 20,
           max.outcome.categories.to.search = 4,
           order.as = "as.specified",
           include.backtick = "as.needed",
           format.as = "formula",
           variables.to.exclude = NULL,
           include.intercept = TRUE,
           colon.interactions = NULL) {

    #require(data.table)

    specified.from <-
      exclude.null.quantity <-

      exclude.not.in.names.dat <-
      exclude.matches.outcome.name <-
      exclude.lack.contrast <-
      min.categories <-
      exclude.numerous.categories <-
      include.variable <-
      variable <- . <- exclude.user.specified <-  NULL

    input.names <- unique(input.names)
    interactions <- unique(interactions)
    colon.interactions <- unique(colon.interactions)
    # Crossed interactions are written x * z (main effects and interaction);
    # colon interactions are written x:z (the interaction term only).
    interaction.ops <- c(rep.int(" * ", length(interactions)), rep.int(":", length(colon.interactions)))
    interactions <- c(interactions, colon.interactions)
    if (length(interactions) == 0L) {
      interactions <- NULL
    }
    input.patterns <- unique(input.patterns)

    if (length(outcome.name) > 1L) {
      warning("Only a single outcome is supported; using the first entry of outcome.name ('",
              outcome.name[1L], "') and ignoring the rest.", call. = FALSE)
    }
    if (!is.null(outcome.name)) {
      outcome.name <- outcome.name[1]
    }

    if (!is.null(outcome.name) && !is.character(outcome.name)) {
      stop("outcome.name must be a character value or NULL.")
    }
    if (!is.null(input.names) && !is.character(input.names)) {
      stop("input.names must be a character vector or NULL.")
    }
    if (!is.null(input.patterns) && !is.character(input.patterns)) {
      stop("input.patterns must be a character vector or NULL.")
    }
    if (!is.character(include.backtick) || length(include.backtick) != 1L ||
        !include.backtick %in% c("as.needed", "all")) {
      stop("include.backtick must be either 'as.needed' or 'all'.")
    }
    if (!is.character(order.as) || length(order.as) != 1L ||
        !order.as %in% c("as.specified", "increasing", "decreasing", "column.order")) {
      stop("order.as must be one of 'as.specified', 'increasing', 'decreasing', or 'column.order'.")
    }

    if (!is.character(format.as) || length(format.as) != 1L || !format.as %in% c("formula", "character")) {
      warning("format.as should be either 'formula' or 'character'; any other value returns a character string.",
              call. = FALSE)
    }

    if (is.data.frame(dat)) {

      dat <- data.table::copy(data.table::as.data.table(dat))

      unique.outcome.values <- NULL
      if (!is.null(outcome.name)) {
        statement.outcome.values <- sprintf("dat[, unique(%s)]", add.backtick(x = outcome.name, include.backtick = "as.needed", dat = dat))

        unique.outcome.values <- tryCatch(expr = eval(expr = parse(text = statement.outcome.values)), error = function(e) return(NULL))

        if (is.null(unique.outcome.values)){
          stop("To create a formula, the outcome.name must be a quantity that can be calculated from the variables in dat."
          )
        }
      }


      if (!is.null(input.names)) {
        if ("." %in% input.names | "all" %in% input.names) {
          input.names <-
            unique(c(input.names[!input.names %in% c(".",'all')], names(dat)))
        }
      }
      if (length(names(dat)) == 0) {

        stop("dat must be an object with specified names.")
      }
      variable.names.from.exclude <- vector()
      if (!is.null(variables.to.exclude)) {
        variable.names.from.exclude <- unique(variables.to.exclude)
      }

      variable.names.from.patterns <- vector()

      if (!is.null(input.patterns)) {
        pattern <- paste(input.patterns, collapse = "|")
        variable.names.from.patterns <-
          names(dat)[grep(pattern = pattern, x = names(dat))]
      }

      unlisted.interactions <- NULL

      if (!is.null(interactions)) {
        unlisted.interactions <- unlist(interactions)
      }

      unique.names <-
        unique(c(
          input.names,
          variable.names.from.patterns,
          unlisted.interactions
        ))

      if (length(unique.names) == 0 | is.null(length(unique.names))) {
        unique.names <- NA
      }


      if (is.null(variables.to.exclude)) {
        num.from.variables.to.exclude <- 0
      }

      if (!is.null(variables.to.exclude)) {
        if (is.na(variables.to.exclude[1])) {
          num.from.variables.to.exclude <- 0
        }
        num.from.variables.to.exclude <-
          length(variables.to.exclude[!is.na(variables.to.exclude)])
      }

      if (is.null(input.names)) {
        num.from.input.names <- 0
      }

      if (!is.null(input.names)) {
        if (is.na(input.names[1])) {
          num.from.input.names <- 0
        }
        num.from.input.names <-
          length(input.names[!is.na(input.names)])
      }

      if (is.null(input.patterns)) {
        num.from.input.patterns <- 0
      }

      if (!is.null(input.patterns)) {
        if (is.na(input.patterns[1])) {
          num.from.input.patterns <- 0
        }
        num.from.input.patterns <-
          length(variable.names.from.patterns[!(variable.names.from.patterns %in% c(input.names))])
      }

      if (is.null(interactions)) {
        num.from.interactions <- 0
      }

      if (!is.null(interactions)) {
        if (is.na(interactions[1])) {
          num.from.interactions <- 0
        }
        num.from.interactions <-
          length(unique(unlisted.interactions[!(
            unlisted.interactions %in% c(
              input.names,
              variable.names.from.patterns,
              variables.to.exclude
            )
          )]))
      }

      #Compute inclusion.table

      inclusion.table <-
        data.table(variable = unique.names)[!is.na(variable)]

      set(inclusion.table, NULL, "exclude.null.quantity", FALSE)
      classes <- character(nrow(inclusion.table))
      for(i in seq_len(nrow(inclusion.table))){

        the.variable <- inclusion.table[i, variable]

        statement.variable.values <- sprintf("dat[, unique(%s)]", add.backtick(x = the.variable, include.backtick = "as.needed", dat = dat))

        check.variable.null <- tryCatch(expr = eval(expr = parse(text = statement.variable.values)), error = function(e) return(NULL))
        is.null.val <- is.null(check.variable.null)
        set(inclusion.table, i, "exclude.null.quantity", is.null.val)

        if (!is.null.val) {
          classes[i] <- dat[, class(eval(parse(text = add.backtick(x = the.variable, dat = dat))))][1]
        } else {
          classes[i] <- NA_character_
        }
      }
      inclusion.table[, class := classes]
      set(inclusion.table, NULL, "order", seq_len(nrow(inclusion.table)))
      inclusion.table[, specified.from := c(
        rep.int(x = "input.names", times = num.from.input.names),
        rep.int(x = "input.patterns", times = num.from.input.patterns),
        rep.int(x = "interactions", times = num.from.interactions)
      )]

      inclusion.table[exclude.null.quantity == FALSE, exclude.user.specified := variable %in% variable.names.from.exclude]
      #inclusion.table[, exclude.not.in.names.dat := !(variable %in% names(dat))]
      if (!is.null(outcome.name)) {
        inclusion.table[, exclude.matches.outcome.name := (variable == outcome.name)]
      } else {
        inclusion.table[, exclude.matches.outcome.name := FALSE]
      }

      if (reduce) {
        if (!is.null(outcome.name)) {
          num.outcome.categories <- length(unique.outcome.values[!is.na(unique.outcome.values)])
        } else {
          num.outcome.categories <- 0
        }

        if (!is.null(outcome.name)) {
          the.inputs <- inclusion.table[exclude.null.quantity == FALSE & variable != outcome.name, variable]
        } else {
          the.inputs <- inclusion.table[exclude.null.quantity == FALSE, variable]
        }

        if (length(the.inputs) == 0L) {
          inclusion.table[, `:=`(min.categories = NA_real_, exclude.lack.contrast = NA, exclude.numerous.categories = NA)]
        } else {
          if (!is.null(outcome.name) && num.outcome.categories <= max.outcome.categories.to.search) {

            by.step.num.unique <- sprintf("%s", add.backtick(x = outcome.name, dat = dat))
          } else {
            by.step.num.unique <- "NULL"
          }

          list.num.unique <- list()

          for(i in seq_along(the.inputs)){

            statement.num.unique <- sprintf("dat[, .(input = '%s', num.unique = length(unique(%s))), by = %s]", the.inputs[i], add.backtick(x = the.inputs[i], dat = dat), by.step.num.unique)

            list.num.unique[[i]] <- eval(expr = parse(text = statement.num.unique))
          }

          melted.num.unique.tab <- rbindlist(l = list.num.unique)

          # Use a placeholder column name for one-sided formulas (outcome.name = NULL)
          outcome.col.name <- if (!is.null(outcome.name)) outcome.name else ".outcome.placeholder"

          if(outcome.col.name %in% names(melted.num.unique.tab) == FALSE){
            melted.num.unique.tab[, eval(outcome.col.name) := "All"]
          }

          setnames(x = melted.num.unique.tab, old = outcome.col.name, new = "V1")
          num.unique.tab <- dcast.data.table(data = melted.num.unique.tab, formula = V1 ~ input, value.var = "num.unique")

          setnames(x = num.unique.tab, old = "V1", new = outcome.col.name)

          min.categories.tab <-
            data.table(variable = the.inputs,
                       min.categories = as.numeric(sapply(the.inputs, function(col) min(num.unique.tab[[col]], na.rm = TRUE))))

          min.categories.tab[, exclude.lack.contrast := min.categories < 2]

          inclusion.table <-
            merge(
              x = inclusion.table,
              y = min.categories.tab,
              by = "variable",
              all.x = TRUE,
              all.y = TRUE
            )

          inclusion.table[exclude.null.quantity == FALSE, exclude.numerous.categories := min.categories > max.input.categories & class %in% c("character", "factor")]
        }
      }

      setorderv(x = inclusion.table,
                cols = "order",
                order = 1L)
      exclusion.columns <-
        grep(pattern = "exclude", x = names(inclusion.table))

      excl_data <- inclusion.table[, exclusion.columns, with = FALSE]
      inclusion.table[, include.variable := rowMeans(as.matrix(excl_data), na.rm = TRUE) == 0]

      if (force.main.effects) {
        all.input.names <-
          inclusion.table[include.variable == TRUE, variable]
      }

      if (!force.main.effects) {
        all.input.names <-
          inclusion.table[include.variable == TRUE &
                            specified.from != "interactions", variable]
      }

      if (order.as == "column.order") {
        all.input.names <- names(dat)[names(dat) %in% all.input.names]
      }

      # Compute included.interactions

      include.interaction <-
        as.logical(lapply(
          X = interactions,
          FUN = function(x) {
            return(inclusion.table[variable %in% x, min(include.variable) == 1])
          }
        ))

      interactions.with.backtick <-
        lapply(X = interactions,
               FUN = "add.backtick",
               include.backtick = include.backtick, dat = dat)

      all.interaction.terms <-
        vapply(
          X = seq_along(interactions.with.backtick),
          FUN = function(i) paste(interactions.with.backtick[[i]], collapse = interaction.ops[i]),
          FUN.VALUE = character(1L)
        )

      interaction.terms <-
        all.interaction.terms[include.interaction == TRUE]

      interactions.table <-
        data.table(interactions = all.interaction.terms, include.interaction = include.interaction)
    }

    if (!is.data.frame(x = dat)) {
      if (!is.null(interactions)) {
        interactions.with.backtick <-
          lapply(X = interactions,
                 FUN = "add.backtick",
                 include.backtick = include.backtick)

        interaction.terms <-
          vapply(
            X = seq_along(interactions.with.backtick),
            FUN = function(i) paste(interactions.with.backtick[[i]], collapse = interaction.ops[i]),
            FUN.VALUE = character(1L)
          )
      }
      if (is.null(interactions)) {
        interaction.terms <- NULL
      }

      all.input.names <- input.names
      inclusion.table <- data.table()
      interactions.table <- data.table()

      if (is.null(dat)) {
        inclusion.table.statement <-
          "dat was not provided (NA); no inclusion table was computed."
        interactions.table.statement <-
          "dat was not provided (NA); no interactions.table object was computed."
      }
      if (!is.null(dat)) {
        inclusion.table.statement <-
          "dat was not a data.frame; no inclusion table was computed."
        interactions.table.statement <-
          "dat was not a data.frame; no interactions.table object was computed."
      }
    }




    if (length(c(all.input.names[!is.null(all.input.names)], interaction.terms[!is.null(interaction.terms)])) == 0) {
      all.input.names <- "1"
    }

    if (order.as == "increasing") {
      all.input.names <- sort(x = all.input.names, decreasing = FALSE)
    }

    if (order.as == "decreasing") {
      all.input.names <- sort(x = all.input.names, decreasing = TRUE)
    }

    input.names.delineated <-
      add.backtick(x =  all.input.names, include.backtick = include.backtick, dat = dat)

    rhs.with.missing <- c(input.names.delineated, interaction.terms)
    rhs <- rhs.with.missing[!is.na(rhs.with.missing)]

    if (length(rhs) == 0) {
      rhs <- "1"
    }

    # Create one-sided formula when outcome.name is NULL
    if (!is.null(outcome.name)) {
      outcome.name.delineated <-
        add.backtick(x = outcome.name, include.backtick = include.backtick, dat = dat)
      the.formula <-
        sprintf("%s ~ %s", outcome.name.delineated, paste(rhs, collapse = " + "))
    } else {
      the.formula <-
        sprintf("~ %s", paste(rhs, collapse = " + "))
    }

    if (include.intercept == FALSE) {
      the.formula <- sprintf("%s - 1", the.formula)
    }

    if (format.as == "formula") {
      the.formula <- stats::as.formula(the.formula, env = parent.frame())

    }

    res <-
      list(
        formula = the.formula,
        inclusion.table = inclusion.table,
        interactions.table = interactions.table
      )

    return(res)
  }

