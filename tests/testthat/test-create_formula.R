# Compare formula structure only, ignoring the attached environment.
# covr instruments the package in a temp library whose namespace differs
# from the inline test formula's environment, so direct expect_equal on
# formula objects can fail when testthat edition 3 / waldo is active.
expect_formula_equal <- function(actual, expected) {
  expect_equal(deparse(actual), deparse(expected))
}

n <- 10
dd <-
  data.table::data.table(w = rnorm(n = n),
                         x = rnorm(n = n),
                         pixel_1 = rnorm(n = n))
dd[, 'pixel 2' := 0.3 * pixel_1 + rnorm(n)]
dd[, pixel_3 := 0.3 * pixel_1 + rnorm(n)]
dd[, item_1 := 0.3 * pixel_3 + rnorm(n)]
dd[, item_2 := 0.3 * pixel_3 + rnorm(n)]
dd[, y := 5 * x + 3 * pixel_1 + 2 * pixel_3 + rnorm(n)]


id.name <- "User ID"
awareness.name <- "Awareness"
satisfaction.name <- "Satisfaction"
age.name <- "Age"
gender.name <- "Gender"
income.name <- "Income"
region.name <- "Region"
persona.name <- "Persona"
bp.patterns <- "BP_"
consumption.name <- "Consumption"
consideration.name <- "Consideration"
advocacy.name <- "Advocacy"
satisfaction.name <- "Satisfaction"
age.group.name <- "Age Group"
income.group.name <- "Income Group"

max.input.categories <- 20
max.outcome.categories.to.search <- 4
order.as <- "as.specified"
include.backtick <- "as.needed"
format.as <- "formula"
force.main.effects <- TRUE

input.names <- "Age"
interactions = list(c("Age Group", "Gender"))

test = data.frame()


#--------------------------------------------------------

formula.1 <- formulaic::create.formula(
  outcome.name = "y",
  input.names = c("x", "Random error", "y"),
  input.patterns = "pix",
  dat = dd
)

formula.2 <- formulaic::create.formula(
  outcome.name = "y",
  input.names = '.',
  input.patterns = "pix",
  dat = dd,
  include.backtick = 'all'
)

all.inputs <-
  `y` ~ `w` + `x` + `pixel_1` + `pixel 2` + `pixel_3` + `item_1` + `item_2`

test_that('Inclusion table: input names',
          {
            expect_formula_equal(formula.1$formula, y ~ x + pixel_1 + `pixel 2` + pixel_3)
            expect_false(formula.1$inclusion.table[formula.1$inclusion.table$variable == "Random error"]$include.variable)
            expect_false(formula.1$inclusion.table[formula.1$inclusion.table$variable == "y"]$include.variable)
          })

test_that('Formula output',
          expect_s3_class(formula.1$formula, 'formula'))

test_that('input names all',
          expect_formula_equal(formula.2$formula, all.inputs))

# ---------------------------------

interaction.form <-
  formulaic::create.formula(
    outcome.name = awareness.name,
    input.names = input.names,
    dat = snack.dat,
    interactions = interactions
  )

test_that('outcome error',
          {
            expect_error(
              formulaic::create.formula(
                input.names = 'y',
                outcome.name = 'x',
                dat = snack.dat
              )
            )
            expect_error(
              formulaic::create.formula(
                input.names = 'y',
                outcome.name = 'x',
                dat = test
              )
            )
          })

test_that(
  'Interaction outcome',
  expect_formula_equal(
    interaction.form$formula,
    Awareness ~ Age + `Age Group` + Gender + `Age Group` *
      Gender
  )
)

# ---------------------------------
# One-sided formula tests (outcome.name = NULL)

test_that('one-sided formula with input.names', {
  one.sided.1 <- formulaic::create.formula(
    outcome.name = NULL,
    input.names = c("x", "w"),
    dat = dd
  )
  expect_formula_equal(one.sided.1$formula, ~ x + w)
  expect_s3_class(one.sided.1$formula, "formula")
})

test_that('one-sided formula with input.patterns', {
  one.sided.2 <- formulaic::create.formula(
    outcome.name = NULL,
    input.patterns = "pix",
    dat = dd
  )
  expect_formula_equal(one.sided.2$formula, ~ pixel_1 + `pixel 2` + pixel_3)
})

test_that('one-sided formula without dat', {
  one.sided.3 <- formulaic::create.formula(
    outcome.name = NULL,
    input.names = c("a", "b", "c")
  )
  expect_formula_equal(one.sided.3$formula, ~ a + b + c)
})

test_that('one-sided formula with interactions', {
  one.sided.4 <- formulaic::create.formula(
    outcome.name = NULL,
    input.names = c("x", "w"),
    interactions = list(c("x", "w")),
    dat = dd
  )
  expect_formula_equal(one.sided.4$formula, ~ x + w + x * w)
})

test_that('one-sided formula with include.intercept = FALSE', {
  one.sided.5 <- formulaic::create.formula(
    outcome.name = NULL,
    input.names = c("x", "w"),
    dat = dd,
    include.intercept = FALSE
  )
  expect_formula_equal(one.sided.5$formula, ~ x + w - 1)
})

test_that('one-sided formula with reduce = TRUE', {
  one.sided.6 <- formulaic::create.formula(
    outcome.name = NULL,
    input.names = c("x", "w", "pixel_1"),
    dat = dd,
    reduce = TRUE
  )
  expect_s3_class(one.sided.6$formula, "formula")
  # All variables should be included since they have contrast
  expect_true("x" %in% all.vars(one.sided.6$formula))
})

test_that('one-sided formula with . for all columns', {
  one.sided.7 <- formulaic::create.formula(
    outcome.name = NULL,
    input.names = '.',
    dat = dd
  )
  # Should include all columns from dd
  expect_s3_class(one.sided.7$formula, "formula")
  expect_true(length(all.vars(one.sided.7$formula)) == ncol(dd))
})

test_that('non-character inputs error', {
  expect_error(formulaic::create.formula(outcome.name = 5, input.names = "x"))
  expect_error(formulaic::create.formula(outcome.name = "y", input.names = 5))
  expect_error(
    formulaic::create.formula(
      outcome.name = "y",
      input.names = "x",
      input.patterns = 5
    )
  )
})

test_that('caller data.frame is not modified', {
  df <- data.frame(x = rnorm(20), w = rnorm(20), y = rnorm(20))
  formulaic::create.formula(
    outcome.name = "y",
    input.names = c("x", "w"),
    dat = df
  )
  expect_true(is.data.frame(df))
  expect_false(data.table::is.data.table(df))
})

test_that('add.backtick handles empty input', {
  expect_equal(length(formulaic::add.backtick(character(0))), 0L)
})

test_that('empty inputs with dat return an intercept-only formula', {
  d <- data.frame(y = 1:6, a = c(1, 2, 3, 4, 5, 7))
  expect_equal(format(formulaic::create.formula("y", character(0), dat = d)$formula), "y ~ 1")
  expect_equal(format(formulaic::create.formula("y", NULL, dat = d, reduce = TRUE)$formula), "y ~ 1")
  expect_equal(format(formulaic::create.formula("y", "not.a.column", dat = d, reduce = TRUE)$formula), "y ~ 1")
})

test_that('invalid include.backtick and order.as error clearly', {
  expect_error(formulaic::create.formula("y", "a", include.backtick = "foo"), "include.backtick")
  expect_error(formulaic::create.formula("y", "a", order.as = "foo"), "order.as")
  expect_error(formulaic::add.backtick("a", include.backtick = "foo"), "include.backtick")
  expect_null(formulaic::add.backtick(NULL))
})

test_that('formula environment is the caller, not create.formula internals', {
  f <- function() {
    local.var <- 1
    list(env = environment(), res = formulaic::create.formula("y", "a")$formula)
  }
  o <- f()
  expect_identical(environment(o$res), o$env)
  here <- environment()
  expect_identical(environment(formulaic::create.formula("y", "a")$formula), here)
})

test_that('multiple outcomes warn and use the first', {
  expect_warning(res <- formulaic::create.formula(c("y", "a"), "b"), "single outcome")
  expect_equal(format(res$formula), "y ~ b")
})

test_that('unknown format.as warns and returns character', {
  expect_warning(res <- formulaic::create.formula("y", "a", format.as = "fromula"), "format.as")
  expect_type(res$formula, "character")
  expect_no_warning(formulaic::create.formula("y", "a", format.as = "character"))
})

test_that('colon.interactions are written with : and quality checked', {
  d <- data.frame(y = 1:6, a = c(1, 2, 3, 4, 5, 7), b = 1, c = c(1, 3, 2, 5, 4, 9))
  res <- formulaic::create.formula("y", "a", dat = d, force.main.effects = FALSE,
                                   colon.interactions = list(c("a", "c")), format.as = "character")
  expect_equal(res$formula, "y ~ a + a:c")
  res2 <- formulaic::create.formula("y", "a", dat = d, reduce = TRUE, force.main.effects = FALSE,
                                    colon.interactions = list(c("a", "b")), format.as = "character")
  expect_equal(res2$formula, "y ~ a")
  expect_equal(formulaic::create.formula("y", "a", colon.interactions = list(c("a", "c")),
                                         format.as = "character")$formula, "y ~ a + a:c")
})

test_that('variables.to.exclude combined with interactions keeps the inclusion table consistent', {
  d <- data.frame(y = c(1, 3, 2, 5, 4, 9), x = c(1, 2, 3, 4, 5, 7), z = 1,
                  f = factor(c("a", "b", "a", "b", "a", "b")))
  res <- formulaic::create.formula("y", c("x", "z"), dat = d,
                                   interactions = list(c("x", "f")),
                                   variables.to.exclude = "f", format.as = "character")
  expect_equal(res$formula, "y ~ x + z")
  expect_equal(res$inclusion.table$specified.from,
               c("input.names", "input.names", "interactions"))
  expect_equal(res$inclusion.table[variable == "f", exclude.user.specified], TRUE)
})

test_that("'.' does not include variables used by a transformed outcome", {
  d <- data.frame(y = c(1, 3, 2, 5, 4, 9), x = c(1, 2, 3, 4, 5, 7), k = c(1, 1, 2, 2, 3, 3))
  res <- formulaic::create.formula("log(y)", ".", dat = d, format.as = "character")
  expect_equal(res$formula, "log(y) ~ x + k")
})

test_that('data is not modified and keys survive', {
  dt <- data.table::data.table(y = c(1, 3, 2, 5, 4, 9), x = c(1, 2, 3, 4, 5, 7), g = letters[1:6])
  data.table::setkey(dt, g)
  before <- data.table::copy(dt)
  formulaic::create.formula("y", "x", dat = dt, reduce = TRUE)
  expect_identical(dt, before)
  expect_equal(data.table::key(dt), "g")
})
