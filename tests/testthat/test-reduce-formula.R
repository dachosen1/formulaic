the.initial.formula <- Awareness ~ .

formula_1 <- formulaic::reduce.existing.formula(
  the.initial.formula = the.initial.formula,
  dat = snack.dat,
  max.input.categories = 30
)

expect_formula_equal <- function(actual, expected) {
  expect_equal(deparse(actual), deparse(expected))
}

test_that(
  'Reduce formula',
  expect_formula_equal(
    formula_1$formula,
    Awareness ~ Age + Gender + Income + Region + Persona + Product +
      `Age Group` + `Income Group`
  )
)

test_that('one-sided formula object', {
  one.sided.reduce <- formulaic::reduce.existing.formula(
    the.initial.formula = ~ Age + Gender,
    dat = snack.dat
  )
  expect_s3_class(one.sided.reduce$formula, "formula")
  expect_equal(length(one.sided.reduce$formula), 2L)
  expect_equal(sort(all.vars(one.sided.reduce$formula)), c("Age", "Gender"))
})

test_that('one-sided character formula', {
  one.sided.char <- formulaic::reduce.existing.formula(
    the.initial.formula = "~ Age + Gender",
    dat = snack.dat
  )
  expect_s3_class(one.sided.char$formula, "formula")
  expect_equal(length(one.sided.char$formula), 2L)
  expect_equal(sort(all.vars(one.sided.char$formula)), c("Age", "Gender"))
})

test_that('formula environment defaults to global env', {
  expect_identical(environment(formula_1$formula), .GlobalEnv)
})

test_that('formula environment follows envir', {
  e <- new.env()
  custom.env <- formulaic::reduce.existing.formula(
    the.initial.formula = Awareness ~ Age + Gender,
    dat = snack.dat,
    envir = e
  )
  expect_identical(environment(custom.env$formula), e)
})

test_that('character output skips environment assignment', {
  char.out <- formulaic::reduce.existing.formula(
    the.initial.formula = Awareness ~ Age,
    dat = snack.dat,
    format.as = "character"
  )
  expect_type(char.out$formula, "character")
})

test_that('transformations containing + or * are kept intact', {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 6), a = c(1, 2, 3, 4, 5, 7), c = c(1, 3, 2, 5, 4, 9))
  out <- formulaic::reduce.existing.formula(y ~ I(a + c) + log(a) + I(a * 2), dat = d)
  expect_equal(attr(terms(out$formula), "term.labels"), c("I(a + c)", "log(a)", "I(a * 2)"))
})

test_that('crossed interactions and intercept removal are parsed', {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 6), a = c(1, 2, 3, 4, 5, 7), c = c(1, 3, 2, 5, 4, 9))
  out <- formulaic::reduce.existing.formula(y ~ a * c - 1, dat = d)
  expect_equal(attr(terms(out$formula), "intercept"), 0L)
  expect_true("a:c" %in% attr(terms(out$formula), "term.labels"))
  out0 <- formulaic::reduce.existing.formula("y ~ a + 0", dat = d)
  expect_equal(attr(terms(out0$formula), "intercept"), 0L)
})

test_that('unsupported or malformed formulas error clearly', {
  d <- data.frame(y = 1:6, a = c(1, 2, 3, 4, 5, 7))
  expect_error(formulaic::reduce.existing.formula(y ~ a / y, dat = d), "Unsupported term")
  expect_error(formulaic::reduce.existing.formula(y ~ a^2, dat = d), "Unsupported term")
  expect_error(formulaic::reduce.existing.formula(y ~ (a + y)^1.5, dat = d), "Unsupported term")
  expect_error(formulaic::reduce.existing.formula(y ~ a - y, dat = d), "Unsupported term")
  expect_error(formulaic::reduce.existing.formula("y a", dat = d), "could not be parsed")
  expect_error(formulaic::reduce.existing.formula("y + a", dat = d), "must contain a '~'")
})

test_that('colon, %in% and power terms are supported', {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 6), a = c(1, 2, 3, 4, 5, 7), b = 1,
                  c = c(1, 3, 2, 5, 4, 9), e = c(2, 1, 4, 3, 6, 5))
  labs <- function(f) attr(terms(f), "term.labels")
  colon <- formulaic::reduce.existing.formula(y ~ a:c, dat = d, force.main.effects = FALSE)
  expect_equal(labs(colon$formula), "a:c")
  forced <- formulaic::reduce.existing.formula(y ~ a:c, dat = d)
  expect_equal(labs(forced$formula), c("a", "c", "a:c"))
  nested <- formulaic::reduce.existing.formula(y ~ a %in% c, dat = d, force.main.effects = FALSE)
  expect_equal(length(labs(nested$formula)), 1L)
  pow <- formulaic::reduce.existing.formula(y ~ (a + c + e)^2, dat = d)
  expect_equal(labs(pow$formula), c("a", "c", "e", "a:c", "a:e", "c:e"))
  pow3 <- formulaic::reduce.existing.formula(y ~ (a + c + e)^3, dat = d)
  expect_true("a:c:e" %in% labs(pow3$formula))
  # quality checks drop terms involving a constant variable
  const <- formulaic::reduce.existing.formula(y ~ (a + b + c)^2, dat = d)
  expect_equal(labs(const$formula), c("a", "c", "a:c"))
})
