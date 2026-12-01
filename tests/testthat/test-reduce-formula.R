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
