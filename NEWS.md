# formulaic 0.0.9

### New features:
* create.formula: Added support for one-sided formulas by setting `outcome.name = NULL`. One-sided formulas (e.g., `~ x1 + x2`) are used by many R functions including `xtabs()`, `model.matrix()`, `matchit()`, `weightit()`, `cor.test()`, and others.
* reduce.existing.formula: Added support for one-sided formulas (e.g., `~ x1 + x2`).

* reduce.existing.formula: Added support for colon interactions (`x:z`), nested terms (`x %in% z`) and powers of a sum (`(x + z + w)^2`). The same quality checks are applied to each term.
* create.formula: New `colon.interactions` argument for interactions written as `x:z` (the interaction term only, without implied main effects).

  ```r
  # Reduce a formula that uses :, %in% or a power of a sum
  reduce.existing.formula(Awareness ~ Age + Gender + Age:Gender, dat = snack.dat)$formula
  #> Awareness ~ Age + Gender + Age:Gender

  reduce.existing.formula(Awareness ~ (Age + Gender + Region)^2 - 1, dat = snack.dat)$formula
  #> Awareness ~ Age + Gender + Region + Age:Gender + Age:Region + Gender:Region - 1

  # Build a formula with an interaction term only (no implied main effects)
  create.formula(
    outcome.name = "Awareness",
    input.names = c("Age", "Gender"),
    dat = snack.dat,
    colon.interactions = list(c("Age", "Gender")),
    force.main.effects = FALSE
  )$formula
  #> Awareness ~ Age + Gender + Age:Gender
  ```

* reduce.existing.formula: Added support for nesting (`f/x`, i.e. `f + f:x`) and for removing a main effect, including from `.` (e.g. `y ~ . - x`).

### Bug fixes:
* `create.formula()` no longer fails, or silently mislabels `inclusion.table$specified.from`, when `variables.to.exclude` is combined with `interactions`.
* `.` in `input.names` (and `y ~ .` in `reduce.existing.formula()`) no longer includes the variables used by a transformed outcome such as `log(y)` as predictors.
* `reduce.existing.formula()` now requires `dat`, coerces a matrix, list or environment to a data.frame so the quality checks actually run, and rejects formulas with more than one `~`.
* `reduce.existing.formula()` now parses the formula with R's parser instead of splitting text on `+` and `*`. Terms such as `I(a + b)`, `log(x)` and `sqrt(a * b)` are kept intact (previously they were split apart or dropped), and `- 1` / `+ 0` now correctly remove the intercept. Unsupported terms (for example removing an interaction, or a parenthesised group other than `(a + b)^n`) now raise an informative error instead of producing a wrong formula.
* `reduce.existing.formula()` now applies `envir` to the returned formula.
* `create.formula()` no longer errors when no inputs are supplied together with `dat` (or when `reduce = TRUE` removes every input); it returns an intercept-only formula.
* Formulas returned by `create.formula()` now carry the caller's environment rather than the function's internal frame.
* `create.formula()` now warns when more than one `outcome.name` is supplied (only the first is used) and when `format.as` is not `"formula"` or `"character"`.
* Invalid `include.backtick` and `order.as` values now give clear errors; `add.backtick(NULL)` returns `NULL`.
* Fixed `create.formula()` crash when `outcome.name = NULL` is combined with `reduce = TRUE`.
* `create.formula()` no longer modifies the caller's data.frame in place.
* Non-character `outcome.name`, `input.names`, or `input.patterns` now error clearly instead of failing downstream.

### R compatibility:
* Minimum R version is now 4.0.0; `testthat (>= 3.1.5)` is required to run the tests.
* `stats` is now declared in `Imports`.

### Documentation:
* Added one-sided formula examples to README
* Added "One-Sided Formulas" section to package vignette
* Updated `outcome.name` parameter documentation
* Fixed vignette examples that passed the result list to `lm()` instead of the formula, plus other vignette corrections

# formulaic 0.0.8


### Minor updates: 
* reduce.existing.formula: A new parameter envir was added to store the environment of the formula, with the global environment as the default.

* add.backtick: A new parameter dat was addedBackticks can be added based on the relationship of the object to the data dat. The data can be formatted as either a data.frame or data.table object. 

### Major updates:
Improvement to accommodate variable transformations.  This allows the user to specify more complex quantities, e.g. sqrt(Age^2 * log(Income)).  In create.formula, this may be specified in the input.names or the interactions.  The calculated inclusion.table of quality checks has been updated to evaluate the transformations and then assess the inclusion and exclusion criteria.  Likewise, in add.backtick, a similar evaluation is used to determine whether encompass the object within backticks for use in a formula object.  This improves upon the previous version of the formulaic package.  Previously the main effects and interactions could only be based on the variables within a data.frame.  With this change, the package should better accommodate most transformations of these variables. 


# formulaic 0.0.7
* Implemented additional test coverage for create formula
* Improved code base quality 
* Addressed NA variables in SnackDat Cookies Product 
* Minor updates to the package vignette
* Removed dependency on stats on and DT 

# formulaic 0.0.6
* modified package citations
* added code coverage 

# formulaic 0.0.5
* Create formula now supports 'all' in input names 
* Added coverage test files
* Update the Vignette
* Refactor add.backtick function in Create formula to i.backtick  to address situtaion where  situal where include backtick  == 'all' outcome didn't properly compute. 

# formulaic 0.0.4
* Export function add.backtick 
* Modified Formulaic Vignette

# formulaic 0.0.3
* now depends on R (>= 3.1.0). #feedback from reddit user 

# formulaic 0.0.2
* Added a `NEWS.md` file to track changes to the package.
* Exported function add.backtick() as standalone function
* Modified the wording of the package overview and function description
* Addressed spelling and grammatical errors
* Linked to new package website

