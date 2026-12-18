# Testing hdx-signals

This document outlines how testing is setup for the package. The following workflow
generally follows the guidance provided by
[this box vignette](https://cran.rstudio.com/web/packages/box/vignettes/testing.html).

## Structure

Let's assume we have a module stored in `src/utils` that has a function `a()` defined
in `a.R`. We also have the `__init__.R` file at the top level of the module to re-export
`a()` and other functions.

├── __init__.R
├── a.R
├── __tests__
│   ├── __init__.R
|   ├── helper-module.R
│   └── test-a.R

The tests associated with the module are stored within it, in a `__tests__` folder.
In this instance, `src/utils/__tests__`.

### `__init__.R`

The `__init__.R` file for the overall module should have a set of code that will
source the test module when the file is called or sourced NOT as a module. For our
example, 

```r
if (is.null(box::name())) {
  box::use(src/utils/`__tests__`)
}
```

### `__tests__/__init__.R`

This calls the `__tests__/__init__.R` script. It should always have the following
lines of code, which ensures we load `{testthat}` and runs the tests in the `__tests__`
directory. There is also a `box::export()` which simply lets `{box}` know that it is
a module to be sourced by `box::use()`.

```r
box::use(
  testthat[...]
)

.on_load <- function (ns) {
  test_dir(box::file())
}

box::export()
```

### `__tests__/helper-module.R`

Last, the `helper-module.R` script, standard for `{testthat}`, contains code that is
run prior to running the tests for that directory. It should be used to load any
libraries or code you want for testing. For instance, we frequently use `{mockery}`,
`{withr}`, and `{httptest2}` to enhance our ability to mock functions, set environment
variables dynamically, and ensure we don't call APIs during testing.

## Run Tests
Tests are automatically run via a GHA (`.github/workflows/test_signals.yml`) on every pull request to main.
The workflow loads the `__tests__` module of every folder in its `test-modules` list, so
**a new `__tests__` folder has to be added to that list**, otherwise its tests are not run.

To run the tests locally, load the `__tests__` module from the root of the repository:

```
Rscript -e 'box::use(src/utils/`__tests__`)'
```

For folders whose `__init__.R` ends with the `if (is.null(box::name()))` block shown above, running that
`__init__.R` file does the same. This is not the case for the indicators, where running `__init__.R`
generates signals.

Modules must not call external services (Azure, Mailchimp, an API) when they are loaded, only inside
functions, because the tests run without any credentials. Use `read_az_file_cached()` inside the
function for files that are needed often.

To run the tests in an interactive mode, to be able to debug them, we can manually run the `helper-module.R` file
and then the `_init_.R` file in that same directory as the `helper-module.R` file and the environment will be loaded
for testing so that we can walk through tests.
To debug a test also the `browser()` function can be used as describer [here](https://stackoverflow.com/a/31799091)

## Coverage

Currently, the tests cover `src/email`, `src/utils`, `src/images/maps`, `src/pages`, part of
`src/signals` and the `seas5_anomaly` indicator. `src/images/plots`, `src/repo`, the rest of
`src/signals` and the other `src/indicators` need testing. Testing coverage could be setup using `{covr}`, but is unclear if it
is possible using `{box}`.
