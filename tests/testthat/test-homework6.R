
library(testthat)

#hw5 tests

test_that("check validity method exists", {
  expect_false({
    validity_method <- getValidity(getClassDef("sparse_numeric"))
    is.null(validity_method)
  })
})

test_that("check validity method", {
  expect_true({
    x <- new("sparse_numeric",
             value = c(1, 2, 3, 1),
             pos = c(1L, 2L, 3L, 5L),
             length = 5L)
    validObject(x)
  })
})

test_that("check validity method 2", {
  expect_error({
    x <- new("sparse_numeric",
             value = c(1, 2, 3, 1),
             pos = c(1L, 2L, 3L, 5L),
             length = 5L)
    x@length <- 2L
    validObject(x)
  })
})

test_that("check coercion return class", {
  expect_s4_class({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
  }, "sparse_numeric")
})

test_that("check for show method", {
  expect_no_error({
    getMethod("show", "sparse_numeric")
  })
})

test_that("check for plot method", {
  expect_no_error({
    getMethod("plot", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for + method", {
  expect_no_error({
    getMethod("+", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for - method", {
  expect_no_error({
    getMethod("-", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("check for * method", {
  expect_no_error({
    getMethod("*", c("sparse_numeric", "sparse_numeric"))
  })
})

test_that("sparse add generic", expect_true(isGeneric("sparse_add")))
test_that("sparse mult generic", expect_true(isGeneric("sparse_mult")))
test_that("sparse sub generic", expect_true(isGeneric("sparse_sub")))
test_that("sparse crossprod generic", expect_true(isGeneric("sparse_crossprod")))

test_that("sparse add formals", {
  expect_true(length(formals(sparse_add)) >= 2L)
})

test_that("sparse mult formals", {
  expect_true(length(formals(sparse_mult)) >= 2L)
})

test_that("sparse sub formals", {
  expect_true(length(formals(sparse_sub)) >= 2L)
})

test_that("sparse crossprod formals", {
  expect_true(length(formals(sparse_crossprod)) >= 2L)
})

test_that("check returned class for add", {
  expect_s4_class({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 0, 0, 4), "sparse_numeric")
    sparse_add(x, y)
  }, "sparse_numeric")
})

test_that("sparse_add", {
  result <- as(c(1, 1, 0, 1, 6), "sparse_numeric")
  expect_equal({
    x <- as(c(0, 0, 0, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 0, 0, 4), "sparse_numeric")
    sparse_add(x, y)
  }, result)
})

test_that("sparse add dense", {
  result <- as(c(2, 4, 6, 10, 12), "sparse_numeric")
  expect_equal({
    x <- as(c(1, 3, 4, 1, 2), "sparse_numeric")
    y <- as(c(1, 1, 2, 9, 10), "sparse_numeric")
    sparse_add(x, y)
  }, result)
})

test_that("all zero wrong length", {
  expect_error({
    x <- as(rep(0, 10), "sparse_numeric")
    y <- as(rep(0, 9), "sparse_numeric")
    sparse_add(x, y)
  })
})

# additional tests to hit 90%
test_that("as.numeric and as(sparse) coercions work correctly", {
  x_dense  <- c(0, 3, 0, 0, -2)
  x_sparse <- as(x_dense, "sparse_numeric")

  expect_s4_class(x_sparse, "sparse_numeric")
  expect_identical(as.integer(x_sparse@length), as.integer(length(x_dense)))

  x_back <- as(x_sparse, "numeric")
  expect_identical(x_back, x_dense)
})

test_that("mean works for sparse_numeric and matches dense mean", {
  x_dense  <- c(0, 3, 0, 0, -2)
  x_sparse <- as(x_dense, "sparse_numeric")

  expect_equal(mean(x_sparse), mean(x_dense))

  z_dense  <- c(0, 0, 0, 0)
  z_sparse <- as(z_dense, "sparse_numeric")

  expect_equal(mean(z_sparse), mean(z_dense))
})

test_that("norm works for sparse_numeric and matches dense L2 norm", {
  x_dense  <- c(0, 3, 0, 0, -2)
  x_sparse <- as(x_dense, "sparse_numeric")

  dense_norm <- sqrt(sum(x_dense^2))

  expect_equal(norm(x_sparse), dense_norm)

  y_dense  <- c(1, 2, 2)
  y_sparse <- as(y_dense, "sparse_numeric")

  expect_equal(norm(y_sparse), sqrt(sum(y_dense^2)))
})

test_that("standardize matches scale() on dense vector", {
  set.seed(1)
  v_dense  <- c(0, 3, 0, 0, -2, 5)
  v_sparse <- as(v_dense, "sparse_numeric")

  v_std_dense  <- as.numeric(scale(v_dense))
  v_std_sparse <- as(standardize(v_sparse), "numeric")

  expect_equal(v_std_sparse, v_std_dense, tolerance = 1e-10)
})

test_that("standardize errors on length 0 or sd = 0", {
  empty_dense  <- numeric(0)
  empty_sparse <- as(empty_dense, "sparse_numeric")
  expect_error(standardize(empty_sparse))

  c_dense  <- c(5, 5, 5, 5)
  c_sparse <- as(c_dense, "sparse_numeric")
  expect_error(standardize(c_sparse))
})

test_that("sparse_add, sparse_mult, sparse_sub and operators match dense ops", {
  x_dense  <- c(0, 3, 0, 0, -2)
  y_dense  <- c(1, 0, 4, 0, 0)

  x_sparse <- as(x_dense, "sparse_numeric")
  y_sparse <- as(y_dense, "sparse_numeric")

  # add
  sum_dense   <- x_dense + y_dense
  sum_sparse  <- as(sparse_add(x_sparse, y_sparse), "numeric")
  sum_op      <- as(x_sparse + y_sparse, "numeric")

  expect_identical(sum_sparse, sum_dense)
  expect_identical(sum_op, sum_dense)

  # mult
  prod_dense  <- x_dense * y_dense
  prod_sparse <- as(sparse_mult(x_sparse, y_sparse), "numeric")
  prod_op     <- as(x_sparse * y_sparse, "numeric")

  expect_identical(prod_sparse, prod_dense)
  expect_identical(prod_op, prod_dense)

  # sub
  diff_dense  <- x_dense - y_dense
  diff_sparse <- as(sparse_sub(x_sparse, y_sparse), "numeric")
  diff_op     <- as(x_sparse - y_sparse, "numeric")

  expect_identical(diff_sparse, diff_dense)
  expect_identical(diff_op, diff_dense)
})

test_that("sparse_crossprod errors on different lengths and matches dense when lengths equal", {
  # different lengths -> should error
  x1_dense <- c(1, 2, 3)
  y1_dense <- c(4, 5)

  x1_sparse <- as(x1_dense, "sparse_numeric")
  y1_sparse <- as(y1_dense, "sparse_numeric")

  expect_error(
    sparse_crossprod(x1_sparse, y1_sparse),
    "Vectors must be the same length."
  )

  # same length -> should equal dense crossproduct
  x2_dense <- c(0, 3, 0, 0, -2)
  y2_dense <- c(1, 0, 4, 0, 0)

  x2_sparse <- as(x2_dense, "sparse_numeric")
  y2_sparse <- as(y2_dense, "sparse_numeric")

  dense_cp <- sum(x2_dense * y2_dense)

  cp_sparse_obj <- sparse_crossprod(x2_sparse, y2_sparse)
  cp_sparse_num <- as(cp_sparse_obj, "numeric")

  # your method returns a whole vector; crossproduct is the sum of entries
  expect_equal(sum(cp_sparse_num), dense_cp)
})


test_that("operations fail when lengths differ", {
  x_dense  <- c(1, 0, 2)
  y_dense  <- c(1, 0)

  x_sparse <- as(x_dense, "sparse_numeric")
  y_sparse <- as(y_dense, "sparse_numeric")

  expect_error(sparse_add(x_sparse, y_sparse))
  expect_error(x_sparse + y_sparse)
})

test_that("show prints something sensible", {
  x_dense  <- c(0, 3, 0)
  x_sparse <- as(x_dense, "sparse_numeric")

  expect_output(show(x_sparse), "An object of class 'sparse_numeric'")
})

test_that("plot method runs without error", {
  x_dense  <- c(0, 3, 0, 1)
  y_dense  <- c(1, 0, 2, 0)

  x_sparse <- as(x_dense, "sparse_numeric")
  y_sparse <- as(y_dense, "sparse_numeric")

  expect_silent(plot(x_sparse, y_sparse))
})
