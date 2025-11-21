## HW6 R Package
#' Sparse Numeric Vector Class
#'
#' An S$ class for converting sparse numeric vectors into a dense form.
#' The \code{value} slot stores non-zero entries,
#' \code{pos} stores the position of those non-zero entries, and
#' \code{length} store the full length of the vector.
#'
#' @slot value A numeric vector of non-zero values.
#' @slot pos An integer vector containing the index positions within th overall vector of the non-zero values.
#' @slot length A single integer of the full length of the vector, including zero and non-zero elements.
#'
#' @export
setClass(
  Class = "sparse_numeric",
  slots = c(
    value = "numeric",
    pos = "integer",
    length = "integer"
  )
)

#' Validity Method for sparse_numeric objects
#'
#' Function used to verify that \code{sparse_numeric} objects are valid.
#' Explicitly, I am ensuring all values are numeric and not equal to 0,
#' positions are valid integer indices with no duplicates, position values are
#' between 1 and length, position vector has the same length as the value vector,
#' and object length is a positive single integer.
#'
#' @param object An object of class \code{spare_numeric}
#'
#' @return \code{TRUE} if the object is valid, if not, we will get a error character vector.
setValidity("sparse_numeric", function(object){
  errors <- character(0)

  # value validity
  if(!is.numeric(object@value)){
    errors <- c(errors, "Object values must be numeric")}
  if(any(object@value == 0)){
    errors <- c(errors, "Object values cannot equal 0")}

  # pos validity
  if(!is.integer(object@pos)){
    errors <- c(errors, "Object position must be integer values")}

  # length validity
  if (length(object@length) != 1L || !is.integer(object@length)){
    errors <- c(errors, "Object length must be a single integer.")}
  else if (object@length < 0L){
    errors <- c(errors, "Object length must be positive")}

  # overall validity
  if (length(object@pos) != length(object@value)){
    errors <- c(errors, "Object position must have the same length as object values")}
  if (length(object@pos) > 0L) {
    if (any(object@pos < 1L | object@pos > object@length)) {
      errors <- c(errors, "All object position values must be between 1 and 'length'.")}
    if (any(duplicated(object@pos))) {
      errors <- c(errors, "Object positions must not contain duplicates.")}}

  if (length(errors)) return(errors)
  TRUE
})

#' All Generic Functions
#'
#' add two sparse numeric vector
#'
#' a generic function for adding two \code{sparse_numeric} vectors
#'
#' @param x,y objects of class \code{sparse_numeric} with the same length
#' @param ... ignored
#'
#' @return a \code{sparse_numeric} object representing the element-wise sum
#' @name sparse_add
#' @importFrom methods new
#' @export
setGeneric(
  "sparse_add",
  function(x, y, ...) {
    standardGeneric("sparse_add")})

#' multiply two sparse numeric vector
#'
#' a generic function for multiplying two \code{sparse_numeric} vectors
#'
#' @param x,y objects of class \code{sparse_numeric} with the same length
#' @param ... ignored
#'
#' @return a \code{sparse_numeric} object representing the element-wise product
#'
#' @name sparse_mult
#' @importFrom methods new
#' @export
setGeneric(
  "sparse_mult",
  function(x, y, ...) {
    standardGeneric("sparse_mult")})

#' subtracting two sparse numeric vector
#'
#' a generic function for subtracting two \code{sparse_numeric} vectors
#'
#' @param x,y objects of class \code{sparse_numeric} with the same length
#' @param ... ignored
#'
#' @return a \code{sparse_numeric} object representing \code{x - y}
#'
#' @name sparse_sub
#' @importFrom methods new
#' @export
setGeneric(
  "sparse_sub",
  function(x, y, ...) {
    standardGeneric("sparse_sub")})

#' crossproduct of two sparse numeric vector
#'
#' a generic function for calculating the crossproduct of two \code{sparse_numeric} vectors
#'
#' @param x,y objects of class \code{sparse_numeric} with the same length
#' @param ... ignored
#'
#' @return a \code{sparse_numeric} object representing the crossproduct
#'
#' @name sparse_crossprod
#' @importFrom methods new
#' @export
setGeneric(
  "sparse_crossprod",
  function(x, y, ...) {
    standardGeneric("sparse_crossprod")})

#' norm of an object
#'
#' a generic function for computing the norm of an object
#'
#' @param x an object for which a norm is to be computed
#' @param ... additional arguments passed to methods
#'
#' @return a numeric value giving the norm,
#'
#' @export
setGeneric(
  "norm",
  function(x, ...) {
    standardGeneric("norm")})

#' standardize an object
#'
#' a generic function for standardizing an object
#'
#' @param x an object to be standardized
#' @param ... additional arguments passed to methods
#'
#' @return an object of the same general type as \code{x}, standardized.
#'
#' @export
setGeneric(
  "standardize",
  function(x, ...) {
    standardGeneric("standardize")})

# generic function methods
# sparse add method
#' @rdname sparse_add
#' @export
setMethod(
  "sparse_add",
  signature(x = "sparse_numeric", y = "sparse_numeric"),
  function(x, y, ...){
    if (x@length != y@length) {
      stop("Vectors must be the same length.")}
    all_pos <- sort(union(x@pos, y@pos))
    vals <- numeric(length(all_pos))
    for (i in 1:length(all_pos)) {
      xi <- if (all_pos[i] %in% x@pos) x@value[which(x@pos == all_pos[i])] else 0
      yi <- if (all_pos[i] %in% y@pos) y@value[which(y@pos == all_pos[i])] else 0
      vals[i] <- xi + yi}
    keep <- vals != 0
    new("sparse_numeric",
        value = vals[keep],
        pos = as.integer(all_pos[keep]),
        length = x@length)
  }
)

# sparse mult
#' @rdname sparse_mult
#' @export
setMethod(
  "sparse_mult",
  signature(x = "sparse_numeric", y = "sparse_numeric"),
  function(x, y, ...){
    if (x@length != y@length) {
      stop("Vectors must be the same length.")}
    all_pos <- sort(union(x@pos, y@pos))
    vals <- numeric(length(all_pos))
    for (i in 1:length(all_pos)) {
      xi <- if (all_pos[i] %in% x@pos) x@value[which(x@pos == all_pos[i])] else 0
      yi <- if (all_pos[i] %in% y@pos) y@value[which(y@pos == all_pos[i])] else 0
      vals[i] <- xi * yi}
    keep <- vals != 0
    new("sparse_numeric",
        value = vals[keep],
        pos = as.integer(all_pos[keep]),
        length = x@length)
  }
)

# sparse sub
#' @rdname sparse_sub
#' @export
setMethod(
  "sparse_sub",
  signature(x = "sparse_numeric", y = "sparse_numeric"),
  function(x, y, ...){
    if (x@length != y@length) {
      stop("Vectors must be the same length.")}
    all_pos <- sort(union(x@pos, y@pos))
    vals <- numeric(length(all_pos))
    for (i in 1:length(all_pos)) {
      xi <- if (all_pos[i] %in% x@pos) x@value[which(x@pos == all_pos[i])] else 0
      yi <- if (all_pos[i] %in% y@pos) y@value[which(y@pos == all_pos[i])] else 0
      vals[i] <- xi - yi}
    keep <- vals != 0
    new("sparse_numeric",
        value = vals[keep],
        pos = as.integer(all_pos[keep]),
        length = x@length)
  }
)

#sparse crossprod
#' @rdname sparse_crossprod
#' @export
setMethod(
  "sparse_crossprod",
  signature(x = "sparse_numeric", y = "sparse_numeric"),
  function(x, y, ...) {
    if (x@length != y@length) {
      stop("Vectors must be the same length.")
    }

    all_pos <- sort(union(x@pos, y@pos))
    vals <- numeric(length(all_pos))
    for (i in seq_along(all_pos)) {
      xi <- if (all_pos[i] %in% x@pos) x@value[which(x@pos == all_pos[i])] else 0
      yi <- if (all_pos[i] %in% y@pos) y@value[which(y@pos == all_pos[i])] else 0
      vals[i] <- xi * yi
    }
    sum(vals)
  }
)
# methods for +, *, -
# + method
#' add two sparse_numeric objects with +
#'
#' overloads the \code{+} operator for \code{sparse_numeric} objects,
#' calling \code{sapre_add} internally.
#'
#' @param e1,e2 objects of class \code{sparse_numeric}
#'
#' @return a \code{sparse_numeric} object representing \code{e1 + e2}.
#'
#' @export
setMethod("+", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"),
          function(e1, e2) sparse_add(e1, e2))

# * method
#' multiply two sparse_numeric objects with *
#'
#' overloads the \code{*} operator for \code{sparse_numeric} objects,
#' calling \code{sparse_mult} internally.
#'
#' @param e1,e2 objects of class \code{sparse_numeric}
#'
#' @return a \code{sparse_numeric} object representing \code{e1 * e2}.
#'
#' @export
setMethod("*", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"),
          function(e1, e2) sparse_mult(e1, e2))

# - method
#' subtract two sparse_numeric objects with -
#'
#' overloads the \code{-} operator for \code{sparse_numeric} objects,
#' calling \code{sparse_sub} internally.
#'
#' @param e1,e2 objects of class \code{sparse_numeric}
#'
#' @return a \code{sparse_numeric} object representing \code{e1 - e2}.
#'
#' @export
setMethod("-", signature(e1 = "sparse_numeric", e2 = "sparse_numeric"),
          function(e1, e2) sparse_sub(e1, e2))

# coercion method
# numeric -> sparse_numericdevt
#' coerce a numeric vector to sparse_numeric object
#'
#' converts a standard numeric vector to a \code{sparse_numeric} object.
#'
#' @param from a numeric vector
#'
#' @return an object of class \code{sparse_numeric}
#'
#' @export
setAs("numeric", "sparse_numeric", function(from){
  pos <- which(from != 0)
  vals <- from [pos]
  new("sparse_numeric",
      value = vals,
      pos = pos,
      length = length(from))
})

# sparse_numeric -> numeric
#' coerce a sparse_numeric object to a numeric vector
#'
#' converts a \code{sparse_numeric} object to a standard numeric vector.
#'
#' @param from an object of class \code{sparse_numeric}
#'
#' @return an numeric vector
#'
#' @export
setAs("sparse_numeric", "numeric", function(from){
  result <- numeric(from@length)
  result[from@pos] <- from@value
  return(result)
})

# show method
#' show method for sparse_numeric
#'
#' display a summary of a \code{sparse_numeric} object, including non-zero values,
#' their positions and the full length
#'
#' @param object an object of class \code{sparse_numeric}
#'
#' @export
setMethod("show", "sparse_numeric", function(object) {
  cat("An object of class 'sparse_numeric'\n")
  cat("Non-zero Values:", object@value, "\n")
  cat("Non-zero Positions:", object@pos, "\n")
  cat("Length:", object@length, "\n")
})

#plot method
#' plot two sparse_numeric vector
#'
#' plots the non-zero entries of two \code{sparse_numeric} vectors on the same plot,
#' emphasizing overlapping positions.
#'
#' @param x,y object of class \code{sparse_numeric}.
#' @param ... additional arguments passed to \code{plot}.
#' @importFrom graphics points legend
#' @export
setMethod("plot", signature(x = "sparse_numeric", y = "sparse_numeric"),
          function(x, y, ...){
            plot(1:x@length, rep(0, x@length),
                 type = "n", xlab = "Position", ylab = "Value",
                 main = "Nonzero Elements of Two sparse_numeric vectors")

            # plot x non zero point
            points(x@pos, x@value, col = "blue")

            # plot y non zero points
            points(y@pos, y@value, col = "red")

            overlap <- intersect(x@pos, y@pos)
            if (length(overlap) > 0) {
              points(overlap,
                     (x@value[match(overlap, x@pos)] + y@value[match(overlap, y@pos)]) / 2,
                     col = "purple")
              legend("topright",
                     legend = c("x (blue)", "y (red)", "overlap (purple)"),
                     col = c("blue", "red", "purple"))}
            else {
              legend("topright",
                     legend = c("x (blue)", "y (red)"),
                     col = c("blue", "red"))}
          })

# adding methods for hw6
# mean
#' Mean of a sparse_numeric vector
#'
#' computes the mean of a \code{sparse_numeric} vector, including zero and non-zero entries.
#'
#' @param x an object of class \code{sparse_numeric}
#' @param ... Ignored
#'
#' @return a numeric scalar giving the mean of the full vector
#' @rdname mean
#' @export
setMethod("mean", "sparse_numeric", function(x, ...) {
  n <- x@length
  if (n == 0L) {
    return(NA_real_)
  }
  sum(x@value) / as.numeric(n)})

# norm
#' Euclidean norm of a sparse_numeric vector
#'
#' computes the euclidean norm of a \code{sparse_numeric} vector.
#'
#' @param x an object of class \code{sparse_numeric}
#' @param ... Ignored
#'
#' @return a numeric scalar giving the euclidean norm of the vector
#'
#' @export
setMethod("norm", "sparse_numeric", function(x, ...) {
  sqrt(sum(x@value^2))})

#standardize
#' Standardize a sparse_numeric vector
#'
#' Standardizes a \code{sparse_numeric} vector.
#'
#' @param x an object of class \code{sparse_numeric}
#' @param ... Ignored
#'
#' @return a \code{sparse_numeric} object containing the standardized values.
#'
#' @export
setMethod("standardize", "sparse_numeric", function(x) {
  n <- x@length
  n <- as.numeric(n)

  if (n == 0) {
    stop("cannot standardize a vector with 0 length.")}
  mu <- mean(x)
  k <- length(x@pos)
  dev2 <- sum((x@value - mu)^2)

  zero_dev2 <- (n - k) * (mu^2)

  ssd <- dev2 + zero_dev2

  if (n == 1) {
    stop("Cannot standardize a vector of length 1.")}

  sd_full <- sqrt(ssd / (n - 1))

  if (sd_full == 0){
    stop("Cannot standardize when the sd is 0.")}

  all_pos <- seq_len(n)

  z_vals <- rep(-mu / sd_full, n)

  z_vals[x@pos] <- (x@value - mu) / sd_full

  keep <- z_vals != 0

  new(
    "sparse_numeric",
    value = z_vals[keep],
    pos = as.integer(all_pos[keep]),
    length = as.integer(n))})

