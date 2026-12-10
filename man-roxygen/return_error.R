#' @return If `signal` is `TRUE` (the default), the error is signalled and the
#'   function does not return. Otherwise the unsignalled error condition: a list
#'   of class `c(class, "<%= error_class %>", "ErrorStablehlo", "error", "condition")`
#'   that holds the `call` and the other arguments as fields, from which
#'   [conditionMessage()] builds the error message.
